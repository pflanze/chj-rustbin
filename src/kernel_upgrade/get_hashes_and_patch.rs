//! Similar to `trait GetTarAndUnpack`, but gets a patch file to
//! change the version of an already-unpacked dir to the next one
//!
//! `kernel.org` does not provide signatures for each patch file, but
//! a signed file with hashes, thus retrieve that and look up the hash
//! in it.

use std::{
    collections::HashMap,
    convert::Infallible,
    ffi::{OsStr, OsString},
    fs::remove_file,
    path::{Path, PathBuf},
    process::{Child, Command, Stdio},
    sync::Arc,
};

use anyhow::{anyhow, bail, Context, Result};
use bstr::{BStr, BString, ByteSlice};
use cj_path_util::path_util::AppendToPath;

use crate::{
    def_file_kind_with_suffix, def_from_file_kind_to_file_kind,
    easy_webget::{EasyWebget, GetToFileError},
    file_make::MakeError,
    gpg::{Gpg, GpgKeyRef},
    io::{unix::sync_fs::SyncFsHandle, with_context::rename_with_context},
    kernel_upgrade::{
        file_kind::{FileKindWithSuffix, FileName, FilePath},
        fm::Fm,
        kernel::Kernel,
        kernel_worker::{FileKindChecked, KernelWorker},
        mode::Action,
    },
    path::add_ext::AddExt,
    scripting::linux::kernel_version::KernelVersion,
    util::{anyhow::AnyhowError, as_os_str::AsOsStr, link_ops::link_rename},
};

pub const LINUX_PATCHING_EXTENSION: &str = "patching";

def_file_kind_with_suffix! {
    {
        /// File name of the file, only locally, for the file that was
        /// upstream with the `FileKindPatchXzChecked` suffix (yes,
        /// confusing?)
    }
    FileKindPatchXzUnchecked,
    "xz.-unchecked"
}

def_file_kind_with_suffix! {
    {
        /// File name of the file (upstream and locally, locally when checked)
    }
    FileKindPatchXzChecked,
    "xz"
}

def_from_file_kind_to_file_kind! {FileKindPatchXzChecked => FileKindChecked}

/// Map a relative path to the SHA-256 hash hex string
pub struct PathFileHashes(pub(crate) HashMap<OsString, BString>);

#[derive(Debug, thiserror::Error)]
pub enum GetAndApplyError {
    #[error("{0:#}")]
    GetChecked(
        #[from] MakeError<MakeError<Infallible, GetToFileError>, AnyhowError>,
    ),
    #[error("{0:#}")]
    Anyhow(#[from] anyhow::Error),
}

/// Get patch hashes and verify the signature on them, as well as the
/// patch files themselves.
///
/// Currently only used for incremental patches
/// (`https://cdn.kernel.org/pub/linux/kernel/v*.x/incr/patch-*`), but
/// might also be used in the future for the
/// `https://cdn.kernel.org/pub/linux/kernel/v*.x/patch-*` files.
pub trait GetHashesAndPatch<'worker>: Fm {
    const SUMS_SIGNATURE_KEY: GpgKeyRef;

    fn worker(&self) -> &'worker KernelWorker;

    fn from_version(&self) -> &KernelVersion;

    fn to_version(&self) -> KernelVersion;

    fn hashes_base_dir(&self) -> &Arc<Path>;

    fn patches_base_dir(&self) -> &Arc<Path>;

    fn stamps_base_dir(&self) -> &Arc<Path>;

    /// Should end in "/"
    fn sums_and_patches_base_url(&self) -> String;

    // -----------------------------------------------------------------------------

    /// File name of the patch file (upstream and locally)
    fn file_name<Kind: FileKindWithSuffix>(&self) -> FileName<Kind> {
        self.from_version().patch_filename_to_next()
    }

    fn sums_asc_url(&self) -> String {
        self.sums_and_patches_base_url() + "sha256sums.asc"
    }

    /// The unverified file
    fn get_sums_asc(
        &self,
        newer_than_paths: &[&Path],
    ) -> Result<PathBuf, MakeError<AnyhowError, GetToFileError>> {
        self.fm(Action::Retrieve).make(
            self.hashes_base_dir().append("sha256sums.asc"),
            newer_than_paths,
            |target, _| {
                self.worker()
                    .webget()
                    .get_to_file(&self.sums_asc_url(), target)
            },
        )
    }

    fn get_gpg_key_touch_file(&self) -> Result<PathBuf> {
        Ok(self.hashes_base_dir().append(".get_gpg_key"))
    }

    /// Verifies the signature of the hashes list file via gpg
    fn get_sums_file(
        &self,
        newer_than_paths: &[&Path],
    ) -> Result<PathBuf, MakeError<AnyhowError, AnyhowError>> {
        self.fm(Action::Retrieve).make(
            self.hashes_base_dir().append("sha256sums"),
            [
                self.get_sums_asc(newer_than_paths)
                    .map_err(anyhow::Error::from)
                    .map_err(AnyhowError)?,
                self.worker()
                    .get_gpg_key(
                        self.get_gpg_key_touch_file().map_err(AnyhowError)?,
                        &Self::SUMS_SIGNATURE_KEY.key_fingerprint,
                    )
                    .map_err(MakeError::into_make_error)?,
            ],
            |target, dependencies| -> Result<(), AnyhowError> {
                let [source, _keystamp] = dependencies;
                Gpg::default()
                    .verify_unpack(
                        source,
                        target,
                        Some(&Self::SUMS_SIGNATURE_KEY),
                    )
                    .with_context(|| {
                        anyhow!("verifying signature on {source:?}")
                    })?;
                Ok(())
            },
        )
    }

    /// Downloads, verifies and parses the sha256sum file.
    ///
    /// Give all the patch file paths you want to use the
    /// `PathFileHashes` on, so that the sha256sum is re-retrieved if
    /// any of them is newer! (Thankfully the hashes are only needed
    /// after getting a new patch file, so, file based caching is all
    /// that's needed to avoid overly many re-retrievals. Also, could
    /// just retry once missing a file in the hash set.)
    fn get_hashes(&self, newer_than_paths: &[&Path]) -> Result<PathFileHashes> {
        let sums_path = self.get_sums_file(newer_than_paths)?;

        eprintln!("parse {sums_path:?}");
        let contents: BString = std::fs::read(&sums_path)
            .with_context(|| anyhow!("reading {sums_path:?}"))?
            .into();

        let mut lines: Vec<_> =
            contents.split(|c| *c == b'\n' || *c == b'\r').collect();
        if lines.last() == Some(&b"".as_slice()) {
            lines.pop();
        }

        let table = lines.iter()
            .enumerate()
            .map(|(i, line)|-> Result<(_, _)> {
                let line = line.as_bstr();
                let items : Vec<&BStr> = line.split_str(b"  ").map(|b| b.as_bstr()).collect();
                match items.as_slice() {
                    [hash, path] => {
                        // Uff. Only on Unix, and only from slices, *then* to_owned.
                        use std::os::unix::ffi::OsStrExt;
                        let path = OsStr::from_bytes(path).to_owned();
                        Ok((path, (*hash).to_owned()))
                    },
                    _ =>  bail!(
                        "file {sums_path:?} line {} does not contain 2 items split by '  ': \
                         {items:?}",
                        i + 1
                    )
                }
            }).collect::<Result<HashMap<OsString, BString>>>()?;
        Ok(PathFileHashes(table))
    }

    fn file_path<Kind: FileKindWithSuffix>(&self) -> FilePath<Kind> {
        self.patches_base_dir()
            .append(self.file_name::<Kind>().into_inner())
            .into()
    }

    fn url(&self) -> String {
        self.sums_and_patches_base_url()
            + &self.file_name::<FileKindPatchXzChecked>()
    }

    /// Fetch or local file if present
    fn get_unchecked(
        &self,
    ) -> Result<
        FilePath<FileKindPatchXzUnchecked>,
        MakeError<Infallible, GetToFileError>,
    > {
        self.fm(Action::Retrieve)
            .make(self.file_path(), (), |target, ()| {
                self.worker().webget().get_to_file(&self.url(), target)
            })
    }

    fn get_checked(
        &self,
    ) -> Result<
        FilePath<FileKindPatchXzChecked>,
        MakeError<MakeError<Infallible, GetToFileError>, AnyhowError>,
    > {
        self.fm(Action::Retrieve).make(
            self.file_path(),
            [self.get_unchecked()?],
            |target, dependencies| -> Result<(), AnyhowError> {
                let [source] = dependencies;

                let target_filename =
                    target.file_name().with_context(|| {
                        anyhow!("getting file_name for {target:?}")
                    })?;

                // First see if we have an existing file that might suit us
                let old_hashes = self.get_hashes(&[])?;
                let new_hashes;

                let sum_expected = if let Some(sum) =
                    old_hashes.0.get(target_filename.as_os_str())
                {
                    sum
                } else {
                    // Have to actually get a sums file newer than the patch
                    new_hashes = self.get_hashes(&[source])?;
                    new_hashes.0.get(target_filename.as_os_str()).ok_or_else(
                        || anyhow!("missing hash for file {target:?}"),
                    )?
                };

                let sum = self.worker().script_context().sha256sum(source)?;

                if sum_expected == sum.as_bytes() {
                    eprintln!(
                        "hashes for {target:?} match: {sum_expected} == {sum}"
                    );

                    // Do not use rename--it would lead to re-fetching of
                    // the dependency! `link_rename` is fine as
                    // `webget.get_to_file` uses a tempfile-rename
                    // approach, hence never mutates the hard-linked file.
                    link_rename(source, target).with_context(|| {
                        anyhow!("linking {source:?} to {target:?}")
                    })?;
                    Ok(())
                } else {
                    Err(anyhow!(
                        "hashes do not match for {target:?}: \
                         expected {sum_expected}, got {sum}"
                    ))?
                }
            },
        )
    }

    /// Returns the new `Kernel` instead of its path (it's in the old
    /// place)
    fn get_and_apply(
        &self,
    ) -> Result<Kernel<'worker>, MakeError<GetAndApplyError, AnyhowError>> {
        let current_version = self
            .worker()
            .get_current_kernel_from_makefile()
            .context("checking kernel version before applying patch")
            .map_err(GetAndApplyError::Anyhow)?;
        let to_version = self.to_version();
        let target = self
            .stamps_base_dir()
            .append(format!("applied-{}", to_version));
        if current_version.version() < &to_version {
            // Remove old touch file!
            _ = remove_file(&target);
        }

        self.fm(Action::Retrieve).make(
            target,
            [
                self.worker().linux_path(),
                self.get_checked()
                    .map_err(GetAndApplyError::GetChecked)?
                    .into(),
            ],
            |target, dependencies| -> Result<_, AnyhowError> {
                let [_linux_path, checked_patch_path] = dependencies;

                // Temporarily rename directory while patching to
                // guarantee atomicity
                let linux_dir_sync_handle = SyncFsHandle::open(&_linux_path)
                    .with_context(|| {
                        anyhow!("opening synchronizer for {_linux_path:?}")
                    })?;
                let patch_file_name =
                    self.file_name::<FileKindPatchXzChecked>();
                let unique = chrono::Utc::now().to_string();
                let linux_patching_path = (|| {
                    _linux_path
                        .add_ext(LINUX_PATCHING_EXTENSION)?
                        .add_ext(patch_file_name.as_ref())?
                        .add_ext(unique)
                })()
                .context("building temp path")?;

                rename_with_context(&_linux_path, &linux_patching_path)?;
                linux_dir_sync_handle
                    .sync_fs()
                    .context("synchronizing directory rename")?;

                let mut xzcat: Child = Command::new("xzcat")
                    .arg(&**checked_patch_path)
                    .stdout(Stdio::piped())
                    .spawn()
                    .context("starting 'xzcat'")?;

                let inp = xzcat.stdout.take().expect("requested above");

                let mut patch: Child = Command::new("patch")
                    .arg("-p1")
                    .current_dir(&linux_patching_path)
                    .stdin(inp)
                    .spawn()
                    .context("starting 'patch'")?;

                let mut errors = Vec::new();
                let xzcat_status = xzcat.wait().context("waiting for xzcat")?;
                if !xzcat_status.success() {
                    errors.push(format!("xzcat failed: {xzcat_status}"));
                }
                let patch_status = patch.wait().context("waiting for patch")?;
                if !patch_status.success() {
                    errors.push(format!("patch failed: {patch_status}"));
                }
                if !errors.is_empty() {
                    Err(anyhow!(
                        "applying {:?}: {checked_patch_path:?}",
                        errors.join(", ")
                    ))?;
                }

                linux_dir_sync_handle
                    .sync_fs()
                    .context("synchronizing application of patch files")?;
                rename_with_context(&linux_patching_path, &_linux_path)?;

                self.worker()
                    .script_context()
                    .touch(target)
                    .map_err(AnyhowError)
            },
        )?;

        Ok(Kernel {
            worker: self.worker(),
            version: to_version,
        })
    }
}
