//! Similar to `trait GetTarAndUnpack`, but gets a patch file to
//! change the version of an already-unpacked dir to the next one
//!
//! `kernel.org` does not provide signatures for each patch file, but
//! a signed file with hashes, thus retrieve that and look up the hash
//! in it.

use std::{
    convert::Infallible,
    fs::remove_file,
    io::Write,
    path::Path,
    process::{Child, Command, Stdio},
    sync::Arc,
    time::Duration,
};

use anyhow::{anyhow, Context, Result};
use cj_path_util::{
    path_util::AppendToPath, temp_file::unbuffered_temp_file_for,
};

use crate::{
    def_file_kind, def_file_kind_with_suffix, def_from_file_kind_to_file_kind,
    easy_webget::{EasyWebget, GetToFileError},
    file_make::{
        min_age::WithMinAge,
        target_info::{Ageing, WithAgeing},
        MakeError,
    },
    gpg::{Gpg, GpgKeyRef},
    io::{unix::sync_fs::SyncFsHandle, with_context::rename_with_context},
    kernel_upgrade::{
        check_equal_content::IsCooling,
        file_kind::{FileKind, FileKindWithSuffix, FileName, FilePath},
        fm::Fm,
        get_tar_and_unpack::DownloadKind,
        hash_file::HashFile,
        kernel::Kernel,
        kernel_worker::{FileKindChecked, KernelWorker},
        mode::Action,
        path_file_hashes::PathFileHashes,
    },
    path::add_ext::AddExt,
    scripting::linux::kernel_version::KernelVersion,
    util::{
        anyhow::{AnyhowError, OrAnyhowError},
        link_ops::link_rename,
    },
};

pub type GetPossiblyCooledHashFileError = MakeError<
    MakeError<AnyhowError, AnyhowError>,
    MakeError<AnyhowError, AnyhowError>,
>;

pub type GetCheckedError = MakeError<
    MakeError<Infallible, GetToFileError>,
    OrAnyhowError<MakeError<GetPossiblyCooledHashFileError, AnyhowError>>,
>;

pub type GetAndApplyError =
    MakeError<OrAnyhowError<GetCheckedError>, AnyhowError>;

pub const LINUX_PATCHING_EXTENSION: &str = "patching";

pub trait FileKindPatch: FileKindWithSuffix {}

def_file_kind! {
    {
        /// (Remote and) local kind for the sha256sums.asc file
    }
    FileKindSumsAsc,
    "unpacked sums .asc"
}

def_file_kind! {
    {
        /// Local kind for the 'unpacked' sha256sums file
    }
    FileKindSumsChecked,
    "checked sums"
}

def_file_kind_with_suffix! {
    {
        /// File name of the file, only locally, for the file that was
        /// upstream with the `FileKindPatchXzChecked` suffix (yes,
        /// confusing?)
    }
    FileKindPatchXzUnchecked,
    "xz.-unchecked",
    "unchecked patch"
}

impl FileKindPatch for FileKindPatchXzUnchecked {}

def_file_kind_with_suffix! {
    {
        /// File name of the file (upstream and locally, locally when checked)
    }
    FileKindPatchXzChecked,
    "xz",
    "checked patch"
}

impl FileKindPatch for FileKindPatchXzChecked {}

def_from_file_kind_to_file_kind! {FileKindPatchXzChecked => FileKindChecked}

def_file_kind_with_suffix! {
    {
        /// Path to a file with the hash for one file,
        /// signature-checked but not cooled
    }
    FileKindHashFileCooling,
    "cooling",
    "cooling hash"
}

impl IsCooling for FileKindHashFileCooling {}

def_file_kind_with_suffix! {
    {
        /// Path to a file with the hash for one file, fully checked
        /// including possible cooling
    }
    FileKindHashFileChecked,
    "checked",
    "checked hash"
}

def_from_file_kind_to_file_kind! {FileKindHashFileChecked => FileKindChecked}

/// Get patch hashes and verify the signature on them, as well as the
/// patch files themselves.
///
/// Currently only used for incremental patches
/// (`https://cdn.kernel.org/pub/linux/kernel/v*.x/incr/patch-*`), but
/// might also be used in the future for the
/// `https://cdn.kernel.org/pub/linux/kernel/v*.x/patch-*` files.
pub trait GetHashesAndPatch<'worker>: Fm {
    /// Key info, and how long until the key should be re-retrieved
    /// from the keyserver (perhaps this should be part of `GpgKeyRef`
    /// and handled by `Gpg` itself somehow, but how to store stamps?)
    const SUMS_SIGNATURE_KEY_AND_MAX_AGE: (GpgKeyRef, Option<Duration>);

    fn worker(&self) -> &'worker KernelWorker;

    fn from_version(&self) -> &KernelVersion;

    fn to_version(&self) -> KernelVersion;

    fn sum_files_tmp_dir(&self) -> &Arc<Path>;

    fn hashes_dir(&self, kind: DownloadKind) -> &Arc<Path>;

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
        newer_than_paths: &[FilePath<FileKindPatchXzUnchecked>],
    ) -> Result<FilePath<FileKindSumsAsc>, MakeError<AnyhowError, GetToFileError>>
    {
        self.fm(Action::Retrieve).make(
            FileKindSumsAsc::path(
                self.sum_files_tmp_dir().append("sha256sums.asc"),
            ),
            newer_than_paths,
            |target: &FilePath<FileKindSumsAsc>, _| {
                self.worker()
                    .webget()
                    .get_to_file(&self.sums_asc_url(), target)
            },
        )
    }

    /// The file generated by gpg and placed only after successful
    /// signature verification
    fn get_sums_file(
        &self,
        newer_than_paths: &[FilePath<FileKindPatchXzUnchecked>],
    ) -> Result<
        FilePath<FileKindSumsChecked>,
        MakeError<AnyhowError, AnyhowError>,
    > {
        let (key, key_max_age) = &Self::SUMS_SIGNATURE_KEY_AND_MAX_AGE;
        let key_fingerprint = &key.key_fingerprint;
        let gpg_key_stamp = WithAgeing {
            ageing: (*key_max_age).map(Ageing::MaxAge),
            target: self
                .worker()
                .incr_patches_dirs()
                .gpg_stamp()
                .append(format!("get_gpg_key-{key_fingerprint}",)),
        };

        self.fm(Action::Retrieve).make(
            FileKindSumsChecked::path(
                self.sum_files_tmp_dir().append("sha256sums"),
            ),
            [
                self.get_sums_asc(newer_than_paths)
                    .map_err(anyhow::Error::from)
                    .map_err(AnyhowError)?
                    .into_inner(),
                self.worker()
                    .get_gpg_key(gpg_key_stamp, key_fingerprint)
                    .map_err(MakeError::into_make_error)?,
            ],
            |target, dependencies| -> Result<(), AnyhowError> {
                let [source, _keystamp] = dependencies;
                Gpg::default()
                    .verify_unpack(source, target, Some(key))
                    .with_context(|| {
                        anyhow!("verifying signature on {source:?}")
                    })?;
                Ok(())
            },
        )
    }

    fn hash_file_path<Kind: FileKindWithSuffix>(
        &self,
        for_file_name: &FileName<FileKindPatchXzChecked>,
        kind: DownloadKind,
    ) -> FilePath<Kind> {
        let for_file_name = for_file_name.as_str();
        let suffix = Kind::SUFFIX;
        Kind::path(
            self.hashes_dir(kind)
                .append(format!("{for_file_name}.{suffix}")),
        )
    }

    /// Get the signature-verified hash for one particular file name,
    /// not cooled.
    fn get_hash_file(
        &self,
        for_file_name: &FileName<FileKindPatchXzChecked>,
        kind: DownloadKind,
    ) -> Result<
        FilePath<FileKindHashFileCooling>,
        MakeError<AnyhowError, AnyhowError>,
    > {
        let newer_than_paths =
            [self.patches_file_path::<FileKindPatchXzUnchecked>()];
        self.fm(Action::Retrieve).make(
            WithAgeing {
                ageing: Some(Ageing::Persistent),
                target: self.hash_file_path::<FileKindHashFileCooling>(
                    for_file_name,
                    kind,
                ),
            },
            [self.get_sums_file(&newer_than_paths)?],
            |target, dependencies| -> Result<(), AnyhowError> {
                let [sums_path] = dependencies;
                let hashes = PathFileHashes::load(sums_path)?;
                let Some(hash) = hashes.get(for_file_name) else {
                    Err(anyhow!(
                        "sums file {sums_path:?} does not contain \
                         an entry for file {for_file_name:?}"
                    ))?
                };
                (|| -> Result<()> {
                    let mut tmp = unbuffered_temp_file_for(
                        target.target.as_path(),
                        None,
                    )?;
                    tmp.write_all(hash)?;
                    tmp.flush()?;
                    tmp.persist()?;
                    Ok(())
                })()
                .with_context(|| anyhow!("writing file {target:?}"))?;
                Ok(())
            },
        )
    }

    /// Get the signature-verified hash for one particular file name, with cooling
    fn get_possibly_cooled_hash_file(
        &self,
        for_file_name: &FileName<FileKindPatchXzChecked>,
    ) -> Result<FilePath<FileKindHashFileChecked>, GetPossiblyCooledHashFileError>
    {
        // This follows `fn get_possibly_cooled_signature` in
        // `get_tar_and_unpack.rs`; should come up with an
        // abstraction?

        let dependency =
            self.get_hash_file(for_file_name, DownloadKind::Normal)?;
        if let Some(cool_down) = self.worker().cool_down() {
            let min_age = Some(cool_down);
            self.fm(Action::Retrieve).make(
                self.hash_file_path::<FileKindHashFileChecked>(
                    for_file_name,
                    DownloadKind::Second
                ),
                [
                    // Only accept if old enough
                    WithMinAge {
                        min_age,
                        dependency,
                    },
                ],
                |target, dependencies| -> Result<(), MakeError<AnyhowError, AnyhowError>>
                {
                    let [first] = dependencies;
                    let second =
                        self.get_hash_file(
                        for_file_name,
                        DownloadKind::Second,
                    )?;
                    // Check that upstream didn't change the hash
                    HashFile::check_equal(&first.dependency, &second)
                        .map_err(AnyhowError)?;
                    link_rename(&second, &target)
                        .with_context(|| anyhow!(
                            "link_rename {second:?} to {target:?}"
                        ))
                        .map_err(AnyhowError)?;
                    Ok(())
                }
            )
        } else {
            // (Same comment as in `get_tar_and_unpack.rs`:)
            // Return uncooled file as user doesn't request
            // cooling. Do *not* link or copy (rather, just
            // type-change) so that later runs still go through the
            // cooling when the user requests it, OK?
            Ok(FileKindHashFileChecked::path(dependency.into_inner()))
        }
    }

    fn patches_file_path<Kind: FileKindPatch>(&self) -> FilePath<Kind> {
        Kind::path(
            self.patches_base_dir()
                .append(self.file_name::<Kind>().into_inner()),
        )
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
        self.fm(Action::Retrieve).make(
            self.patches_file_path(),
            (),
            |target, ()| {
                self.worker().webget().get_to_file(&self.url(), target)
            },
        )
    }

    fn get_checked(
        &self,
    ) -> Result<FilePath<FileKindPatchXzChecked>, GetCheckedError> {
        // Outer level
        self.fm(Action::Retrieve).make(
            self.patches_file_path(),
            [self.get_unchecked()?],
            |target, dependencies| -> Result<(),
                                             OrAnyhowError<MakeError<GetPossiblyCooledHashFileError,
                                                                     AnyhowError>>> {
                let [unchecked_patch_path] = dependencies;
                let target_filename =
                    target.file_name().with_context(|| {
                        anyhow!("getting file_name for {target:?}")
                    })?;
                // Nesting make calls here so that we can pass
                // `unchecked_patch_path` or just `dependencies` to
                // `get_possibly_cooled_hash_file` (OK could do
                // outside, too, but then also don't need up to date
                // hashes if checked target already exists?)

                // Inner level
                self.fm(Action::Retrieve)
                    .make::<_, _, GetPossiblyCooledHashFileError, AnyhowError, _>(
                        target,
                        [self
                            .get_possibly_cooled_hash_file(
                                &target_filename,
                            )
                            .map_err(MakeError::Dependency)
                            .map_err(OrAnyhowError::Typed)?
                        ],
                        |_target_again, dependencies| -> Result<(), AnyhowError> {
                            let [hash_file_path] = dependencies;
                            let contents = HashFile:: read(hash_file_path)?;
                            let sum_expected = contents.sum();
                            let sum = self.worker().script_context()
                                .sha256sum(unchecked_patch_path)?;

                            if sum_expected == sum.as_bytes() {
                                eprintln!(
                                    "hash for {target:?} matches \
                                     the expected {sum_expected:?}"
                                );

                                // Do not use rename--it would lead to re-fetching of
                                // the dependency! `link_rename` is fine as
                                // `webget.get_to_file` uses a tempfile-rename
                                // approach, hence never mutates the hard-linked file.
                                link_rename(unchecked_patch_path, target).with_context(|| {
                                    anyhow!("linking {unchecked_patch_path:?} to {target:?}")
                                })?;
                                Ok(())
                            } else {
                                Err(anyhow!(
                                    "hashes do not match for {target:?}: \
                                     expected {sum_expected}, got {sum}"
                                ))?
                            }
                        },
                    ).map_err(OrAnyhowError::Typed)?;
                Ok(())
            },
        )
    }

    /// Returns the new `Kernel` instead of its path (it's in the old
    /// place)
    fn get_and_apply(&self) -> Result<Kernel<'worker>, GetAndApplyError> {
        let current_version = self
            .worker()
            .get_current_kernel_from_makefile()
            .context("checking kernel version before applying patch")
            .map_err(OrAnyhowError::Anyhow)?;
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
                self.get_checked().map_err(OrAnyhowError::Typed)?.into(),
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

                // Hack since we're not actually using ScriptContext
                // here (change?)
                let maybe_log = self
                    .worker()
                    .script_context_with_redirects(
                        // Hack since we have 2 versions but the function expects one
                        &format!("patch-{}", self.from_version()),
                        &self.to_version(),
                    )?
                    .into_owned()
                    .output;

                let mut patch_cmd = Command::new("patch");
                patch_cmd
                    .arg("-p1")
                    .current_dir(&linux_patching_path)
                    .stdin(inp);
                if let Some(log) = &maybe_log {
                    patch_cmd.stdout(
                        log.nonblocking_dup()
                            .context("dup of log filehandle")?,
                    );
                    patch_cmd.stderr(
                        log.nonblocking_dup()
                            .context("dup of log filehandle")?,
                    );
                }
                let mut patch: Child =
                    patch_cmd.spawn().context("starting 'patch'")?;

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
