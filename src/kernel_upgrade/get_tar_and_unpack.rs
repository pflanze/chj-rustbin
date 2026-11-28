//! Similar to `trait GetHashesAndPatch` but gets tar snapshot files,
//! not patches, and unpacks them
//!
//! Unlike for patch files, `kernel.org` offers a signature file on
//! each tar file individually, although the compressed tar file has
//! to be decompressed for the signature check.
//!
//! (While "get tar, verify then unpack" could be generic, there are
//! some linux-specific assumptions here.)

use std::{
    convert::Infallible,
    fs::{remove_file, rename, File},
    path::Path,
    sync::Arc,
    time::Duration,
};

use anyhow::{anyhow, Context, Result};
use cj_path_util::{
    path_util::AppendToPath, temp_file::unbuffered_temp_file_for,
};

use crate::{
    def_file_kind_with_suffix,
    easy_webget::{EasyWebget, GetToFileError},
    file_make::{
        min_age::WithMinAge,
        target_info::{Ageing, WithAgeing},
        MakeError,
    },
    gpg::{Gpg, GpgKeyRef},
    kernel_upgrade::{
        check_equal_content::{check_equal_content, IsCooling},
        file_kind::{FileKind, FileKindWithSuffix, FileName, FilePath},
        fm::Fm,
        kernel_worker::{FileKindChecked, KernelWorker},
        mode::Action,
    },
    util::{
        anyhow::{AnyhowError, OrAnyhowError},
        as_os_str::AsOsStr,
        link_ops::link_rename,
    },
};

def_file_kind_with_suffix! {
    {
        /// File name of the file (upstream and locally)
    }
    FileKindTarXzUnchecked,
    "tar.xz",
    "unchecked tar.xz"
}

def_file_kind_with_suffix! {
    {
        /// Used temporarily locally only, for the unchecked file.
    }
    FileKindTarUnchecked,
    "tar.-unchecked",
    "unchecked tar"
}

def_file_kind_with_suffix! {
    {
        /// Used locally only, for the checked file. Deleted again after
        /// unpacking.
    }
    FileKindTarChecked,
    "tar",
    "checked tar"
}

def_file_kind_with_suffix! {
    {
        /// File name of the local file for cooldown (one of multiple
        /// for comparison)
    }
    FileKindTarSignatureCooling,
    "tar.sign-cooling",
    "cooling tar signature"
}

impl IsCooling for FileKindTarSignatureCooling {}

def_file_kind_with_suffix! {
    {
        /// File name of the file (upstream and locally), accepted
        /// after cooling and comparison.
    }
    FileKindTarSignature,
    "tar.sign",
    "accepted tar signature"
}

#[derive(Debug, Clone, Copy)]
pub enum DownloadKind {
    /// First download and only if no cooling is applied
    Normal,
    /// Second download for cooling verification
    Second,
}

pub type GetUnpackedActionError = OrAnyhowError<
    MakeError<
        OrAnyhowError<
            MakeError<
                MakeError<Infallible, GetToFileError>,
                MakeError<AnyhowError, GetToFileError>,
            >,
        >,
        AnyhowError,
    >,
>;

pub trait GetTarAndUnpack<'worker>: Fm {
    /// Key info, and how long until the key should be re-retrieved
    /// from the keyserver (perhaps this should be part of `GpgKeyRef`
    /// and handled by `Gpg` itself somehow, but how to store stamps?)
    const TAR_SIGNATURE_KEY_AND_MAX_AGE: (GpgKeyRef, Option<Duration>);

    fn worker(&self) -> &'worker KernelWorker;

    /// Where the tar and signature files should be downloaded to
    fn download_dir(&self, kind: DownloadKind) -> &Arc<Path>;

    /// Should end in "/"
    fn remote_base_url(&self) -> String;

    /// The directory where the unpacked source code should live
    fn working_directory_path(&self) -> FilePath<FileKindChecked>;

    fn file_name<T: FileKindWithSuffix>(&self) -> FileName<T>;

    // -----------------------------------------------------------------------------

    fn file_path<T: FileKindWithSuffix>(
        &self,
        kind: DownloadKind,
    ) -> FilePath<T> {
        T::path(self.download_dir(kind).append(&*self.file_name::<T>()))
    }

    fn url<T: FileKindWithSuffix>(&self) -> String {
        self.remote_base_url() + &self.file_name::<T>()
    }

    /// Fetch or local file if present
    fn get_signature(
        &self,
        kind: DownloadKind,
    ) -> Result<
        FilePath<FileKindTarSignatureCooling>,
        MakeError<Infallible, GetToFileError>,
    > {
        self.fm(Action::Retrieve).make(
            WithAgeing {
                ageing: Some(Ageing::Persistent),
                target: self.file_path::<FileKindTarSignatureCooling>(kind),
            },
            (),
            |target, ()| {
                self.worker()
                    .webget()
                    .get_to_file(&self.url::<FileKindTarSignature>(), target)
            },
        )
    }

    /// If cool_down is enabled, wait until the first retrieved
    /// signature reaches the requested age, then retrieve it again
    /// and see if it is the same.
    fn get_possibly_cooled_signature(
        &self,
    ) -> Result<
        FilePath<FileKindTarSignature>,
        MakeError<
            MakeError<Infallible, GetToFileError>,
            MakeError<AnyhowError, GetToFileError>,
        >,
    > {
        let dependency = self.get_signature(DownloadKind::Normal)?;
        if let Some(cool_down) = self.worker().cool_down() {
            let min_age = Some(cool_down);
            self.fm(Action::Retrieve).make(
                self.file_path::<FileKindTarSignature>(DownloadKind::Second),
                [
                    // Only accept if old enough
                    WithMinAge { min_age, dependency }
                ],
                |target, dependencies| -> Result<(), MakeError<AnyhowError, GetToFileError>>
                {
                    let [first] = dependencies;
                    let second = self.get_signature(DownloadKind::Second)
                        .map_err(|e| e.into_make_error())?;
                    // Check that upstream didn't change the file
                    check_equal_content(&first.dependency, &second)
                        .map_err(AnyhowError)?;
                    link_rename(&second, &target)
                        .with_context(|| anyhow!("link_rename {second:?} to {target:?}"))
                        .map_err(AnyhowError)?;
                    Ok(())
                },
            )
        } else {
            // Return uncooled file as user doesn't request
            // cooling. Do *not* link or copy (rather, just
            // type-change) so that later runs still go through the
            // cooling when the user requests it, OK?
            Ok(FileKindTarSignature::path(dependency.into_inner()))
        }
    }

    /// Fetch or local file if present
    fn get_compressed(
        &self,
    ) -> Result<
        FilePath<FileKindTarXzUnchecked>,
        MakeError<Infallible, GetToFileError>,
    > {
        self.fm(Action::Retrieve).make(
            self.file_path::<FileKindTarXzUnchecked>(DownloadKind::Normal),
            (),
            |target, ()| {
                self.worker()
                    .webget()
                    .get_to_file(&self.url::<FileKindTarXzUnchecked>(), target)
            },
        )
    }

    /// Get decompressed unverified tar file
    ///
    /// Decompress or local file if present
    fn get_decompressed_unchecked(
        &self,
    ) -> Result<
        FilePath<FileKindTarUnchecked>,
        MakeError<MakeError<Infallible, GetToFileError>, AnyhowError>,
    > {
        self.fm(Action::Retrieve).make(
            self.file_path::<FileKindTarUnchecked>(DownloadKind::Normal),
            [self.get_compressed()?],
            |target, dependencies| -> Result<(), AnyhowError> {
                let [compressed_path] = dependencies;
                let (tmp_path, tmp_file) =
                    unbuffered_temp_file_for(target.as_ref(), None)
                        .context("creating file for make target")?
                        .into_constituents();
                self.worker().script_context().cmd_with_stdout_to(
                    "xz",
                    [
                        "-d".as_os_str(),
                        "--stdout".as_os_str(),
                        compressed_path.as_path().as_ref(),
                    ],
                    tmp_file,
                    &[],
                )?;
                tmp_path.persist().context("renaming file to make target")?;
                Ok(())
            },
        )
    }

    /// Get decompressed signature-checked tar file
    fn get_decompressed_checked(
        &self,
    ) -> Result<
        FilePath<FileKindTarChecked>,
        MakeError<
            OrAnyhowError<
                MakeError<
                    MakeError<Infallible, GetToFileError>,
                    MakeError<AnyhowError, GetToFileError>,
                >,
            >,
            AnyhowError,
        >,
    > {
        // Much copy-paste from `src/kernel_upgrade/get_hashes_and_patch.rs`
        let (key, key_max_age) = &Self::TAR_SIGNATURE_KEY_AND_MAX_AGE;
        let key_fingerprint = &key.key_fingerprint;
        let gpg_key_stamp = WithAgeing {
            ageing: (*key_max_age).map(Ageing::MaxAge),
            target: self
                .worker()
                .tars_dirs()
                .gpg_stamp()
                .append(format!("get_gpg_key-{key_fingerprint}",)),
        };

        self.fm(Action::Retrieve).make(
            // Always put the decompressed file into the normal
            // download dir
            self.file_path::<FileKindTarChecked>(DownloadKind::Normal),
            [
                self.get_possibly_cooled_signature()
                    .map_err(OrAnyhowError::Typed)?
                    .into_inner(),
                self.worker()
                    .get_gpg_key(gpg_key_stamp, key_fingerprint)
                    .context("getting gpg key")
                    .map_err(OrAnyhowError::Anyhow)?,
            ],
            |target, dependencies| -> Result<(), AnyhowError> {
                let [signature_path, _gpg_stamp] = dependencies;

                // Not making this a build dependency since once
                // `target` exists it doesn't matter whether this is
                // newer.
                let unchecked_path = self
                    .get_decompressed_unchecked()
                    .context("during check build action")?;

                Gpg::default()
                    .verify(&signature_path, &unchecked_path, Some(key))
                    .with_context(|| {
                        anyhow!(
                            "verifying signature {signature_path:?} \
                             on {unchecked_path:?}"
                        )
                    })?;

                rename(&unchecked_path, target).with_context(|| {
                    anyhow!("renaming {unchecked_path:?} to {target:?}")
                })?;

                Ok(())
            },
        )
    }

    /// Get the path to the unpacked kernel directory,
    /// downloading/verifying/unpacking a snapshot if missing
    fn get_unpacked(
        &self,
    ) -> Result<
        FilePath<FileKindChecked>,
        MakeError<Infallible, GetUnpackedActionError>,
    > {
        self.fm(Action::Retrieve).make(
            self.working_directory_path(),
            (),
            |target, ()| -> Result<(), GetUnpackedActionError> {
                let ctx = self.worker().script_context();

                let tar_path = self
                    .get_decompressed_checked()
                    .map_err(OrAnyhowError::Typed)?;
                let parent = target.parent().ok_or_else(|| {
                    anyhow!("can't take parent dir of {target:?}")
                })?;
                let tmpdir =
                    tempfile::tempdir_in(&parent).with_context(|| {
                        anyhow!("creating temporary dir at {parent:?}")
                    })?;

                // Open the file before doing the chdir for running tar
                let input = File::open(&tar_path).with_context(|| {
                    anyhow!("opening tar file {tar_path:?} for input")
                })?;
                ctx.set_cwd(tmpdir.path()).cmd_with_stdin_from(
                    input,
                    "tar",
                    ["x"],
                    &[],
                )?;
                let paths = ctx.ls_paths(tmpdir.path(), None)?;
                match paths.as_slice() {
                    [linux_dir] => {
                        rename(linux_dir, &target).with_context(|| {
                            anyhow!(
                                "renaming dir from {linux_dir:?} \
                                 to {target:?}"
                            )
                        })?;

                        // Don't need the unpacked tar anymore:
                        _ = remove_file(&tar_path);

                        Ok(())
                    }
                    _ => Err(anyhow!(
                        "expecting 1 unpacked entry from the \
                         tar file, got: {paths:?}"
                    ))?,
                }
            },
        )
    }
}
