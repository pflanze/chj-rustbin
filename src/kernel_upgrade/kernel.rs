use std::{
    borrow::Cow,
    convert::Infallible,
    fs::File,
    num::NonZeroUsize,
    path::{Path, PathBuf},
    sync::Arc,
    time::Duration,
};

use anyhow::{anyhow, Context, Result};
use cj_path_util::path_util::AppendToPath;

use crate::{
    file_make::{FileMake, MakeError},
    gpg::{GpgKeyRef, KeyType},
    kernel_upgrade::{
        file_kind::{FileKindWithSuffix, FileName, FilePath},
        fm::Fm,
        get_tar_and_unpack::{DownloadKind, GetTarAndUnpack},
        kernel_patch::KernelPatch,
        kernel_worker::{BuildDirs, FileKindChecked, KernelWorker},
        mode::Action,
    },
    script_tools::ScriptContext,
    scripting::linux::kernel_version::KernelVersion,
    util::anyhow::AnyhowError,
};

// Also see `KERNEL_INCR_KEY_AND_MAX_AGE`
const KERNEL_TAR_KEY_AND_MAX_AGE: (GpgKeyRef, Option<Duration>) = (
    GpgKeyRef {
        key_type: KeyType::RSA,
        key_fingerprint: Cow::Borrowed(
            "647F28654894E3BD457199BE38DBBDC86092693E",
        ),
    },
    Some(Duration::from_secs(30 * 60)),
);

#[derive(Debug, Clone)]
pub struct Kernel<'worker> {
    pub(crate) worker: &'worker KernelWorker,
    pub(crate) version: KernelVersion,
}

impl<'worker> Fm for Kernel<'worker> {
    fn fm(&self, for_action: Action) -> FileMake {
        self.worker.fm(for_action)
    }
}

impl<'worker> Kernel<'worker> {
    pub fn worker(&self) -> &'worker KernelWorker {
        self.worker
    }
    pub fn version(&self) -> &KernelVersion {
        &self.version
    }

    pub fn the_patch_to_the_next_point_version(&self) -> KernelPatch<'worker> {
        KernelPatch {
            worker: self.worker,
            from_version: self.version.clone(),
        }
    }

    /// Before appending the file name, or "incr/" subdir and file
    /// name parts for incremental patches (i.e. may not be
    /// retrievable directly)
    pub(crate) fn kernel_directory_url(&self) -> String {
        format!(
            "https://cdn.kernel.org/pub/linux/kernel/v{}.x/",
            self.version.version
        )
    }

    fn build_dirs(&self) -> &BuildDirs {
        self.worker.build_dirs()
    }

    fn build_stamp_path(&self) -> PathBuf {
        self.build_dirs()
            .build_stamp()
            .append(format!("build-{}", self.version))
    }

    fn install_stamp_path(&self) -> PathBuf {
        self.build_dirs()
            .build_stamp()
            .append(format!("install-{}", self.version))
    }

    fn config_backup_path(&self) -> PathBuf {
        self.worker
            .build_dirs()
            .configs()
            .append(format!("config-{}", self.version.to_string()))
    }

    fn script_context_with_redirects(
        &self,
        log_base_name: &str,
    ) -> Result<Cow<'_, ScriptContext>> {
        let ctx = self.worker().script_context();
        if self.worker().redirect_logs() {
            let version = self.version();
            let t = chrono::Utc::now();
            let path = self
                .worker()
                .build_dirs()
                .log()
                .append(format!("{log_base_name}-{version}.{t}.log"));
            let out = File::create_new(&path).with_context(|| {
                anyhow!("opening log file for writing: {path:?}")
            })?;
            Ok(Cow::Owned(ctx.set_output(out)))
        } else {
            Ok(Cow::Borrowed(ctx))
        }
    }

    /// Returns the path to the backed up config file
    pub fn make_oldconfig(
        &self,
    ) -> Result<PathBuf, MakeError<Infallible, AnyhowError>> {
        let linux_path = &self.worker.linux_path();
        self.fm(Action::MakeOldconfig).make(
            self.config_backup_path(),
            [
                // Make sure there is an initial file, or `make oldconfig` will
                // generate a default config which is not going to be useful!
                linux_path.as_ref().append(".config"),
                // (No need to depend on the mtime of anything else like the
                // Makefile, since the target is versioned and won't exist from
                // before updating to this kernel version.)
            ],
            |target, dependencies| {
                let [dependency] = dependencies;
                let ctx = self.script_context_with_redirects("oldconfig")?;
                ctx.set_cwd(&**linux_path).cmd("make", ["oldconfig"])?;
                std::fs::copy(dependency, target).with_context(|| {
                    anyhow!("copying {dependency:?} to {target:?}")
                })?;
                Ok(())
            },
        )
    }

    /// (Returns the path to the stamp file)
    pub fn build(
        &self,
        num_cores: NonZeroUsize,
    ) -> Result<PathBuf, MakeError<AnyhowError, AnyhowError>> {
        let linux_path = self.worker.linux_path();
        self.fm(Action::Build).make(
            self.build_stamp_path(),
            [self
                .make_oldconfig()
                .context("make_oldconfig")
                .map_err(AnyhowError)?],
            |target, _dependencies| {
                {
                    let ctx = self.script_context_with_redirects("build")?;
                    let ctx = ctx.set_cwd(&*linux_path);

                    let j = &format!("-j{num_cores}");
                    ctx.cmd("make", [j])?;
                    ctx.cmd("make", [j.as_ref(), "modules"])?;
                }
                self.worker().script_context().touch(target)?;
                Ok(())
            },
        )
    }

    pub fn install(
        &self,
        num_cores: NonZeroUsize,
    ) -> Result<PathBuf, MakeError<AnyhowError, AnyhowError>> {
        let linux_path = self.worker.linux_path();
        // Doesn't matter what we say for reboot here
        self.fm(Action::Install { reboot: false }).make(
            self.install_stamp_path(),
            [self.build(num_cores)?],
            |target, _dependencies| {
                let ctx = self.worker().script_context();
                {
                    let ctx = self.script_context_with_redirects("install")?;
                    let ctx = ctx.set_cwd(&**linux_path);

                    let j = &format!("-j{num_cores}");
                    ctx.cmd("make", [j.as_ref(), "modules_install"])?;
                    // Not needing j here?
                    ctx.cmd("make", [j.as_ref(), "install"])?;
                }
                ctx.touch(target)?;
                Ok(())
            },
        )
    }
}

impl<'worker> GetTarAndUnpack<'worker> for Kernel<'worker> {
    const TAR_SIGNATURE_KEY_AND_MAX_AGE: (
        GpgKeyRef,
        Option<std::time::Duration>,
    ) = KERNEL_TAR_KEY_AND_MAX_AGE;

    fn worker(&self) -> &'worker KernelWorker {
        self.worker
    }

    fn download_dir(&self, kind: DownloadKind) -> &Arc<Path> {
        match kind {
            DownloadKind::Normal => self.worker().tars_dirs().files(),
            DownloadKind::Second => self.worker().tars_dirs().files_second(),
        }
    }

    fn remote_base_url(&self) -> String {
        self.kernel_directory_url()
    }

    fn working_directory_path(&self) -> FilePath<FileKindChecked> {
        self.worker.linux_path()
    }

    fn file_name<T: FileKindWithSuffix>(&self) -> FileName<T> {
        T::name(format!("linux-{}.{}", self.version(), T::SUFFIX))
            .expect("correct formatting")
    }
}
