use std::{
    borrow::Cow, convert::Infallible, fs::File, os::fd::AsRawFd, path::Path,
    str::FromStr, sync::Arc, time::Duration,
};

use anyhow::{Context, Result, anyhow};
use cj_path_util::path_util::AppendToPath;
use lazy_static::lazy_static;
use nix::fcntl::{FlockArg, flock};
use regex::bytes::Regex;

use crate::{
    def_file_kind, def_subdirs,
    easy_webget::EasyWebget,
    file_make::{FileMake, MakeError, ShownTargets, target_info::TargetInfo},
    gpg::Gpg,
    kernel_upgrade::{
        file_kind::{FileKind, FilePath},
        kernel::Kernel,
        mode::{Action, Mode},
    },
    script_tools::ScriptContext,
    scripting::linux::kernel_version::KernelVersion,
    util::anyhow::AnyhowError,
};
use external_webget::WebGet;

def_file_kind! {
    {
        /// A path to a location that is signature-verified and
        /// possibly cool-down checked, and safe to use (for
        /// compilation / installation)
    }
    FileKindChecked,
    "checked kind of"
}

// Each "subsystem" gets their own subdirectory.
//
// Stamp dirs are each subsystem's own responsibility (i.e. they
// should make a subdir of their subdir on their own). Installation
// shall be part of build (and perhaps share the same stamp dir), OK?
def_subdirs! {MainDirs =>
              tars,
              incr_patches,
              build,
              // Dir for log output (unused if `--no-redirect-logs`
              // was given)
              log,
}

// But define those subsystem dir compounds here, too, so that their
// instance can be held by the same persistent owner (KernelWorker),
// OK?

def_subdirs! {pub TarsDirs =>
              // Downloaded tar.xz files and their signatures
              files,
              // Signature files downloaded a second time after
              // cooldown period
              files_second,
              // Stamp file(s) for key retrieval
              gpg_stamp,
              // *Generated* patch files between signature-verified
              // and cooled down tar files (may skip across multiple
              // minor kernel versions (sublevel)), to be applicable
              // to the kernel build directory
              generated_patches,
}

def_subdirs! {pub IncrPatchesDirs =>
              // Downloaded patch files
              files,
              // Download dir for hash files and their signatures
              // (`sha256sums` and `sha256sums.asc`) before splitting;
              // this is temporary since they are being mutated and
              // re-retrieved often.
              sums_files_tmp,
              // Stamp file(s) for key retrieval
              gpg_stamp,
              // Contains one file per each used hash from the sums
              // file, initial retrieval.
              hashes_first,
              // Contains one file per each used hash from the sums
              // file, second retrieval for cooldown.
              hashes_second,
}

// The build dir also dynamically contains a "linux" subdir and
// "linux.$suffix" as temporary places
def_subdirs! {pub BuildDirs =>
              // Patch versions applied to the linux dir
              applied_stamp,
              // .config files
              configs,
              // Stamp for corresponding kernel being built
              build_stamp,
}

#[derive(Debug)]
pub struct KernelWorker {
    webget: WebGet,
    mode: Mode,
    cool_down: Option<Duration>,
    redirect_logs: bool,
    script_context: ScriptContext,
    shown_targets: ShownTargets,
    // dirs
    main_dirs: MainDirs,
    tars_dirs: TarsDirs,
    incr_patches_dirs: IncrPatchesDirs,
    build_dirs: BuildDirs,
    _locked_file: File,
}

#[derive(Debug, thiserror::Error)]
pub enum KernelWorkerError {
    #[error("another kernel worker is running")]
    Locked,
    #[error(
        "no lock file exists yet that we can take the lock on -- \
         you are probably running as root and we don't want to \
         create a lock file that the non-root user cannot open for writing"
    )]
    NoLockFile,
    #[error("outside kernel worker: {0:#}")]
    Anyhow(#[from] anyhow::Error),
}

pub struct KernelWorkerOpts {
    /// Give a `KernelWorkerError::Locked` error if locked instead of
    /// blocking
    pub skip_if_locked: bool,
    /// Give a `KernelWorkerError::NoLockFile` error if lock file does
    /// not exist yet (useful if running as root and wanting to avoid
    /// creating that file as root and making it unwritable to
    /// non-root user)
    pub refuse_lock_file_creation: bool,
    pub cool_down: Option<Duration>,
    pub redirect_logs: bool,
}

impl KernelWorker {
    /// When another instance is running, if `stop_if_locked` is true
    /// `Err(KernelWorkerError::Locked)` is returned, otherwise prints
    /// a message to stderr and waits for the lock to be release.
    pub fn new(
        base_dir: Arc<Path>,
        KernelWorkerOpts {
            skip_if_locked,
            refuse_lock_file_creation,
            cool_down,
            redirect_logs,
        }: KernelWorkerOpts,
        script_context: ScriptContext,
        mode: Mode,
    ) -> Result<Self, KernelWorkerError> {
        let lock_path = (&base_dir).append(".kernel-upgrade.flock");

        let main_dirs = MainDirs::new_create(base_dir)?;
        let tars_dirs = TarsDirs::new_create(main_dirs.tars().clone())?;
        let incr_patches_dirs =
            IncrPatchesDirs::new_create(main_dirs.incr_patches().clone())?;
        let build_dirs = BuildDirs::new_create(main_dirs.build().clone())?;

        let _locked_file = if refuse_lock_file_creation {
            // flock works fine on read-only files, even with
            // `LOCK_EX`, except on NFS (man 2 flock). XX does anyone
            // care about using NFS for kernel builds?
            match File::open(&lock_path) {
                Ok(f) => f,
                Err(e) => match e.kind() {
                    std::io::ErrorKind::NotFound => {
                        Err(KernelWorkerError::NoLockFile)?
                    }
                    _ => Err(e).with_context(|| {
                        anyhow!("opening lock file {lock_path:?}")
                    })?,
                },
            }
        } else {
            File::create(&lock_path).with_context(|| {
                anyhow!("opening/creating lock file {lock_path:?}")
            })?
        };

        // File::lock in std is not in rustc from Debian stable yet,
        // thus use nix
        if flock(_locked_file.as_raw_fd(), FlockArg::LockExclusiveNonblock)
            .is_err()
        {
            if skip_if_locked {
                Err(KernelWorkerError::Locked)?
            }
            eprintln!("waiting for lock file {lock_path:?} to be released");
            flock(_locked_file.as_raw_fd(), FlockArg::LockExclusive)
                .with_context(|| anyhow!("flock on lock file {lock_path:?}"))?;
        }

        Ok(Self {
            _locked_file,
            webget: WebGet::auto_choose()?,
            mode,
            cool_down,
            redirect_logs,
            script_context,
            shown_targets: Default::default(),
            main_dirs,
            tars_dirs,
            incr_patches_dirs,
            build_dirs,
        })
    }

    pub fn mode(&self) -> &Mode {
        &self.mode
    }
    pub fn webget(&self) -> &WebGet {
        &self.webget
    }

    pub fn tars_dirs(&self) -> &TarsDirs {
        &self.tars_dirs
    }
    pub fn incr_patches_dirs(&self) -> &IncrPatchesDirs {
        &self.incr_patches_dirs
    }
    pub fn build_dirs(&self) -> &BuildDirs {
        &self.build_dirs
    }

    pub fn cool_down(&self) -> Option<Duration> {
        self.cool_down
    }

    pub fn script_context(&self) -> &ScriptContext {
        &self.script_context
    }

    pub fn script_context_with_redirects(
        &self,
        log_base_name: &str,
        version: &KernelVersion,
    ) -> Result<Cow<'_, ScriptContext>> {
        let ctx = self.script_context();
        if self.redirect_logs {
            let t = chrono::Utc::now();
            let path = self
                .main_dirs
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

    pub fn fm(&self, for_action: Action) -> FileMake {
        self.mode.fm(for_action, &self.shown_targets)
    }

    pub fn base_dir(&self) -> &Path {
        &self.main_dirs.base_dir
    }

    /// Path to the linux source and build directory
    // Really needed *here* vs. in the proper subsystem? Actually in
    // quite a few places, messy?
    pub fn linux_path(&self) -> FilePath<FileKindChecked> {
        FileKindChecked::path(self.main_dirs.build().append("linux"))
    }

    /// The version of the kernel in the directory at `linux_path()`
    pub fn get_current_kernel_from_makefile(&self) -> Result<Kernel<'_>> {
        Ok(Kernel {
            worker: self,
            version: KernelVersion::from_makefile_in_directory(
                &self.script_context,
                &self.linux_path(),
            )?,
        })
    }

    /// Retrieve the list of stable versions from kernel.org
    pub fn webget_stable_kernel_versions(&self) -> Result<Vec<KernelVersion>> {
        lazy_static! {
            static ref RE: Regex = Regex::new("<title>([^:]+): stable</title>")
                .expect("correct syntax");
        }

        let kdist = self
            .webget()
            .get("https://www.kernel.org/feeds/kdist.xml")?;

        let re: &Regex = &*RE;
        re.captures_iter(&kdist)
            .map(|c| c.get(1).expect("always in regex"))
            .map(|m| -> Result<_> {
                let s = std::str::from_utf8(m.as_bytes())?;
                KernelVersion::from_str(s)
            })
            .collect()
    }

    pub fn kernel_with_version(&self, version: KernelVersion) -> Kernel<'_> {
        Kernel {
            worker: self,
            version,
        }
    }

    /// Get gpg key if necessary
    ///
    /// `touch_file` is relative to `self.script_context.cwd`!
    pub(crate) fn get_gpg_key<P: AsRef<Path> + TargetInfo>(
        &self,
        touch_file: P,
        key_fingerprint: &str,
    ) -> Result<P::Inner, MakeError<Infallible, AnyhowError>> {
        self.fm(Action::Retrieve).make(
            touch_file,
            (),
            |target, _dependencies| -> Result<(), AnyhowError> {
                Gpg::default().recv_key(key_fingerprint)?;
                self.script_context.touch(target.as_ref())?;
                Ok(())
            },
        )
    }
}
