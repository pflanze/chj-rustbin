use std::{
    convert::Infallible,
    fmt::Display,
    num::NonZeroUsize,
    path::{Path, PathBuf},
    sync::Arc,
    time::Duration,
};

use anyhow::{anyhow, Context, Result};
use cj_path_util::path_util::AppendToPath;
use clap::Parser;

use chj_rustbin::{
    easy_webget::GetToFileError,
    file_make::{CoolDownMessage, MakeError, MakeErrorInfo},
    kernel_upgrade::{
        get_hashes_and_patch::{
            GetAndApplyError, GetHashesAndPatch, LINUX_PATCHING_EXTENSION,
        },
        get_tar_and_unpack::GetTarAndUnpack,
        kernel_worker::{KernelWorker, KernelWorkerError, KernelWorkerOpts},
        mode::{Action, Mode},
    },
    path::add_ext::AddExt,
    script_tools::ScriptContext,
    scripting::linux::kernel_version::KernelVersion,
    util::{
        anyhow::OrAnyhowError,
        display_vec::DisplayItems,
        network_interface::{external_interfaces, SummarizeAs},
        num_hardware_threads::num_hardware_threads,
    },
    utillib::{into_arc_path::IntoArcPath, show_list::ShowList},
};
use external_webget::RequestError;
use fancy_duration::FancyDuration;
use glob::Pattern;
use libc::uid_t;
use nix::unistd::{getuid, Uid};

enum ReportKind {
    NoChange,
    NewKernelReady,
}

impl Display for ReportKind {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let msg = match self {
            ReportKind::NoChange => "no-change",
            ReportKind::NewKernelReady => "new-kernel-ready",
        };
        f.write_str(msg)
    }
}

#[derive(Debug)]
enum UpgradeNeeded {
    No {
        running_kernel_version: KernelVersion,
    },
    NoButPendingCooldown {
        running_kernel_version: KernelVersion,
        cooling_kernel_version: KernelVersion,
    },
    Upgrade {
        from: KernelVersion,
        to: KernelVersion,
        base_path: Arc<Path>,
    },
}

impl UpgradeNeeded {
    fn is_yes(&self) -> bool {
        match self {
            UpgradeNeeded::No {
                running_kernel_version: _,
            } => false,
            UpgradeNeeded::NoButPendingCooldown {
                running_kernel_version: _,
                cooling_kernel_version: _,
            } => false,
            UpgradeNeeded::Upgrade {
                from: _,
                to: _,
                base_path: _,
            } => true,
        }
    }
}

impl Display for UpgradeNeeded {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            UpgradeNeeded::No {
                running_kernel_version: at,
            } => write!(f, "no-reboot-needed (running {at})"),
            UpgradeNeeded::NoButPendingCooldown {
                running_kernel_version: at,
                cooling_kernel_version: cooling,
            } => write!(
                f,
                "no-reboot-needed-but-pending-cooldown \
                 (running {at}, cooling {cooling})"
            ),
            UpgradeNeeded::Upgrade {
                from,
                to,
                base_path,
            } => {
                write!(
                    f,
                    "need-reboot from {from} to {to} at: {}",
                    base_path.display()
                )
            }
        }
    }
}

#[derive(clap::Parser, Debug)]
#[clap(next_line_help = true)]
/// Upgrade the Linux kernel on the local system
///
/// This fetches / updates a local copy of the kernel sources, builds
/// them, reports the need for an upgrade, and installs them. It
/// verifies the cryptographic signatures / signed hashes on all
/// downloaded files.
///
/// It is meant to be run from two user accounts, in two modes: with
/// `--build` as a normal user, and then when the need to
/// install/reboot arises (which can be reported via `--report-to`),
/// it can be run again as root with the same base directory argument
/// and the `--install` or `--install-and-reboot` argument.
///
/// So far this has been tested on Debian.
struct Opts {
    /// For development only: fake user id.
    #[clap(long)]
    dev_force_uid: Option<uid_t>,

    /// Omit checking whether the retrieved version of the kernel is one of the
    /// officially stable ones
    #[clap(long)]
    no_check_stable: bool,

    /// Exit silently if another instance is running
    #[clap(long)]
    skip_if_locked: bool,

    /// Exit without error if no public network interface is active
    #[clap(long)]
    skip_if_offline: bool,

    /// Only apply patches and build the code once the patch has
    /// reached the given age
    #[clap(long)]
    cool_down: Option<FancyDuration<Duration>>,

    /// Run `make oldconfig` to update the `.config` file for each point update;
    /// this is recommended to potentially improve the precision of the config
    /// updates (the default is false, though, as a secure default). This is
    /// implied by `--build`.
    #[clap(short, long)]
    make_oldconfig: bool,

    /// Build the kernel after updating it (default: false)
    #[clap(short, long)]
    build: bool,

    /// Install an already-built kernel. This must be run as root, and
    /// conflicts with `--make-oldconfig` and `--build`. It does
    /// verify that the kernel was actually built, and if it isn't,
    /// returns an error, as the kernel is supposed to get built as
    /// non-root user, unless `--allow-root-builds` is given which
    /// disables this check.
    #[clap(long)]
    install: bool,

    /// Does `--install`, then if successful reboots the machine
    #[clap(long)]
    install_and_reboot: bool,

    /// Allow the root user to retrieve kernel sources and build
    /// them. Not recommended.
    #[clap(long)]
    allow_root_builds: bool,

    /// Number of cores to use (default: try to determine automatically)
    #[clap(short = 'j', long)]
    num_cores: Option<NonZeroUsize>,

    /// Do not redirect the output of make processes to log files,
    /// instead just let it show up on stdout/stderr.
    #[clap(long)]
    no_redirect_logs: bool,

    /// Write a report consisting of a first line that is one of the strings
    /// `no-change`, `new-kernel-ready`, `error`, a second line
    /// `no-reboot-needed` or `need-reboot ` followed by the running and
    /// ready-to-install version, and then in the latter cases some more
    /// information (the kernel version and path, or the error message). This is
    /// in addition to the normal reporting via stdout/stderr (but that might be
    /// redirected to a log file, hence this option), but the exit code is
    /// changed to always be 0 when the program manages to finish writing the
    /// report file.
    #[clap(long)]
    report_to: Option<PathBuf>,

    /// Path to the base directory optionally containing a "linux"
    /// subdir with the kernel sources. "hashes", "patches", "configs"
    /// and "stamps" subdirs and a ".kernel-upgrade.flock" file will
    /// be created.
    ///
    /// Currently, only ever use the same base directory for the same
    /// `version.patchlevel` version of the linux kernel;
    /// `kernel-upgrade` will (currently) not update to a new
    /// patchlevel version automatically!  And the downloaded files
    /// can currently conflict when using the same base directory for
    /// different patchlevel versions. (Todo: improve)
    base_dir: PathBuf,

    /// If `BASE_DIR/build/` does not contain a `linux` subdir, please
    /// specify the version of linux that should be downloaded (it is
    /// signature-checked and unpacked). Once the linux directory
    /// exists, this argument is ignored. Also, this is just the
    /// version of the snapshot that is downloaded, `kernel-upgrade`
    /// will afterwards automatically update the sublevel (of
    /// `version.patchlevel.sublevel`) to the newest available.
    initial_linux_version: Option<KernelVersion>,

    /// If `BASE_DIR/build/` does not contain a `linux` subdir and
    /// hence a kernel is freshly unpacked, copy the file given here
    /// into it as `.config` file before running `make oldconfig` for
    /// the first time.
    initial_config_path: Option<PathBuf>,
}

struct ProcessedOpts {
    check_stable: bool,
    skip_if_locked: bool,
    skip_if_offline: bool,
    cool_down: Option<Duration>,
    mode: Mode,
    num_cores: Option<NonZeroUsize>,
    redirect_logs: bool,
    // (Should this only be for <= Mode::Build / "non-root"?)
    report_to: Option<PathBuf>,
    base_dir: PathBuf,
    // In some situations always None / unused
    initial_linux_version: Option<KernelVersion>,
    initial_config_path: Option<PathBuf>,
}

impl TryFrom<Opts> for ProcessedOpts {
    type Error = anyhow::Error;

    fn try_from(value: Opts) -> std::result::Result<Self, Self::Error> {
        let Opts {
            dev_force_uid,
            no_check_stable,
            skip_if_locked,
            skip_if_offline,
            cool_down,
            make_oldconfig,
            build,
            install,
            install_and_reboot,
            allow_root_builds,
            num_cores,
            no_redirect_logs,
            report_to,
            base_dir,
            initial_linux_version,
            initial_config_path,
        } = value;

        let wanted_action = if install_and_reboot {
            Action::Install { reboot: true }
        } else if install {
            Action::Install { reboot: false }
        } else if build {
            Action::Build
        } else if make_oldconfig {
            Action::MakeOldconfig
        } else {
            Action::Retrieve
        };

        let mode = Mode {
            wanted_action,
            allow_root_builds,
        };

        let uid = if let Some(uid) = dev_force_uid {
            Uid::from_raw(uid)
        } else {
            getuid()
        };
        mode.check_uid(uid)?;

        let initial_linux_version = if mode.allow_install_only() {
            if initial_linux_version.is_some() {
                eprintln!(
                    "note: initial linux version was provided but is \
                     unused since running install only"
                );
            }
            None
        } else {
            initial_linux_version
        };

        Ok(Self {
            check_stable: !no_check_stable,
            skip_if_locked,
            skip_if_offline,
            cool_down: cool_down.map(|d| d.0),
            mode,
            num_cores,
            redirect_logs: !no_redirect_logs,
            report_to,
            base_dir,
            initial_linux_version,
            initial_config_path,
        })
    }
}

/// Returns a success report kind and statement
fn run(
    opts: &ProcessedOpts,
) -> Result<(ReportKind, UpgradeNeeded), KernelWorkerError> {
    let ctx = ScriptContext {
        x: Some(1),
        cwd: None,
        output: None,
    };

    let running_kernel_version = KernelVersion::of_running_kernel()?;

    let worker = KernelWorker::new(
        (&opts.base_dir).into_arc_path(),
        KernelWorkerOpts {
            skip_if_locked: opts.skip_if_locked,
            refuse_lock_file_creation: !opts.mode.allow_lock_file_creation(),
            cool_down: opts.cool_down,
            redirect_logs: opts.redirect_logs,
        },
        ctx,
        opts.mode,
    )?;

    // Prepare return value for finishing when cooling is needed
    let with_cooling =
        |change: ReportKind,
         cooling_paths: &[PathBuf],
         // The *newest* of all cooling kernel versions
         cooling_kernel_version: &KernelVersion| {
            eprintln!("{}", CoolDownMessage(cooling_paths));

            // (Ugly to have this heavy logic here and in a
            // ~similar again way later on)
            let running_kernel_version = running_kernel_version.clone();
            let upgrade_needed =
                if *cooling_kernel_version == running_kernel_version {
                    UpgradeNeeded::No {
                        running_kernel_version,
                    }
                } else {
                    UpgradeNeeded::NoButPendingCooldown {
                        running_kernel_version,
                        cooling_kernel_version: cooling_kernel_version.clone(),
                    }
                };

            Ok((change, upgrade_needed))
        };

    let linux_path = worker.linux_path();
    let mut current_kernel = if linux_path.exists() {
        worker.get_current_kernel_from_makefile()?
    } else {
        let Some(version) = &opts.initial_linux_version else {
            // Report an error; embed a hint about left-over renamed
            // kernel dirs, if any
            let kernel_dirs = match (|| -> Result<_> {
                let linux_path = worker.linux_path();
                let dir = linux_path
                    .parent()
                    .ok_or_else(|| anyhow!("no parent for {linux_path:?}"))?;
                let file_name = linux_path.file_name().with_context(|| {
                    anyhow!("getting file_name for {linux_path:?}")
                })?;
                let extended_escaped_file_name = Pattern::escape(
                    file_name
                        .as_path()
                        .add_ext(LINUX_PATCHING_EXTENSION)?
                        .to_str()
                        .ok_or_else(|| anyhow!("why?"))?,
                );
                let glob =
                    format!("{}*", extended_escaped_file_name).parse()?;
                let paths =
                    worker.script_context().ls_paths(&dir, Some(&glob))?;
                Ok(format!("{:#}", ShowList(&paths)))
            })() {
                Ok(s) => s,
                Err(e) => {
                    format!("can't display linux paths: {e:#}")
                }
            };
            let note = if kernel_dirs.is_empty() {
                kernel_dirs
            } else {
                format!(
                    "\nNote: there are left-over kernel dirs, \
                     you may want to check those:\n    \
                     {kernel_dirs}"
                )
            };
            Err(anyhow!(
                "directory {linux_path:?} does not exist, please provide \
                 the `INITIAL_LINUX_VERSION` program argument{note}"
            ))?
        };

        let kernel = worker.kernel_with_version(version.clone());

        let kernel_path = match kernel.get_unpacked() {
            Ok(path) => path,
            Err(e) => {
                if let Some(paths) = e.maybe_not_old_enough() {
                    return with_cooling(
                        ReportKind::NoChange,
                        paths,
                        kernel.version(),
                    );
                } else {
                    return Err(e).context("getting unpacked kernel")?;
                }
            }
        };
        if let Some(config_path) = &opts.initial_config_path {
            let target_path = kernel_path.as_path().append(".config");
            worker
                .script_context()
                .cp(config_path, &target_path, None)?;
        }

        kernel
    };

    let mut current_fetched_kernel = current_kernel.clone();
    let mut num_updates_fetched_or_checked = 0;
    let mut num_updates_cooling = 0;
    let mut num_updates_applied = 0;
    let mut cooling_paths = None;

    if opts.mode.do_retrieve() {
        let Err(e) =
            (|| -> Result<Infallible, OrAnyhowError<GetAndApplyError>> {
                // Retrieve and apply as far as possible, if
                // application isn't possible, still continue to
                // retrieve till the end of the upstream chain (to get
                // the files early so they can cool down). Thus have a
                // second iteration variable for the latter (for the
                // actual incrementing, whereas `current_kernel` is
                // only written to until that ends).
                let mut do_apply = true;
                loop {
                    if do_apply {
                        eprintln!(
                            "current kernel = {}",
                            current_kernel.version()
                        );

                        if opts.mode.do_make_oldconfig() {
                            // There are no cooling errors here as no
                            // changes are being applied.
                            current_kernel
                                .make_oldconfig()
                                .context("running make oldconfig")?;
                        } else {
                            eprintln!(
                                "skipping `make oldconfig` since running in {} mode",
                                opts.mode
                            );
                        }
                    }

                    let patch = current_fetched_kernel
                        .the_patch_to_the_next_point_version();
                    if do_apply {
                        match patch.get_and_apply() {
                            Ok(kernel) => {
                                current_kernel = kernel;
                                num_updates_applied += 1;
                            }
                            Err(e) => {
                                if let Some(paths) = e.maybe_not_old_enough() {
                                    // Stop applying further patches
                                    // from here onwards (even if they
                                    // are old enough, since this
                                    // kernel has not been applied so
                                    // it would fail--OK *should* just
                                    // fail in not old enough again
                                    // since it should first want to
                                    // apply the older patch but
                                    // currently it doesn't work that
                                    // way)
                                    do_apply = false;
                                    cooling_paths = Some(paths.to_vec());
                                    eprintln!("{}", CoolDownMessage(paths));
                                    num_updates_cooling += 1;
                                } else {
                                    Err(OrAnyhowError::Typed(e))?
                                }
                            }
                        }
                    } else {
                        match patch.get_checked() {
                            Ok(_path) => (),
                            Err(e) => {
                                if let Some(paths) = e.maybe_not_old_enough() {
                                    eprintln!("{}", CoolDownMessage(paths));
                                    num_updates_cooling += 1;
                                } else {
                                    // Wrap the error to get to the
                                    // same error type as above
                                    // (ugh?):
                                    //
                                    // pub type GetAndApplyError =
                                    //     MakeError<OrAnyhowError<GetCheckedError>, AnyhowError>;
                                    Err(OrAnyhowError::Typed(
                                        MakeError::Dependency(
                                            OrAnyhowError::Typed(e),
                                        ),
                                    ))?
                                }
                            }
                        }
                    }

                    // In all cases, move the fetch cursor forward
                    current_fetched_kernel = current_fetched_kernel
                        .worker()
                        .kernel_with_version(patch.to_version());

                    num_updates_fetched_or_checked += 1;
                }
            })();

        // No need to check since that has been caught locally in the
        // loop already
        // if let Some(paths) = e.maybe_not_old_enough() {
        //     return with_cooling(paths, current_kernel);
        // }

        match &e {
            OrAnyhowError::Typed(MakeError::Dependency(
                OrAnyhowError::Typed(MakeError::Dependency(
                    MakeError::BuildAction(GetToFileError::RequestError(
                        RequestError::NotFound(url),
                    )),
                )),
            )) => {
                eprintln!("upstream has no patch at {url:?}");
            }
            _ => Err(e).context("getting and applying kernel patch")?,
        }

        // (todo: plurality)
        println!(
            "kernel-upgrade: \
             fetched or checked {num_updates_fetched_or_checked} patch(es), \
             of which \
             {num_updates_applied} is/were applied and \
             {num_updates_cooling} is/are cooling"
        );

        // Check whether the retrieved version of the kernel is one of
        // the officially stable ones
        if opts.check_stable {
            let stable_kernel_versions =
                worker.webget_stable_kernel_versions()?;
            let cur = current_kernel.version();
            if !stable_kernel_versions
                .iter()
                .any(|stable| stable.on_patchlevel() == cur.on_patchlevel())
            {
                Err(anyhow!(
                    "the current kernel version {cur} is not on \
                     one of the indicated stable version tracks: {}",
                    DisplayItems(&stable_kernel_versions)
                ))?
            }
        }
    }

    let n_hw_threads = num_hardware_threads(opts.num_cores);

    // With --allow-root-builds, this is duplicated with .install()
    // further down as that has a dependency on build anyway, but is
    // cosmetic only.
    if opts.mode.do_build() {
        current_kernel
            .build(n_hw_threads)
            .context("building the kernel")?;
        println!(
            "kernel-upgrade: kernel {} is built.",
            current_kernel.version()
        );
    }

    let change = if num_updates_applied == 0 {
        ReportKind::NoChange
    } else {
        ReportKind::NewKernelReady
    };

    let reboot_needed = if current_kernel.version() > &running_kernel_version {
        // (This message has precedence over
        // `UpgradeNeeded::NoButPendingCooldown` (cooling))
        UpgradeNeeded::Upgrade {
            from: running_kernel_version,
            to: current_kernel.version().clone(),
            base_path: current_kernel.worker().base_dir().into_arc_path(),
        }
    } else {
        if let Some(cooling_paths) = cooling_paths {
            // Early return to avoid running into cooling error again
            // in `do_install` below (would have to analyze the error
            // again, there). Note: this path is not taken if there is
            // a need to install/reboot into `current_kernel` as
            // detected above; this means coolings are kept silence in
            // that case.
            return with_cooling(
                change,
                &cooling_paths,
                current_fetched_kernel.version(),
            );
        } else {
            UpgradeNeeded::No {
                running_kernel_version,
            }
        }
    };

    if reboot_needed.is_yes() {
        // Actually *do* need to install and then potentially reboot
        if opts.mode.do_install() {
            current_kernel
                .install(n_hw_threads)
                .context("installing the kernel")?;
            println!(
                "kernel-upgrade: kernel {} is installed.",
                current_kernel.version()
            );
        }
    }

    Ok((change, reboot_needed))
}

fn main() -> Result<()> {
    let opts: Opts = Opts::parse();
    // Also checks current uid (a bit hacky):
    let processed_opts = ProcessedOpts::try_from(opts)?;

    if processed_opts.skip_if_offline {
        let is_online: bool = external_interfaces()?.summarize();
        if !is_online {
            eprintln!("exiting since there are no active network interfaces");
            return Ok(());
        }
    }

    let reboot_needed = if let Some(report_path) = &processed_opts.report_to {
        let (report, reboot_needed) = match run(&processed_opts) {
            Ok((report_kind, reboot_needed)) => (
                format!("{report_kind}\n{reboot_needed}\n"),
                reboot_needed.is_yes(),
            ),
            Err(KernelWorkerError::Locked) => return Ok(()),
            Err(e) => (format!("error\n{e:#}\n"), false),
        };
        std::fs::write(report_path, report)
            .with_context(|| anyhow!("writing report to {report_path:?}"))?;
        reboot_needed
    } else {
        match run(&processed_opts) {
            Ok((_report_kinde, reboot_needed)) => reboot_needed.is_yes(),
            Err(KernelWorkerError::Locked) => return Ok(()),
            Err(e) => Err(e)?,
        }
    };

    if reboot_needed && processed_opts.mode.do_reboot() {
        ScriptContext::default().cmd("reboot", ())?;
    }
    Ok(())
}
