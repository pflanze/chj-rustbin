use std::{
    fmt::Display,
    fs::{remove_dir_all, remove_file},
    num::NonZeroUsize,
    path::{Path, PathBuf},
    str::FromStr,
    sync::Arc,
    time::Duration,
};

use anyhow::{Context, Result, anyhow};
use cj_path_util::path_util::AppendToPath;
use clap::Parser;

use chj_rustbin::{
    file_make::{CoolDownMessage, MakeErrorInfo},
    kernel_upgrade::{
        get_hashes_and_patch::LINUX_PATCHING_EXTENSION,
        get_tar_and_unpack::GetTarAndUnpack,
        kernel_worker::{KernelWorker, KernelWorkerError, KernelWorkerOpts},
        mode::{Install, Mode, ModeAction, RetrieveBuild, RetrieveBuildAction},
        update::{UpdatePrinciple, UpdateReturn},
    },
    path::add_ext::AddExt,
    script_tools::ScriptContext,
    scripting::linux::kernel_version::KernelVersion,
    util::{
        ask_yn::ask_yn,
        display_vec::DebugItems,
        network_interface::{SummarizeAs, external_interfaces},
        num_hardware_threads::num_hardware_threads,
    },
    utillib::{into_arc_path::IntoArcPath, show_list::ShowList},
};
use fancy_duration::FancyDuration;
use glob::Pattern;
use libc::uid_t;
use log::{debug, info};
use nix::unistd::{Uid, getuid};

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

#[derive(clap::Subcommand, Debug)]
enum Command {
    /// This must be run as non-root user, unless `--allow-root-builds` is given
    /// which disables this check.
    Update {
        /// Allow the root user to retrieve kernel sources and build
        /// them. Not recommended.
        #[clap(long)]
        allow_root_builds: bool,

        /// Exit without error if no public network interface is active
        #[clap(long)]
        skip_if_offline: bool,

        /// Omit checking whether the retrieved version of the kernel is one of the
        /// officially stable ones
        #[clap(long)]
        no_check_stable: bool,

        /// Run `make oldconfig` to update the `.config` file for each point update;
        /// this is recommended to potentially improve the precision of the config
        /// updates (the default is false, though, as a secure default). This is
        /// implied by `--build`.
        #[clap(short, long)]
        make_oldconfig: bool,

        /// Build the kernel after updating it (default: false)
        #[clap(short, long)]
        build: bool,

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

        /// The version of linux to start from if `BASE_DIR/build/`
        /// does not contain a `linux` subdir.
        ///
        /// This is just the version started from--it will be updated
        /// to the newest current release of the same kernel line
        /// before being built.
        ///
        /// If not given, an error is reported in this situation. Note
        /// that while applying changes during an update of the build
        /// directory to a newer release, the build directory is
        /// temporarily renamed, and if interrupted, the program will
        /// be returning an error forever after if run
        /// automatically. It is thus recommended to always specify
        /// this argument, unless you have a special need to not
        /// deviate from kernel contents you initially provided
        /// unpacked (like, you applied custom patches).
        initial_linux_version: Option<KernelVersion>,

        /// If `BASE_DIR/build/` does not contain a `linux` subdir and
        /// hence a kernel is freshly unpacked, copy the file given
        /// here into it as the `.config` file before running `make
        /// oldconfig` for the first time. If not provided, the Linux
        /// build process will create its default configuration
        /// instead.
        initial_config_path: Option<PathBuf>,
    },

    /// Install an already-built kernel. This must be run as root. It
    /// does verify that the kernel was actually built, and if it
    /// isn't, returns an error.
    Install {
        /// Before installation (so that the boot menu is updated
        /// correctly), delete files from `/boot` and dirs from
        /// `/lib/modules/` that have versions on the same patchlevel
        /// (x.y for x.y.z) track, but have z at least 3 steps lower
        /// than *the currently running kernel* (not the new kernel to
        /// be installed). Retains config files. Ask for confirmation
        /// (use `--autoremove-yes` to avoid the question).
        #[clap(long)]
        autoremove: bool,

        /// Like `--autoremove` but do not ask for confirmation.
        #[clap(long)]
        autoremove_yes: bool,

        /// If installation was successful, reboot the machine
        #[clap(long)]
        reboot: bool,
    },
}

#[derive(clap::Parser, Debug)]
#[clap(next_line_help = true)]
/// Upgrade the Linux kernel on the local system (give long-form
/// --help for full help)
///
/// This fetches / updates a local copy of the kernel sources, builds
/// them, reports the need for an upgrade, and installs them. It
/// verifies the cryptographic signatures / signed hashes on all
/// downloaded files.
///
/// It is meant to be run from two user accounts, via the two
/// subcommands: with `update` as a normal user, and then when the
/// need to install/reboot arises (which can be reported via
/// `--report-to`), it can be run again as root with the same base
/// directory argument and the `install` subcommand.
///
/// So far this has only been tested on Debian, please report issues
/// on other distros.
struct Opts {
    /// Say some more things about what's being done, in addition to
    /// the file making actions.
    #[clap(short, long)]
    verbose: bool,

    /// Say yet more things than --verbose (for debugging)
    #[clap(short, long)]
    debug: bool,

    /// For development only: fake user id.
    #[clap(long)]
    dev_force_uid: Option<uid_t>,

    /// Exit silently if another instance is running
    #[clap(long)]
    skip_if_locked: bool,

    /// Number of cores to use (default: try to determine automatically)
    #[clap(short = 'j', long)]
    num_cores: Option<NonZeroUsize>,

    /// Do not redirect the output of make processes to log files,
    /// instead just let it show up on stdout/stderr.
    #[clap(long)]
    no_redirect_logs: bool,

    /// Only apply patches and build the code once the patch has
    /// reached the given age
    #[clap(long)]
    cool_down: Option<FancyDuration<Duration>>,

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

    /// How to update the kernel source directory to newer point releases
    /// (sublevel increments of the kernel version)
    ///
    /// `IncrPatch`: via incremental patch file after retrieving the initial
    /// download as `tar.xz`; disadvantage: patch files are only
    /// secured via automatic signature.
    ///
    /// `Tar`: via retrieval of the full `tar.xz` file also for each point
    /// release. The disadvantage being that the download is way
    /// larger.
    #[clap(value_enum)]
    update_principle: UpdatePrinciple,

    #[clap(subcommand)]
    command: Command,
}

struct ProcessedOpts {
    verbose: bool,
    debug: bool,
    skip_if_locked: bool,
    mode: Mode,
    num_cores: Option<NonZeroUsize>,
    redirect_logs: bool,
    base_dir: PathBuf,
}

impl TryFrom<Opts> for ProcessedOpts {
    type Error = anyhow::Error;

    fn try_from(value: Opts) -> std::result::Result<Self, Self::Error> {
        let Opts {
            verbose,
            debug,
            dev_force_uid,
            skip_if_locked,
            num_cores,
            no_redirect_logs,
            base_dir,
            command,
            cool_down,
            update_principle,
        } = value;

        let mode = match command {
            Command::Update {
                allow_root_builds,
                skip_if_offline,
                no_check_stable,
                make_oldconfig,
                build,
                report_to,
                initial_linux_version,
                initial_config_path,
            } => {
                let action = if build {
                    RetrieveBuildAction::Build
                } else if make_oldconfig {
                    RetrieveBuildAction::MakeOldconfig
                } else {
                    RetrieveBuildAction::Retrieve
                };
                Mode {
                    mode_action: ModeAction::RetrieveBuild(RetrieveBuild {
                        action,
                        allow_root_builds,
                        initial_linux_version,
                        initial_config_path,
                        skip_if_offline,
                        check_stable: !no_check_stable,
                        report_to,
                    }),
                    update_principle,
                    cool_down: cool_down.map(|d| d.0),
                }
            }
            Command::Install {
                reboot,
                autoremove,
                autoremove_yes,
            } => Mode {
                mode_action: ModeAction::Install(Install {
                    reboot,
                    autoremove,
                    autoremove_yes,
                }),
                update_principle,
                cool_down: cool_down.map(|d| d.0),
            },
        };

        let uid = if let Some(uid) = dev_force_uid {
            Uid::from_raw(uid)
        } else {
            getuid()
        };
        mode.check_uid(uid)?;

        Ok(Self {
            verbose,
            debug,
            skip_if_locked,
            mode,
            num_cores,
            redirect_logs: !no_redirect_logs,
            base_dir,
        })
    }
}

/// Delete files from `/boot` and dirs from `/lib/modules/` that have
/// versions on the same patchlevel (x.y for x.y.z) track, but have z
/// at least 3 steps lower than `running_kernel_version`. Retains
/// config files. Asks for confirmation if `ask` is true.
fn autoremove(
    ctx: &ScriptContext,
    running_kernel_version: &KernelVersion,
    ask: bool,
) -> Result<()> {
    info!("autoremove(running_kernel_version: {running_kernel_version})");
    let tracked_kernel_version = running_kernel_version.on_patchlevel();

    let version_needs_cleaning = |version: &KernelVersion| -> bool {
        let res = version.on_patchlevel() == tracked_kernel_version && {
            if let Some(steps) = running_kernel_version
                .sublevel
                .checked_sub(version.sublevel)
            {
                steps >= 3
            } else {
                false
            }
        };
        debug!("version {version} needs cleaning: {res}");
        res
    };

    let mut delpaths = Vec::new();

    for path in ctx.ls_paths("/boot/".as_ref(), None)? {
        if let Some(file_name) = path.file_name().and_then(|f| f.to_str()) {
            if let Some((kind, version)) = file_name.split_once('-') {
                let deletable = match kind {
                    "initrd.img" | "vmlinuz" | "System.map" => true,
                    "config" => false,
                    other => {
                        eprintln!(
                            "file {path:?} has unknown file base {other:?}"
                        );
                        false
                    }
                };
                if deletable {
                    let version = KernelVersion::from_str(version)
                        .with_context(|| {
                            anyhow!("parsing version from path {path:?}")
                        })?;
                    if version_needs_cleaning(&version) {
                        delpaths.push((false, path));
                    }
                }
            }
        }
    }

    for path in ctx.ls_paths("/lib/modules/".as_ref(), None)? {
        if let Some(file_name) = path.file_name().and_then(|f| f.to_str()) {
            let version =
                KernelVersion::from_str(file_name).with_context(|| {
                    anyhow!("parsing version from file name of path {path:?}")
                })?;
            if version_needs_cleaning(&version) {
                delpaths.push((true, path));
            }
        }
    }

    if ask && !delpaths.is_empty() {
        let paths: Vec<_> = delpaths.iter().map(|(_, p)| p).collect();
        println!(
            "autoremove found the following stale paths:\n  {:#}",
            DebugItems(&paths)
        );
        if ask_yn("Delete them?")? {
            for (is_dir, path) in delpaths {
                if is_dir {
                    remove_dir_all(&path)
                        .with_context(|| anyhow!("removing dir {path:?}"))?;
                } else {
                    remove_file(&path)
                        .with_context(|| anyhow!("removing file {path:?}"))?;
                }
            }
        }
    }

    Ok(())
}

/// Returns a success report kind and statement
fn run(
    opts: ProcessedOpts,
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
            cool_down: opts.mode.cool_down,
            redirect_logs: opts.redirect_logs,
        },
        ctx,
        opts.mode,
    )?;
    let mode = worker.mode();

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
    let current_kernel = if linux_path.exists() {
        worker.get_current_kernel_from_makefile()?
    } else {
        let report_error = || -> anyhow::Error {
            // Report an error; embed a hint about left-over renamed
            // kernel dirs, if any
            let kernel_dirs = match (|| -> Result<_> {
                //XX can just use outer context right? let linux_path = worker.linux_path();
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
                Ok(kernel_dirs) => kernel_dirs,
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
            anyhow!(
                "directory {linux_path:?} does not exist, please provide \
                 the `INITIAL_LINUX_VERSION` program argument{note}"
            )
        };

        let retrieve_build =
            mode.opt_retrieve_build().ok_or_else(report_error)?;
        let version = retrieve_build
            .initial_linux_version
            .as_ref()
            .ok_or_else(report_error)?;

        let kernel = worker.kernel_with_version(version.clone());

        let kernel_path = match kernel.get_unpacked(worker.linux_path()) {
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
        if let Some(config_path) = &retrieve_build.initial_config_path {
            let target_path = kernel_path.as_path().append(".config");
            worker
                .script_context()
                .cp(config_path, &target_path, None)?;
        }

        kernel
    };

    debug!(
        "running_kernel_version={running_kernel_version}, current_kernel={}",
        current_kernel.version()
    );

    let UpdateReturn {
        current_kernel,
        current_fetched_kernel,
        num_updates_fetched_or_checked: _,
        num_updates_cooling: _,
        num_updates_applied,
        cooling_paths,
    } = mode.update_principle.run(&worker, current_kernel)?;

    let n_hw_threads = num_hardware_threads(opts.num_cores);

    // With --allow-root-builds, this is duplicated with .install()
    // further down as that has a dependency on build anyway, but is
    // cosmetic only.
    if mode.do_build() {
        debug!("running the build");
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

    let upgrade_needed = if current_kernel.version() > &running_kernel_version {
        // (This message has precedence over
        // `UpgradeNeeded::NoButPendingCooldown` (cooling))
        UpgradeNeeded::Upgrade {
            from: running_kernel_version.clone(),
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
                running_kernel_version: running_kernel_version.clone(),
            }
        }
    };

    if let Some(Install {
        reboot: _,
        autoremove: ar,
        autoremove_yes: ar_yes,
    }) = mode.opt_install()
    {
        // Regardless of kernel versions are indicating an upgrade is
        // needed, OK? Really wants its own subcommand?
        {
            // This was meant to be running after checking that
            // installation can go forward, but it's actually only the
            // `.install()` call further below that detects the
            // missing build, but then OK, perhaps it's good to be
            // able to clean up without installing? Well, evil, a
            // separate action would really be cleaner? But then need
            // multi-action invocations really, and clap can't do
            // that.
            if *ar || *ar_yes {
                autoremove(
                    worker.script_context(),
                    &running_kernel_version,
                    !*ar_yes,
                )?;
            }
        }

        if upgrade_needed.is_yes() {
            // Actually *do* need to install and then potentially reboot

            current_kernel
                .install(n_hw_threads)
                .context("installing the kernel")?;

            println!(
                "kernel-upgrade: kernel {} is installed.",
                current_kernel.version()
            );
        }
    }

    Ok((change, upgrade_needed))
}

fn main() -> Result<()> {
    let opts: Opts = Opts::parse();
    // Also checks current uid (a bit hacky):
    let processed_opts = ProcessedOpts::try_from(opts)?;

    if processed_opts.verbose {
        unsafe {
            std::env::set_var("RUST_LOG", "info");
        }
    }
    if processed_opts.debug {
        unsafe {
            std::env::set_var("RUST_LOG", "trace");
        }
    }
    env_logger::init();
    debug!("debugging is enabled");

    let opt_retrieve_build = processed_opts.mode.opt_retrieve_build();
    let (skip_if_offline, opt_report_to) = opt_retrieve_build
        .map(|rb| (rb.skip_if_offline, rb.report_to.clone()))
        .unwrap_or((false, None));

    if skip_if_offline {
        let is_online: bool = external_interfaces()?.summarize();
        if !is_online {
            eprintln!("exiting since there are no active network interfaces");
            return Ok(());
        }
    }

    let do_reboot_if_needed = processed_opts.mode.do_reboot();

    let run_result = run(processed_opts);

    let reboot_needed = if let Some(report_path) = &opt_report_to {
        let (report, reboot_needed) = match run_result {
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
        match run_result {
            Ok((_report_kind, reboot_needed)) => reboot_needed.is_yes(),
            Err(KernelWorkerError::Locked) => return Ok(()),
            Err(e) => Err(e)?,
        }
    };

    if reboot_needed && do_reboot_if_needed {
        ScriptContext::default().cmd("reboot", ())?;
    }
    Ok(())
}
