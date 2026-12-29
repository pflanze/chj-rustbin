//! Model the various execution needs and allowances for the
//! kernel-upgrade
//!
//! `Mode` represents which `Action` a user wants to do, and what
//! context (root or non-root) it runs in. It can answer whether a
//! particular action should be carried out, and together with an
//! `Action` value from a make function, it can (via `Mode::fm`)
//! return the appropriatete execution mode (if a build should happen
//! or only the existance and up-to-date-ness of a target be checked).
//!

use std::{fmt::Display, path::PathBuf, time::Duration};

use anyhow::{Result, bail};
use nix::unistd::Uid;

use crate::{
    file_make::{FileMake, FileMakeMode, ShownTargets},
    kernel_upgrade::update::UpdatePrinciple,
    scripting::linux::kernel_version::KernelVersion,
};

/// Each successive action implies all of the former
#[derive(Debug, Clone, Copy)]
pub enum RetrieveBuildAction {
    Retrieve,
    MakeOldconfig,
    Build,
}

impl Display for RetrieveBuildAction {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let s = match self {
            RetrieveBuildAction::Retrieve => "retrieval",
            RetrieveBuildAction::MakeOldconfig => "retrieval / make-oldconfig",
            RetrieveBuildAction::Build => "retrieval / make-oldconfig / build",
        };
        f.write_str(s)
    }
}

#[derive(Debug, Clone)]
pub struct RetrieveBuild {
    pub action: RetrieveBuildAction,
    pub allow_root_builds: bool,
    pub initial_linux_version: Option<KernelVersion>,
    pub initial_config_path: Option<PathBuf>,
    pub skip_if_offline: bool,
    pub check_stable: bool,
    pub report_to: Option<PathBuf>,
}

/// Mirroring `ModeAction` for easy specification to `fm` method (XX
/// should really only two be in use, a RetrieveBuild and Install?)
pub enum Action {
    Retrieve,
    MakeOldconfig,
    Build,
    //
    Install,
}

#[derive(Debug, Clone)]
pub struct Install {
    pub reboot: bool,
    pub autoremove: bool,
    pub autoremove_yes: bool,
}

/// Retrieval- and build modalities
#[derive(Debug, Clone)]
pub enum ModeAction {
    RetrieveBuild(RetrieveBuild),
    Install(Install),
}

/// Retrieval- and build modalities
#[derive(Debug, Clone)]
pub struct Mode {
    pub mode_action: ModeAction,
    pub update_principle: UpdatePrinciple,
    pub cool_down: Option<Duration>,
}

/// Only showing the subset of the Mode information necessary for the
/// report
impl Display for Mode {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match &self.mode_action {
            ModeAction::RetrieveBuild(rb) => {
                let RetrieveBuild {
                    action,
                    allow_root_builds: _,
                    initial_linux_version: _,
                    initial_config_path: _,
                    skip_if_offline: _,
                    check_stable: _,
                    report_to: _,
                } = rb;
                write!(f, "{action}")
            }
            ModeAction::Install(i) => {
                let then_reboot = if i.reboot { " then reboot" } else { "" };
                write!(f, "install{then_reboot}")
            }
        }
    }
}

impl Mode {
    pub fn opt_retrieve_build(&self) -> Option<&RetrieveBuild> {
        match &self.mode_action {
            ModeAction::RetrieveBuild(rb) => Some(rb),
            ModeAction::Install(_) => None,
        }
    }

    pub fn allow_install_only(&self) -> bool {
        // self.opt_retrieve_build().is_none()
        match &self.mode_action {
            ModeAction::RetrieveBuild(_) => false,
            ModeAction::Install(_) => true,
        }
    }

    // Turns out to do the same as fn do_retrieve
    pub fn allow_lock_file_creation(&self) -> bool {
        match &self.mode_action {
            // If these are chosen then if we're running as root then
            // --allow-root-builds must have been given, too, and
            // creating the lock file should be allowed
            ModeAction::RetrieveBuild(_) => true,
            ModeAction::Install(_) => false,
        }
    }

    /// Whether we are asked (directly or indirectly) to retrieve files
    pub fn do_retrieve(&self) -> bool {
        match &self.mode_action {
            ModeAction::RetrieveBuild(_) => true,
            ModeAction::Install(_) => false,
        }
    }

    /// Whether we are asked (directly or indirectly) to use `make oldconfig`
    pub fn do_make_oldconfig(&self) -> bool {
        use RetrieveBuildAction::*;
        match &self.mode_action {
            ModeAction::RetrieveBuild(rb) => match rb.action {
                Retrieve => false,
                MakeOldconfig | Build => true,
            },
            ModeAction::Install(_) => false,
        }
    }

    /// Whether we are asked (directly or indirectly) to build
    pub fn do_build(&self) -> bool {
        use RetrieveBuildAction::*;
        match &self.mode_action {
            ModeAction::RetrieveBuild(rb) => match rb.action {
                Retrieve | MakeOldconfig => false,
                Build => true,
            },
            ModeAction::Install(_) => false,
        }
    }

    /// Whether we are asked to install
    pub fn opt_install(&self) -> Option<&Install> {
        match &self.mode_action {
            ModeAction::RetrieveBuild(_) => None,
            ModeAction::Install(i) => Some(i),
        }
    }

    /// Whether we are asked to reboot
    pub fn do_reboot(&self) -> bool {
        match &self.mode_action {
            ModeAction::RetrieveBuild(_) => false,
            ModeAction::Install(i) => i.reboot,
        }
    }

    /// A `FileMake` in the suitable mode (build vs. check-only) for
    /// the given action for this operation mode
    pub fn fm(
        &self,
        for_action: Action,
        shown_targets: &ShownTargets,
    ) -> FileMake {
        let build = || FileMake {
            mode: FileMakeMode::Build,
            shown_targets: shown_targets.clone(),
            ignored_errors: Default::default(),
        };
        let check = || FileMake {
            mode: FileMakeMode::ReportMissing,
            shown_targets: shown_targets.clone(),
            ignored_errors: Default::default(),
        };
        if self.allow_install_only() {
            use Action::*;
            match for_action {
                Retrieve | MakeOldconfig | Build => check(),
                Install => build(),
            }
        } else {
            build()
        }
    }

    pub fn check_uid(&self, uid: Uid) -> Result<()> {
        match &self.mode_action {
            ModeAction::RetrieveBuild(rb) => {
                if uid.is_root() && !rb.allow_root_builds {
                    bail!(
                        "root is not allowed to retrieve files or build \
                         unless --allow-root-builds is given"
                    )
                } else {
                    Ok(())
                }
            }
            ModeAction::Install(_) => {
                if uid.is_root() {
                    Ok(())
                } else {
                    bail!("install requires root permissions")
                }
            }
        }
    }
}
