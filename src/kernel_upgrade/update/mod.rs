use std::path::PathBuf;

use anyhow::{anyhow, bail, Context, Result};
use lazy_result::{lazyresult, TryForce};

use crate::{
    impl_display_for_value_enum,
    kernel_upgrade::{kernel::Kernel, kernel_worker::KernelWorker},
    util::display_vec::DisplayItems,
};

pub mod via_incr_patch;
pub mod via_tar;

/// How to update the kernel source directory to newer point releases
/// (sublevel increments of the kernel version)
#[derive(Debug, Clone, Copy, PartialEq, Eq, clap::ValueEnum)]
pub enum UpdatePrinciple {
    /// Via incremental patch file after retrieving the initial
    /// download as `tar.xz`; disadvantage: patch files are only
    /// secured via automatic signature.
    IncrPatch,
    /// Via retrieval of the full `tar.xz` file also for each point
    /// release. The disadvantage being that the download is way
    /// larger.
    Tar,
}

impl_display_for_value_enum!(UpdatePrinciple);

pub struct UpdateContext<'w> {
    pub worker: &'w KernelWorker,
    pub current_kernel: Kernel<'w>,
}

pub struct UpdateReturn<'w> {
    /// Last kernel that was fetched, may be in cooling thus ahead of
    /// `current_kernel`
    pub current_fetched_kernel: Kernel<'w>,
    /// *Unpacked* kernel ready to build
    pub current_kernel: Kernel<'w>,
    pub num_updates_fetched_or_checked: usize,
    pub num_updates_cooling: usize,
    pub num_updates_applied: usize,
    pub cooling_paths: Option<Vec<PathBuf>>,
}

impl<'w> UpdateReturn<'w> {
    fn new(current_kernel: Kernel<'w>) -> Self {
        let current_fetched_kernel = current_kernel.clone();
        Self {
            current_kernel,
            current_fetched_kernel,
            num_updates_fetched_or_checked: 0,
            num_updates_cooling: 0,
            num_updates_applied: 0,
            cooling_paths: None,
        }
    }
}

impl UpdatePrinciple {
    /// Fetch, verify, cool-down kernel source updates and apply them
    /// to the build directory
    ///
    /// Does nothing in non-retrieval (i.e. root) mode.
    pub fn run<'w>(
        &self,
        update_context: UpdateContext<'w>,
    ) -> Result<UpdateReturn<'w>> {
        let UpdateContext {
            worker,
            current_kernel,
        } = update_context;

        let original_current_version = current_kernel.version().clone();
        let mut ret = UpdateReturn::new(current_kernel);

        let mode = worker.mode();

        if !mode.do_retrieve() {
            return Ok(ret);
        }

        let stable_kernel_version_on_track = lazyresult! {
            let stable_kernel_versions = worker.webget_stable_kernel_versions()?;
            let matching_versions: Vec<_> =  stable_kernel_versions.iter().filter(
                |stable| stable.on_patchlevel() == original_current_version.on_patchlevel()
            ).collect();
            match matching_versions.as_slice() {
                [version] => Ok((*version).clone()),
                [] => bail!(
                    "the current kernel version {original_current_version} is not on \
                     one of the indicated stable version tracks: {}",
                    DisplayItems(&stable_kernel_versions)
                ),
                _ => bail!(
                    "there is more than one kernel on the \
                     same stable version track: {}",
                    DisplayItems(&stable_kernel_versions)
                ),

            }
        };

        // (XX a bit weird to require the Kernel, the place is the
        // same anyway and the version doesn't matter, thus the worker
        // is all it really needs, if `make_oldconfig()` is moved to
        // the worker.)
        let mut possibly_make_oldconfig =
            |current_kernel: &Kernel| -> Result<()> {
                eprintln!("current kernel = {}", current_kernel.version());

                if mode.do_make_oldconfig() {
                    // There are no cooling errors here as no
                    // changes are being applied.
                    current_kernel
                        .make_oldconfig()
                        .context("running make oldconfig")?;
                } else {
                    eprintln!(
                        "skipping `make oldconfig` since running in {} mode",
                        mode
                    );
                }
                Ok(())
            };

        let update = match self {
            UpdatePrinciple::IncrPatch => via_incr_patch::update,
            UpdatePrinciple::Tar => via_tar::update,
        };
        update(
            &stable_kernel_version_on_track,
            &mut possibly_make_oldconfig,
            &mut ret,
        )?;
        let UpdateReturn {
            current_kernel,
            current_fetched_kernel: _,
            num_updates_fetched_or_checked,
            num_updates_cooling,
            num_updates_applied,
            cooling_paths: _,
        } = &ret;

        // (todo: plurality)
        match self {
            UpdatePrinciple::IncrPatch => println!(
                "kernel-upgrade: \
                 fetched or checked {num_updates_fetched_or_checked} patch(es), \
                 of which \
                 {num_updates_applied} is/were applied and \
                 {num_updates_cooling} is/are cooling"
            ),
            UpdatePrinciple::Tar => println!(
                "kernel-upgrade: \
                 fetched or checked {num_updates_fetched_or_checked} tar file(s), \
                 of which \
                 {num_updates_applied} is/were unpacked and \
                 {num_updates_cooling} is/are cooling"
            ),
        }

        // Check whether the retrieved version of the kernel is one of
        // the officially stable ones
        let do_check_stable = mode
            .opt_retrieve_build()
            .map(|rb| rb.check_stable)
            .unwrap_or(false);
        if do_check_stable {
            let stable = stable_kernel_version_on_track.try_force()?;
            let cur = current_kernel.version();
            if !(stable.on_patchlevel() == cur.on_patchlevel()) {
                Err(anyhow!(
                    "the current kernel version {cur} is not on \
                     the expected stable version track: {cur} vs. {stable}"
                ))?
            }
        }

        Ok(ret)
    }
}
