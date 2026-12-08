use std::{path::Path, sync::Arc, time::Duration};

use crate::{
    file_make::FileMake,
    gpg::{GpgKeyRef, KeyType},
    kernel_upgrade::{
        fm::Fm, get_hashes_and_patch::GetHashesAndPatch,
        get_tar_and_unpack::DownloadKind, kernel::Kernel,
        kernel_worker::KernelWorker, mode::Action,
    },
    scripting::linux::kernel_version::KernelVersion,
    util::cow::b,
};

// Also see `KERNEL_TAR_KEY_AND_MAX_AGE`
const KERNEL_INCR_KEY_AND_MAX_AGE: (GpgKeyRef, Option<Duration>) = (
    GpgKeyRef {
        key_type: KeyType::RSA,
        owner_name: b("automatic signing key"),
        // XX should not actually rely on that key, see
        // https://www.kernel.org/category/signatures.html
        key_fingerprint: b("B8868C80BA62A1FFFAF5FDA9632D3A06589DA6B1"),
    },
    Some(Duration::from_secs(30 * 60)),
);

#[derive(Debug)]
pub struct KernelPatch<'worker> {
    pub(crate) worker: &'worker KernelWorker,
    pub(crate) from_version: KernelVersion,
}

impl<'worker> KernelPatch<'worker> {
    /// The kernel that this patch is based on
    fn the_from_version_kernel(&self) -> Kernel<'_> {
        let Self {
            worker,
            from_version,
        } = self;
        Kernel {
            worker,
            version: from_version.clone(),
        }
    }
}

impl<'worker> Fm for KernelPatch<'worker> {
    fn fm(&self, for_action: Action) -> FileMake {
        self.worker().fm(for_action)
    }
}

impl<'worker> GetHashesAndPatch<'worker> for KernelPatch<'worker> {
    const SUMS_SIGNATURE_KEY_AND_MAX_AGE: (GpgKeyRef, Option<Duration>) =
        KERNEL_INCR_KEY_AND_MAX_AGE;

    fn worker(&self) -> &'worker KernelWorker {
        self.worker
    }

    fn sums_and_patches_base_url(&self) -> String {
        self.the_from_version_kernel().kernel_directory_url() + "incr/"
    }

    fn sum_files_tmp_dir(&self) -> &Arc<Path> {
        self.worker().incr_patches_dirs().sums_files_tmp()
    }

    fn hashes_dir(&self, kind: DownloadKind) -> &Arc<Path> {
        let dirs = self.worker().incr_patches_dirs();
        match kind {
            DownloadKind::Normal => dirs.hashes_first(),
            DownloadKind::Second => dirs.hashes_second(),
        }
    }

    fn patches_base_dir(&self) -> &Arc<Path> {
        self.worker().incr_patches_dirs().files()
    }

    fn stamps_base_dir(&self) -> &Arc<Path> {
        self.worker().incr_patches_dirs().applied_stamp()
    }

    fn from_version(&self) -> &KernelVersion {
        &self.from_version
    }

    fn to_version(&self) -> KernelVersion {
        self.from_version.sublevel_add(1)
    }
}
