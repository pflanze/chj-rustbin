use std::{cmp::Ordering, convert::Infallible};

use anyhow::{Context, Result, bail};
use cj_path_util::{
    path_util::AppendToPath, temp_file::unbuffered_temp_file_for,
};
use lazy_result::{TryForce, forceresult};

use crate::{
    file_make::{MakeError, MakeErrorInfo},
    kernel_upgrade::{
        file_kind::{FileKind, FilePath},
        get_hashes_and_patch::{FileKindPatchXzChecked, apply_patch_xz},
        get_tar_and_unpack::{
            FileKindTarSignature, GetPossiblyCooledSignatureError,
            GetTarAndUnpack,
        },
        kernel::Kernel,
        kernel_worker::FileKindChecked,
        mode::Action,
        update::UpdateReturn,
    },
    os,
    script_tools::{command0, command01},
    scripting::linux::kernel_version::KernelVersion,
    util::anyhow::OrAnyhowError,
};

/// Report cooling without any paths, since paths were reported via
/// mutation (ugly?).
///
/// Don't implement trait IsCooling, since it's OK for the single use
/// case to pattern match.
#[derive(Debug, thiserror::Error)]
#[error("is cooling")]
struct IsCooling;

pub(super) fn update<'w>(
    stable_kernel_version_on_track: &impl TryForce<
        Value = KernelVersion,
        Error = anyhow::Error,
    >,
    mut possibly_make_oldconfig: impl FnMut(&Kernel) -> Result<()>,
    ret: &mut UpdateReturn<'w>,
) -> Result<()> {
    possibly_make_oldconfig(&ret.current_kernel)?;

    let cur = ret.current_kernel.version().clone();

    forceresult!(stable_kernel_version_on_track);

    // Check that the new kernel is actually newer (necessary?,
    // incr_patch does that implicitly).
    match cur.cmp(stable_kernel_version_on_track) {
        Ordering::Less => (),
        Ordering::Equal => return Ok(()),
        Ordering::Greater => {
            bail!(
                "the kernel version in the linux build directory, {cur}, \
                 is *greater* than the stable version as per kernel.org, \
                 {stable_kernel_version_on_track}"
            );
        }
    }

    // Retrieve tar with cooldown, unpack to temporary directory,
    // create diff between them, apply the diff to the build
    // directory.

    let new = stable_kernel_version_on_track;

    let worker = ret.current_kernel.worker();

    let old_kernel = worker.kernel_with_version(cur.clone());
    let new_kernel = worker.kernel_with_version(new.clone());

    let patch_file_name = format!("our-patch-{cur}-{new}.xz");

    let patch_file_path =
        match worker.fm(Action::Retrieve).make::<_, _, Infallible, _, _>(
            FileKindPatchXzChecked::path(
                worker
                    .tars_dirs()
                    .generated_patches()
                    .append(patch_file_name),
            ),
            (),
            |target, ()| -> Result<(), OrAnyhowError<IsCooling>> {
                let tmpdir = tempfile::tempdir()
                    .context("creating temp dir")
                    .map_err(OrAnyhowError::Anyhow)?;

                // Need to freshly unpack the old kernel, too, since even
                // though it is the same as in the build dir, to make the
                // diff we need it to be clean (and don't want to `make
                // clean` the build dir, either, since having the old
                // object files will shorten the build time)

                // Get both signatures before trying to unpack them:
                // there's no point unpacking if either of them is
                // cooling. (Apply cooling to the old kernel, too, OK?
                // Usually it will already *be* cool given that it is the
                // version in the build dir, but the user might have
                // switched options inbetween or the files lost.)  Why
                // signatures? Because the tar.xz files can only be
                // checked unpacked, and we want to avoid the unpacking
                // when cooling is in effect. Once both signatures are
                // cool, no other cooling will happen. (XX of course this
                // breaks abstraction boundaries, how to do better?)
                let (old_res, new_res) = rayon::join(
                    || old_kernel.get_possibly_cooled_signature(),
                    || new_kernel.get_possibly_cooled_signature(),
                );
                // Record coolings but continue, but bubble up other
                // errors
                let check_cooling = |ret: &mut UpdateReturn<'w>,
                                     res: Result<
                    FilePath<FileKindTarSignature>,
                    GetPossiblyCooledSignatureError,
                >|
                 -> Result<
                    (),
                    OrAnyhowError<IsCooling>,
                > {
                    match res {
                        Ok(_) => {
                            // Count the cur kernel, too, since it can
                            // matter for the cooling and then the
                            // total needs to include it, too
                            ret.num_updates_fetched_or_checked += 1;
                            Ok(())
                        }
                        Err(e) => {
                            if let Some(paths) = e.maybe_not_old_enough() {
                                if let Some(cooling_paths) =
                                    ret.cooling_paths.as_mut()
                                {
                                    cooling_paths.extend_from_slice(paths);
                                } else {
                                    ret.cooling_paths = Some(paths.into());
                                }
                                ret.num_updates_cooling += 1;
                                Err(OrAnyhowError::Typed(IsCooling))
                            } else {
                                Err(OrAnyhowError::Anyhow(e.into()))
                            }
                        }
                    }
                };
                check_cooling(ret, old_res)?;
                check_cooling(ret, new_res)?;

                let old_dir_name = format!("linux-{cur}");
                let old_tmp_dir =
                    FileKindChecked::path(tmpdir.path().append(&old_dir_name));
                let new_dir_name = format!("linux-{new}");
                let new_tmp_dir =
                    FileKindChecked::path(tmpdir.path().append(&new_dir_name));
                let (old_res, new_res) = rayon::join(
                    || old_kernel.get_unpacked(old_tmp_dir),
                    || new_kernel.get_unpacked(new_tmp_dir),
                );
                let _old_tmp_dir =
                    old_res.context("unpacking the old kernel")?;
                ret.num_updates_applied += 1;
                let _new_tmp_dir =
                    new_res.context("unpacking the new kernel")?;
                ret.num_updates_applied += 1;

                let (patch_tmp_path, patch_tmp_file) =
                    unbuffered_temp_file_for(target.as_path(), None)
                        .context("creating temp file")
                        .map_err(OrAnyhowError::Anyhow)?
                        .into_constituents();

                worker
                    .script_context()
                    .pipeline(
                        None,
                        [
                            // Note: `diff -ruN --no-dereference`
                            // cannot represent symlink changes, thus
                            // use git diff without repositories
                            // instead
                            command01(
                                "git",
                                os![
                                    "diff",
                                    "--no-index",
                                    "--no-prefix",
                                    "--",
                                    old_dir_name,
                                    new_dir_name
                                ],
                            )
                            .with_current_dir(tmpdir.path()),
                            command0("xz", os![]),
                        ],
                        Some(patch_tmp_file),
                    )
                    .context("creating diff")
                    .map_err(OrAnyhowError::Anyhow)?;

                patch_tmp_path
                    .persist()
                    .context("persisting diff file")
                    .map_err(OrAnyhowError::Anyhow)?;

                Ok(())
            },
        ) {
            Ok(v) => v,
            Err(e) => match &e {
                MakeError::BuildAction(OrAnyhowError::Typed(IsCooling)) => {
                    return Ok(());
                }
                _ => Err(e)?,
            },
        };

    apply_patch_xz(worker, &cur, new, patch_file_path, "via-tar")?;

    ret.current_kernel = new_kernel;

    possibly_make_oldconfig(&ret.current_kernel)?;

    Ok(())
}
