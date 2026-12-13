use std::convert::Infallible;

use anyhow::{Context, Result};
use lazy_result::TryForce;

use crate::{
    easy_webget::GetToFileError,
    file_make::{CoolDownMessage, MakeError, MakeErrorInfo},
    kernel_upgrade::{
        get_hashes_and_patch::{GetAndApplyError, GetHashesAndPatch},
        mode::Mode,
        update::UpdateReturn,
    },
    util::anyhow::OrAnyhowError,
};
use external_webget::RequestError;

pub(super) fn update<'w>(
    mode: Mode,
    _stable_kernel_version_on_track: &impl TryForce,
    ret: &mut UpdateReturn<'w>,
) -> Result<()> {
    let Err(e) = (|| -> Result<Infallible, OrAnyhowError<GetAndApplyError>> {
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
                eprintln!("current kernel = {}", ret.current_kernel.version());

                if mode.do_make_oldconfig() {
                    // There are no cooling errors here as no
                    // changes are being applied.
                    ret.current_kernel
                        .make_oldconfig()
                        .context("running make oldconfig")?;
                } else {
                    eprintln!(
                        "skipping `make oldconfig` since running in {} mode",
                        mode
                    );
                }
            }

            let patch = ret
                .current_fetched_kernel
                .the_patch_to_the_next_point_version();
            if do_apply {
                match patch.get_and_apply() {
                    Ok(kernel) => {
                        ret.current_kernel = kernel;
                        ret.num_updates_applied += 1;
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
                            ret.cooling_paths = Some(paths.to_vec());
                            eprintln!("{}", CoolDownMessage(paths));
                            ret.num_updates_cooling += 1;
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
                            ret.num_updates_cooling += 1;
                        } else {
                            // Wrap the error to get to the
                            // same error type as above
                            // (ugh?):
                            //
                            // pub type GetAndApplyError =
                            //     MakeError<OrAnyhowError<GetCheckedError>, AnyhowError>;
                            Err(OrAnyhowError::Typed(MakeError::Dependency(
                                OrAnyhowError::Typed(e),
                            )))?
                        }
                    }
                }
            }

            // In all cases, move the fetch cursor forward
            ret.current_fetched_kernel = ret
                .current_fetched_kernel
                .worker()
                .kernel_with_version(patch.to_version());

            ret.num_updates_fetched_or_checked += 1;
        }
    })();

    // No need to check since that has been caught locally in the
    // loop already
    // if let Some(paths) = e.maybe_not_old_enough() {
    //     return with_cooling(paths, current_kernel);
    // }

    match &e {
        OrAnyhowError::Typed(MakeError::Dependency(OrAnyhowError::Typed(
            MakeError::Dependency(MakeError::BuildAction(
                GetToFileError::RequestError(RequestError::NotFound(url)),
            )),
        ))) => {
            eprintln!("upstream has no patch at {url:?}");
        }
        _ => Err(e).context("getting and applying kernel patch")?,
    }

    Ok(())
}
