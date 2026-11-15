use std::{
    fs::{hard_link, remove_file, rename},
    path::Path,
};

use anyhow::anyhow;
use cj_path_util::unix::polyfill::add_extension;
use getrandom::getrandom;

#[derive(Debug, thiserror::Error)]
pub enum LinkRenameError {
    #[error("{0:#}")]
    Other(#[from] anyhow::Error),
    #[error("getting random number: {0}")]
    Getrandom(#[from] getrandom::Error),
    #[error("creating a hard link: {0}")]
    Link(std::io::Error),
    #[error("renaming the new hard link to the target location: {0}")]
    Rename(std::io::Error),
}

/// Create a new hard link from `from` to `to`, even if `to` exists,
/// replacing `to` atomically
///
/// This is done by way of first making one to a temporary location
/// then renaming it.
pub fn link_rename(from: &Path, to: &Path) -> Result<(), LinkRenameError> {
    for _ in 0..30 {
        let mut rand = [0; 8];
        getrandom(&mut rand)?;
        let tmp =
            add_extension(from, format!(".tmp-{rand:?}")).ok_or_else(|| {
                anyhow!("could not add extension to path {from:?}")
            })?;
        match hard_link(from, &tmp) {
            Ok(()) => return rename(&tmp, to).map_err(LinkRenameError::Rename),
            Err(e) => match e.kind() {
                std::io::ErrorKind::AlreadyExists => (),
                _ => return Err(LinkRenameError::Link(e)),
            },
        }
    }
    Err(anyhow!(
        "ran out of attempts finding a non-conflicting temporary path"
    ))?
}

#[derive(Debug, thiserror::Error)]
pub enum LinkUnlinkError {
    #[error("hardlinking to the target location: {0:#}")]
    Linking(std::io::Error),
    #[error(
        "deleting the original after hardlinking to the target location: {0:#}"
    )]
    Unlinking(std::io::Error),
}

/// "Rename" a file `from` to `to`, but safely give an error if `to`
/// exists
///
/// This is done by way of first hard-linking it to `to` then
/// unlinking the original. This means that unlike when using `stat`
/// then `rename`, there is no race risking deletion of an existing
/// file at `to`.
pub fn link_unlink(from: &Path, to: &Path) -> Result<(), LinkUnlinkError> {
    hard_link(from, to).map_err(LinkUnlinkError::Linking)?;
    remove_file(from).map_err(LinkUnlinkError::Unlinking)
}
