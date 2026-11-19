//! Provide `add_extension` from the polyfill from the `cj-path-util`
//! crate *as a method*, finally.
//!
//! Also, return an error, Option is stupid in such a case, and report
//! the path in the error.
//!
//! Todo: move to cj-path-util

use std::{
    ffi::OsStr,
    path::{Path, PathBuf},
};

use cj_path_util::unix::polyfill::add_extension;

#[derive(Debug, thiserror::Error)]
#[error("can't add extension to path: {path_display:?}")]
pub struct AddExtError {
    pub path_display: Box<str>,
}

pub trait AddExt: AsRef<Path> {
    fn add_ext<S: AsRef<OsStr>>(&self, ext: S) -> Result<PathBuf, AddExtError>;
}

fn add_ext<P: AsRef<Path>, S: AsRef<OsStr>>(
    path: P,
    ext: S,
) -> Result<PathBuf, AddExtError> {
    let path: &Path = path.as_ref();
    add_extension(path, ext).ok_or_else(|| AddExtError {
        path_display: path.display().to_string().into(),
    })
}

impl AddExt for Path {
    fn add_ext<S: AsRef<OsStr>>(&self, ext: S) -> Result<PathBuf, AddExtError> {
        add_ext(self, ext)
    }
}

impl AddExt for OsStr {
    fn add_ext<S: AsRef<OsStr>>(&self, ext: S) -> Result<PathBuf, AddExtError> {
        add_ext(self, ext)
    }
}
