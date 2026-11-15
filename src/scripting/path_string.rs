use std::{
    ffi::OsStr,
    path::{Path, PathBuf},
    str::FromStr,
    sync::Arc,
};

use anyhow::bail;
use derive_more::{Deref, From};

use crate::{
    mystring::MyString24, scripting::file_name_string::FileNameString,
    utillib::into_arc_path::IntoArcPath,
};

type Str = MyString24;

/// Like `PathBuf` but can only represent paths that are proper
/// Unicode strings.
#[derive(Debug, Clone, From, Deref, PartialEq, Eq, PartialOrd, Ord)]
pub struct PathString(Str);

impl FromStr for PathString {
    type Err = anyhow::Error;

    /// Does not accept empty strings.
    fn from_str(s: &str) -> Result<Self, Self::Err> {
        if s.is_empty() {
            bail!("path strings must not be empty")
        }
        Ok(Self(Str::from(s)))
    }
}

impl<T: Into<Arc<str>> + AsRef<str>> From<T> for PathString {
    fn from(value: T) -> Self {
        Self(Str::from(value))
    }
}

impl From<PathString> for PathBuf {
    fn from(value: PathString) -> Self {
        // XX is there a more optimized way?
        value.0.as_ref().into()
    }
}

impl From<PathString> for String {
    fn from(value: PathString) -> Self {
        // XX is there a more optimized way?
        value.0.as_ref().into()
    }
}

impl AsRef<Path> for PathString {
    fn as_ref(&self) -> &Path {
        self.0.as_ref().as_ref()
    }
}

impl AsRef<str> for PathString {
    fn as_ref(&self) -> &str {
        self.0.as_ref()
    }
}

impl AsRef<OsStr> for PathString {
    fn as_ref(&self) -> &OsStr {
        self.0.as_ref().as_ref()
    }
}

impl IntoArcPath for PathString {
    fn into_arc_path(self) -> Arc<Path> {
        PathBuf::from(self).into()
    }
}

impl IntoArcPath for &PathString {
    fn into_arc_path(self) -> Arc<Path> {
        PathBuf::from(self).into()
    }
}

impl From<PathString> for Arc<Path> {
    fn from(value: PathString) -> Arc<Path> {
        PathBuf::from(value).into()
    }
}

// conflicts with src/utillib/into_arc_path.rs:49:9
// impl From<&PathString> for Arc<Path> {
//     fn from(value: &PathString) -> Arc<Path> {
//         PathBuf::from(value).into()
//     }
// }

impl PathString {
    // XX TODO: verify correctness
    pub fn append(&self, file_name: &FileNameString) -> Self {
        match self.0.as_ref() {
            "" => Self(file_name.0.clone()),
            s if s.ends_with('/') => (String::from(s) + file_name).into(),
            s => (String::from(s) + "/" + file_name).into(),
        }
    }

    pub fn to_path(&self) -> &Path {
        self.as_ref()
    }
}
