use std::{ffi::OsStr, str::FromStr, sync::Arc};

use derive_more::{Deref, From};

use crate::mystring::MyString24;

type Str = MyString24;

/// Like `OsString` but can only represent file names that are proper
/// Unicode strings.
#[derive(Debug, Clone, From, Deref, PartialEq, Eq, PartialOrd, Ord)]
pub struct FileNameString(pub(crate) Str);

#[derive(Debug, thiserror::Error)]
pub enum FileNameStringError {
    #[error("file names must not be empty")]
    EmptyFileName,
    #[error("file names must not contain the character {0:?}")]
    ContainsPathSeparator(char),
}

pub fn check_file_name_string(s: &str) -> Result<(), FileNameStringError> {
    if s.is_empty() {
        Err(FileNameStringError::EmptyFileName)?
    }
    if s.contains('/') {
        Err(FileNameStringError::ContainsPathSeparator('/'))?
    }
    if s.contains('\\') {
        Err(FileNameStringError::ContainsPathSeparator('\\'))?
    }
    Ok(())
}

impl FromStr for FileNameString {
    type Err = FileNameStringError;

    /// Does not accept empty strings, slashes or backslashes
    fn from_str(s: &str) -> Result<Self, Self::Err> {
        check_file_name_string(s)?;
        Ok(Self(Str::from(s)))
    }
}

impl<T: Into<Arc<str>> + AsRef<str>> From<T> for FileNameString {
    fn from(value: T) -> Self {
        Self(Str::from(value))
    }
}

impl From<FileNameString> for String {
    fn from(value: FileNameString) -> Self {
        // XX is there a more optimized way?
        value.0.as_ref().into()
    }
}

impl AsRef<str> for FileNameString {
    fn as_ref(&self) -> &str {
        self.0.as_ref()
    }
}

impl AsRef<OsStr> for FileNameString {
    fn as_ref(&self) -> &OsStr {
        self.0.as_ref().as_ref()
    }
}

impl FileNameString {
    pub fn as_os_str(&self) -> &OsStr {
        self.as_ref()
    }

    pub fn as_str(&self) -> &str {
        self.as_ref()
    }
}
