//! Yet another file path and string type tagger
//!
//! This one knows about suffixes, though (specific for kernel.org
//! website).

use std::{
    fmt::Debug,
    marker::PhantomData,
    path::{Path, PathBuf},
};

use derive_more::Deref;

use crate::{
    impl_max_age_none, impl_min_age_none,
    mystring::MyString24,
    scripting::file_name_string::{
        check_file_name_string, FileNameStringError,
    },
};

type Str = MyString24;

// -----------------------------------------------------------------------------
// File kinds

pub trait FileKind: Sized {
    /// String fitting to say "a {Kind::SHORT_DESC} file"
    const SHORT_DESC: &str;

    fn name(name: String) -> Result<FileName<Self>, FileNameStringError> {
        FileName::new(name)
    }
    fn path(path: PathBuf) -> FilePath<Self> {
        FilePath::new(path)
    }
}

#[macro_export]
macro_rules! def_file_kind {
    { { $(#[doc = $doc:literal])* } $name:ident, $short_desc:expr} => {
        $(#[doc = $doc])*
            #[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
        pub struct $name;
        impl $crate::kernel_upgrade::file_kind::FileKind for $name {
            const SHORT_DESC: &str = $short_desc;
        }
    }
}

pub trait FileKindWithSuffix: FileKind {
    /// The suffix is used to *generate* file names or paths from a
    /// base name or base path. There is no requirement that instances
    /// actually use that suffix (as long as the type does reflect the
    /// meaning/safety)!
    const SUFFIX: &str;
}

#[macro_export]
macro_rules! def_file_kind_with_suffix {
    { { $(#[doc = $doc:literal])* } $name:ident, $suffix:expr, $short_desc:expr } => {
        $(#[doc = $doc])*
            #[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
        pub struct $name;
        impl $crate::kernel_upgrade::file_kind::FileKind for $name {
            const SHORT_DESC: &str = $short_desc;
        }
        impl $crate::kernel_upgrade::file_kind::FileKindWithSuffix for $name {
            const SUFFIX: &str = $suffix;
        }
    }
}

// -----------------------------------------------------------------------------
// File names

#[derive(Clone, Deref, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct FileName<T: FileKind>(PhantomData<T>, #[deref] Str);

impl<T: FileKind> FileName<T> {
    /// Give a file name the specified file kind. Careful, this is a
    /// security sensitive operation.
    ///
    /// This function is not put into the `From` trait to avoid
    /// accidental conversions (esp. `into()`).
    ///
    /// For an alternative, also see `T::name` from the `FileKind`
    /// trait.
    pub fn new<S: Into<Str>>(value: S) -> Result<Self, FileNameStringError> {
        let s = value.into();
        check_file_name_string(&s)?;
        Ok(Self(PhantomData, s))
    }

    /// Same as `new` but does not check that `value` conforms to file
    /// name restrictions. Careful: only use if the value has been
    /// checked before, or path safety restrictions will not be
    /// upheld!
    pub fn unchecked_new<S: Into<Str>>(value: S) -> Self {
        Self(PhantomData, value.into())
    }

    pub fn as_str(&self) -> &str {
        &self.1
    }

    pub fn as_path(&self) -> &Path {
        self.1.as_ref()
    }

    pub fn into_inner(self) -> Str {
        self.1
    }
}

impl<T: FileKind> Debug for FileName<T> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{} file name {:?}", T::SHORT_DESC, self.1)
    }
}

impl<T: FileKind> AsRef<str> for FileName<T> {
    fn as_ref(&self) -> &str {
        &self.1
    }
}

// -----------------------------------------------------------------------------
// File paths

#[derive(Clone, Deref, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct FilePath<T: FileKind>(PhantomData<T>, #[deref] PathBuf);

impl_min_age_none! {{T: FileKind} FilePath<T>}
impl_max_age_none! {{T: FileKind} FilePath<T>}

#[derive(Debug, thiserror::Error)]
pub enum FileNameError {
    #[error("path has no file name")]
    NoFileName,
    #[error("file name is not unicode")]
    NotUnicode,
    #[error("file name restriction error: {0}")]
    FileNameStringError(#[from] FileNameStringError),
}

impl<T: FileKind> FilePath<T> {
    /// Give a path the specified file kind. Careful, this is a
    /// security sensitive operation.
    ///
    /// This function is not put into the `From` trait to avoid
    /// accidental conversions (esp. `into()`).
    ///
    /// For an alternative, also see `T::path` from the `FileKind` trait.
    pub fn new(value: PathBuf) -> Self {
        Self(PhantomData, value)
    }

    pub fn into_inner(self) -> PathBuf {
        self.1
    }

    pub fn file_name(&self) -> Result<FileName<T>, FileNameError> {
        let Some(os) = self.1.file_name() else {
            Err(FileNameError::NoFileName)?
        };
        let Some(s) = os.to_str() else {
            Err(FileNameError::NotUnicode)?
        };
        Ok(FileName::new(s.to_owned())?)
    }
}

impl<T: FileKind> Debug for FilePath<T> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{} file {:?}", T::SHORT_DESC, self.1)
    }
}

impl<T: FileKind> AsRef<Path> for FilePath<T> {
    fn as_ref(&self) -> &Path {
        &self.1
    }
}

// -----------------------------------------------------------------------------
// Conversions from one file kind to another

// conflicting implementation in crate `core`:
//
// impl<A: FileKind + Into<B>, B: FileKind> From<FilePath<A>> for FilePath<B>
// {
//     fn from(value: FilePath<A>) -> Self {
//         value.into_inner().into()
//     }
// }
//
// Thus use a plain old macro, bummer:

/// Declare a conversion of `FileName`s and `FilePath`s for the given
/// kinds
#[macro_export]
macro_rules! def_from_file_kind_to_file_kind {
    { $K0:ty => $K1:ty } => {
        impl From<FileName<$K0>> for FileName<$K1>
        {
            fn from(value: FileName<$K0>) -> Self {
                Self::unchecked_new(value.into_inner())
            }
        }

        impl From<FilePath<$K0>> for FilePath<$K1>
        {
            fn from(value: FilePath<$K0>) -> Self {
                Self::new(value.into_inner())
            }
        }
    }
}
