//! Tag target paths with a maximum age they are allowed to have
//! before they get rebuilt

// This is a copy-paste of `min_age.rs` with min replaced with max,
// `dependency` renamed to `target`, and an added `into_inner` method.

use std::{
    path::{Path, PathBuf},
    sync::Arc,
    time::Duration,
};

pub trait MaxAge: Sized {
    type Inner;
    fn into_inner(self) -> Self::Inner;
    fn max_age(&self) -> Option<Duration>;
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct WithMaxAge<P: AsRef<Path>> {
    pub max_age: Option<Duration>,
    pub target: P,
}

impl<P: AsRef<Path>> From<P> for WithMaxAge<P> {
    fn from(target: P) -> Self {
        WithMaxAge {
            max_age: None,
            target,
        }
    }
}

impl<P: AsRef<Path>> MaxAge for WithMaxAge<P> {
    type Inner = P;
    fn into_inner(self) -> Self::Inner {
        self.target
    }
    fn max_age(&self) -> Option<Duration> {
        self.max_age.clone()
    }
}

impl<P: AsRef<Path>> AsRef<Path> for WithMaxAge<P> {
    fn as_ref(&self) -> &Path {
        self.target.as_ref()
    }
}

#[macro_export]
macro_rules! impl_max_age_none {
    { { $($param:tt)* } $T:ty } => {
        impl< $($param)*> $crate::file_make::max_age::MaxAge for $T {
            type Inner = $T;
            fn into_inner(self) -> Self::Inner {
                self
            }
            fn max_age(&self) -> Option<std::time::Duration> {
                None
            }
        }
        impl<'impl_max_age_none_t, $($param)*> $crate::file_make::max_age::MaxAge
            for &'impl_max_age_none_t $T
        {
            type Inner = &'impl_max_age_none_t $T;
            fn into_inner(self) -> Self::Inner {
                self
            }
            fn max_age(&self) -> Option<std::time::Duration> {
                None
            }
        }
    }
}

impl_max_age_none! {{'t} &'t Path}
impl_max_age_none! {{} PathBuf}
impl_max_age_none! {{} Arc<Path>}
impl_max_age_none! {{} std::rc::Rc<Path>}
