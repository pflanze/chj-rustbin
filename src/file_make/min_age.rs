//! Tag dependency paths with a minimum age they need (for cooling
//! down)

use std::{
    path::{Path, PathBuf},
    sync::Arc,
    time::Duration,
};

pub trait MinAge {
    fn min_age(&self) -> Option<Duration>;
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct WithMinAge<P: AsRef<Path>> {
    pub min_age: Option<Duration>,
    pub dependency: P,
}

impl<P: AsRef<Path>> MinAge for WithMinAge<P> {
    fn min_age(&self) -> Option<Duration> {
        self.min_age.clone()
    }
}

impl<P: AsRef<Path>> AsRef<Path> for WithMinAge<P> {
    fn as_ref(&self) -> &Path {
        self.dependency.as_ref()
    }
}

#[macro_export]
macro_rules! impl_min_age_none {
    { { $($param:tt)* } $T:ty } => {
        impl<$($param)*> $crate::file_make::min_age::MinAge for $T {
            fn min_age(&self) -> Option<std::time::Duration> {
                None
            }
        }
        impl<$($param)*> $crate::file_make::min_age::MinAge for &$T {
            fn min_age(&self) -> Option<std::time::Duration> {
                None
            }
        }
    }
}

impl_min_age_none! {{} Path}
impl_min_age_none! {{} PathBuf}
impl_min_age_none! {{} Arc<Path>}
impl_min_age_none! {{} std::rc::Rc<Path>}
