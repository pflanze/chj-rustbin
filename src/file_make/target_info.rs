//! Tag target paths with a maximum age they are allowed to have
//! before they get rebuilt

// This is a copy-paste of `min_age.rs` with min replaced with max,
// `dependency` renamed to `target`, and an added `into_inner` method.

use std::{
    path::{Path, PathBuf},
    sync::Arc,
    time::Duration,
};

#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum Ageing {
    /// Normal mode: rebuild when the dependencies are newer
    #[default]
    None,
    /// Rebuild *also* when the target file gets older than the given
    /// duration
    MaxAge(Duration),
    /// Never rebuild the target, even when the dependencies got newer
    /// *or changed* (careful!)
    Persistent,
}

impl Ageing {
    // pub fn or(&self, alternative: Ageing) -> Ageing {
    //     match self {
    //         Ageing::None => alternative,
    //         _ => *self
    //     }
    // }

    // pub fn or_else<F: FnOnce() -> Ageing>(&self, alternative: F) -> Ageing {
    //     match self {
    //         Ageing::None => alternative(),
    //         _ => *self
    //     }
    // }
}

pub trait TargetInfo: Sized {
    type Inner;
    fn into_inner(self) -> Self::Inner;
    fn ageing(&self) -> Option<Ageing>;
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct WithAgeing<P: AsRef<Path>> {
    pub ageing: Option<Ageing>,
    pub target: P,
}

impl<P: AsRef<Path>> From<P> for WithAgeing<P> {
    fn from(target: P) -> Self {
        WithAgeing {
            ageing: None,
            target,
        }
    }
}

impl<P: AsRef<Path>> TargetInfo for WithAgeing<P> {
    type Inner = P;
    fn into_inner(self) -> Self::Inner {
        self.target
    }
    fn ageing(&self) -> Option<Ageing> {
        self.ageing.clone()
    }
}

impl<P: AsRef<Path>> AsRef<Path> for WithAgeing<P> {
    fn as_ref(&self) -> &Path {
        self.target.as_ref()
    }
}

#[macro_export]
macro_rules! impl_max_age_none {
    { { $($param:tt)* } $T:ty } => {
        impl< $($param)*> $crate::file_make::target_info::TargetInfo for $T {
            type Inner = $T;
            fn into_inner(self) -> Self::Inner {
                self
            }
            fn ageing(&self) -> Option<$crate::file_make::target_info::Ageing> {
                None
            }
        }
        impl<'impl_max_age_none_t, $($param)*> $crate::file_make::target_info::TargetInfo
            for &'impl_max_age_none_t $T
        {
            type Inner = &'impl_max_age_none_t $T;
            fn into_inner(self) -> Self::Inner {
                self
            }
            fn ageing(&self) -> Option<$crate::file_make::target_info::Ageing> {
                None
            }
        }
    }
}

impl_max_age_none! {{'t} &'t Path}
impl_max_age_none! {{} PathBuf}
impl_max_age_none! {{} Arc<Path>}
impl_max_age_none! {{} std::rc::Rc<Path>}
