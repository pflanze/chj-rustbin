//! An explicit `AsRef<OsStr>`
//!
//! This is useful when the context is type-generic, to avoid having
//! to specify OsStr manually.

use std::ffi::OsStr;
pub trait AsOsStr {
    fn as_os_str(&self) -> &OsStr;
}

impl<T: ?Sized + AsRef<OsStr>> AsOsStr for T {
    fn as_os_str(&self) -> &OsStr {
        self.as_ref()
    }
}

/// Create an array with `&OsStr` values
#[macro_export]
macro_rules! os {
    [ $($arg:expr),* $(,)? ] => { {
        #[allow(unused)]
        use $crate::util::as_os_str::AsOsStr;
        let a: [&std::ffi::OsStr; _] = [
            $(($arg).as_os_str()),*
        ];
        a
    } }
}
