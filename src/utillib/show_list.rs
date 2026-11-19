//! Build human-readable strings from sequences of `Display`able items
//! without needing `itertools`' `join` and perhaps nicer.

use std::{
    ffi::{CStr, CString, OsStr, OsString},
    fmt::Display,
    path::{Path, PathBuf},
};

/// Make a string to show to humans to represent the item best in a
/// human-readable comma-separated list (i.e. things that can
/// represent arbitrary strings need quoting/escaping)
pub trait ShowListItem {
    type Showable: Display;

    fn show_list_item(&self) -> Self::Showable;
}

#[macro_export]
macro_rules! impl_show_list_item_via_debug {
    { $T:ty } => {
        impl $crate::utillib::show_list::ShowListItem for $T {
            type Showable = String;
            fn show_list_item(&self) -> String {
                format!("{:?}", self)
            }
        }
        impl $crate::utillib::show_list::ShowListItem for &$T {
            type Showable = String;
            fn show_list_item(&self) -> String {
                format!("{:?}", *self)
            }
        }
    }
}

impl_show_list_item_via_debug! {Path}
impl_show_list_item_via_debug! {PathBuf}
impl_show_list_item_via_debug! {str}
impl_show_list_item_via_debug! {String}
impl_show_list_item_via_debug! {OsStr}
impl_show_list_item_via_debug! {OsString}
impl_show_list_item_via_debug! {CStr}
impl_show_list_item_via_debug! {CString}

/// Represent a sequence as their items shown via `ShowListItem` and
/// joined with ", "; in `{:#}` mode, shows the items on separate
/// lines.
pub struct ShowList<A: IntoIterator<Item = I> + Clone, I: ShowListItem>(pub A);

impl<A: IntoIterator<Item = I> + Clone, I: ShowListItem> Display
    for ShowList<A, I>
{
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        if f.alternate() {
            let mut is_first = true;
            for item in self.0.clone() {
                if is_first {
                    is_first = false;
                } else {
                    f.write_str(",\n    ")?;
                }
                write!(f, "{}", item.show_list_item())?;
            }
        } else {
            let mut is_first = true;
            for item in self.0.clone() {
                if is_first {
                    is_first = false;
                } else {
                    f.write_str(", ")?;
                }
                write!(f, "{}", item.show_list_item())?;
            }
        }
        Ok(())
    }
}

/// Provided just so I can easily find this whole thing again! Could
/// just wrap directly instead!
pub trait CommaJoin<A: IntoIterator<Item = I> + Clone, I: ShowListItem> {
    fn comma_join(self) -> ShowList<A, I>;
}

impl<A: IntoIterator<Item = I> + Clone, I: ShowListItem> CommaJoin<A, I> for A {
    fn comma_join(self) -> ShowList<A, I> {
        ShowList(self)
    }
}
