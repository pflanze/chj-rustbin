use std::{ffi::OsStr, path::Path};

pub enum PathSplit<'p> {
    FileName(&'p OsStr),
    DirNameAndRest { dir_name: &'p OsStr, rest: &'p Path },
    Empty,
}

/// XX untested!
pub fn path_split(path: &Path) -> PathSplit<'_> {
    let mut it = path.iter();
    if let Some(first) = it.next() {
        if let Some(_second) = it.next() {
            let rest = path
                .strip_prefix(first)
                .expect("succeeds because we found _second");
            PathSplit::DirNameAndRest {
                dir_name: first,
                rest,
            }
        } else {
            PathSplit::FileName(first)
        }
    } else {
        PathSplit::Empty
    }
}
