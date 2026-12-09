use std::path::Path;

use crate::file_make::min_age::{MinAge, WithMinAge};

// XX there is also `trait IntoIteratorWithBottom` now, but it seems
// problematic enough that I won't change this code yet.
pub trait IntoPathIterator {
    fn into_path_iterator(&self) -> impl Iterator<Item = WithMinAge<&Path>>;
}

impl<P: AsRef<Path> + MinAge> IntoPathIterator for &[P] {
    fn into_path_iterator(&self) -> impl Iterator<Item = WithMinAge<&Path>> {
        self.iter().map(|p| WithMinAge {
            min_age: p.min_age(),
            dependency: p.as_ref(),
        })
    }
}

impl<P: AsRef<Path> + MinAge> IntoPathIterator for Vec<P> {
    fn into_path_iterator(&self) -> impl Iterator<Item = WithMinAge<&Path>> {
        self.iter().map(|p| WithMinAge {
            min_age: p.min_age(),
            dependency: p.as_ref(),
        })
    }
}

impl<const N: usize, P: AsRef<Path> + MinAge> IntoPathIterator for [P; N] {
    fn into_path_iterator(&self) -> impl Iterator<Item = WithMinAge<&Path>> {
        self.iter().map(|p| WithMinAge {
            min_age: p.min_age(),
            dependency: p.as_ref(),
        })
    }
}

impl IntoPathIterator for () {
    fn into_path_iterator(&self) -> impl Iterator<Item = WithMinAge<&Path>> {
        let paths: &'static [&'static Path] = &[];
        paths.iter().map(|p| WithMinAge {
            min_age: p.min_age(),
            dependency: p.as_ref(),
        })
    }
}
