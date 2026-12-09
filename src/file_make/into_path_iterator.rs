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

impl<P0> IntoPathIterator for (P0,)
where
    P0: AsRef<Path> + MinAge,
{
    fn into_path_iterator(&self) -> impl Iterator<Item = WithMinAge<&Path>> {
        let paths = [WithMinAge {
            min_age: self.0.min_age(),
            dependency: self.0.as_ref(),
        }];
        paths.into_iter()
    }
}

impl<P0, P1> IntoPathIterator for (P0, P1)
where
    P0: AsRef<Path> + MinAge,
    P1: AsRef<Path> + MinAge,
{
    fn into_path_iterator(&self) -> impl Iterator<Item = WithMinAge<&Path>> {
        let paths = [
            WithMinAge {
                min_age: self.0.min_age(),
                dependency: self.0.as_ref(),
            },
            WithMinAge {
                min_age: self.1.min_age(),
                dependency: self.1.as_ref(),
            },
        ];
        paths.into_iter()
    }
}

impl<P0, P1, P2> IntoPathIterator for (P0, P1, P2)
where
    P0: AsRef<Path> + MinAge,
    P1: AsRef<Path> + MinAge,
    P2: AsRef<Path> + MinAge,
{
    fn into_path_iterator(&self) -> impl Iterator<Item = WithMinAge<&Path>> {
        let paths = [
            WithMinAge {
                min_age: self.0.min_age(),
                dependency: self.0.as_ref(),
            },
            WithMinAge {
                min_age: self.1.min_age(),
                dependency: self.1.as_ref(),
            },
            WithMinAge {
                min_age: self.2.min_age(),
                dependency: self.2.as_ref(),
            },
        ];
        paths.into_iter()
    }
}

impl<P0, P1, P2, P3> IntoPathIterator for (P0, P1, P2, P3)
where
    P0: AsRef<Path> + MinAge,
    P1: AsRef<Path> + MinAge,
    P2: AsRef<Path> + MinAge,
    P3: AsRef<Path> + MinAge,
{
    fn into_path_iterator(&self) -> impl Iterator<Item = WithMinAge<&Path>> {
        let paths = [
            WithMinAge {
                min_age: self.0.min_age(),
                dependency: self.0.as_ref(),
            },
            WithMinAge {
                min_age: self.1.min_age(),
                dependency: self.1.as_ref(),
            },
            WithMinAge {
                min_age: self.2.min_age(),
                dependency: self.2.as_ref(),
            },
            WithMinAge {
                min_age: self.3.min_age(),
                dependency: self.3.as_ref(),
            },
        ];
        paths.into_iter()
    }
}

impl<P0, P1, P2, P3, P4> IntoPathIterator for (P0, P1, P2, P3, P4)
where
    P0: AsRef<Path> + MinAge,
    P1: AsRef<Path> + MinAge,
    P2: AsRef<Path> + MinAge,
    P3: AsRef<Path> + MinAge,
    P4: AsRef<Path> + MinAge,
{
    fn into_path_iterator(&self) -> impl Iterator<Item = WithMinAge<&Path>> {
        let paths = [
            WithMinAge {
                min_age: self.0.min_age(),
                dependency: self.0.as_ref(),
            },
            WithMinAge {
                min_age: self.1.min_age(),
                dependency: self.1.as_ref(),
            },
            WithMinAge {
                min_age: self.2.min_age(),
                dependency: self.2.as_ref(),
            },
            WithMinAge {
                min_age: self.3.min_age(),
                dependency: self.3.as_ref(),
            },
            WithMinAge {
                min_age: self.4.min_age(),
                dependency: self.4.as_ref(),
            },
        ];
        paths.into_iter()
    }
}
