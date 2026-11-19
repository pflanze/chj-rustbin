//! A make system (file-based like `make`) for use within Rust programs

use std::{
    io::ErrorKind,
    path::Path,
    sync::{Arc, Mutex},
    time::{Duration, SystemTime},
};

use anyhow::{anyhow, Context};

#[derive(Debug, thiserror::Error)]
pub enum MakeError<DependencyError, BuildError>
where
    DependencyError: std::error::Error + Send + Sync + 'static,
    BuildError: std::error::Error + Send + Sync + 'static,
{
    #[error("preparing dependencies: {0:#}")]
    Dependency(#[from] DependencyError),
    #[error("running the build action: {0:#}")]
    BuildAction(BuildError),
    #[error("running the build action: {0:#}")]
    FileHandling(anyhow::Error),
    #[error("target {0:?} is missing and building is disabled")]
    Missing(Box<Path>),
}

// Conflicting implementation:
//
// impl<DependencyError1, BuildError1, DependencyError2, BuildError2>
//     From<MakeError<DependencyError1, BuildError1>>
//     for MakeError<DependencyError2, BuildError2>
// where
//     DependencyError2: From<DependencyError1>,
//     BuildError2: From<BuildError1>,
// ..
//
// Thus instead:

impl<DependencyError, BuildError> MakeError<DependencyError, BuildError>
where
    DependencyError: std::error::Error + Send + Sync + 'static,
    BuildError: std::error::Error + Send + Sync + 'static,
{
    pub fn into_make_error<DependencyError2, BuildError2>(
        self,
    ) -> MakeError<DependencyError2, BuildError2>
    where
        DependencyError2:
            From<DependencyError> + std::error::Error + Send + Sync + 'static,
        BuildError2:
            From<BuildError> + std::error::Error + Send + Sync + 'static,
    {
        match self {
            MakeError::Dependency(e) => {
                MakeError::Dependency(DependencyError2::from(e))
            }
            MakeError::BuildAction(e) => {
                MakeError::BuildAction(BuildError2::from(e))
            }
            MakeError::FileHandling(e) => MakeError::FileHandling(e),
            MakeError::Missing(path) => MakeError::Missing(path),
        }
    }
}

// XX there is also `trait IntoIteratorWithBottom` now, but it seems
// problematic enough that I won't change this code yet.
pub trait IntoPathIterator {
    fn into_path_iterator(&self) -> impl Iterator<Item = &Path>;
}

impl<P: AsRef<Path>> IntoPathIterator for &[P] {
    fn into_path_iterator(&self) -> impl Iterator<Item = &Path> {
        self.iter().map(|p| p.as_ref())
    }
}

impl<P: AsRef<Path>> IntoPathIterator for Vec<P> {
    fn into_path_iterator(&self) -> impl Iterator<Item = &Path> {
        self.iter().map(|p| p.as_ref())
    }
}

impl<const N: usize, P: AsRef<Path>> IntoPathIterator for [P; N] {
    fn into_path_iterator(&self) -> impl Iterator<Item = &Path> {
        self.iter().map(|p| p.as_ref())
    }
}

impl IntoPathIterator for () {
    fn into_path_iterator(&self) -> impl Iterator<Item = &Path> {
        let paths: &'static [&'static Path] = &[];
        paths.iter().copied()
    }
}

#[derive(Debug, Default, Clone, Copy, PartialEq, Eq)]
pub enum FileMakeMode {
    /// If a target is missing, build it using the given build action
    #[default]
    Build,
    /// If a target is missing, return a Missing error
    ReportMissing,
}

/// A file making rule
///
/// Run as `fm.run(Make { ... })` (where `fm` is a `FileMake`
/// instance).
///
/// The use of this struct is optional, you can instead call
/// `fm.make(target, dependencies, action)` which uses default values
/// for the other fields.
pub struct Make<TargetPath, Dependencies, BuildError, F>
where
    TargetPath: AsRef<Path>,
    Dependencies: IntoPathIterator,
    BuildError: std::error::Error + Send + Sync + 'static,
    F: Fn(&TargetPath, &Dependencies) -> Result<(), BuildError>,
{
    /// If true, then if there is an error from `action`, but `target`
    /// does already exist,
    pub use_existing_target_on_error: bool,
    /// If given, and `target` exists and newer than its dependencies,
    /// but is older than the given duration, `action` is run anyway.
    pub target_max_age: Option<Duration>,
    /// The path to create or update (could hold more data than just
    /// the path, as long as `AsRef<Path>` is implemented). Can be a
    /// directory, but symlinks are not accepted.
    pub target: TargetPath,
    /// The paths that are determining the contents of `target` and
    /// lead to a rebuild if they are not all the same age or older
    /// than `target`
    pub dependencies: Dependencies,
    /// The function to run to (re)generate the `target` if
    /// needed. Receives a reference to the `target` and ownership of
    /// `dependencies`.
    pub action: F,
}

/// General context for running make
#[derive(Debug, Clone, Default)]
pub struct FileMake {
    pub mode: FileMakeMode,
    /// Collected errors from when the `use_existing_target_on_error`
    /// field of `Make` is true and an action returned an error. If
    /// unset, `use_existing_target_on_error` is assumed to be false
    /// (the error is always reported immediately).
    pub ignored_errors: Option<Arc<Mutex<Vec<Box<dyn std::error::Error>>>>>,
}

impl FileMake {
    /// Run `build_action` if `target` does not exist or is older than any
    /// of the paths in `dependencies`.
    ///
    pub fn run<TargetPath, Dependencies, DependencyError, BuildError, F>(
        &self,
        make: Make<TargetPath, Dependencies, BuildError, F>,
    ) -> Result<TargetPath, MakeError<DependencyError, BuildError>>
    where
        TargetPath: AsRef<Path>,
        Dependencies: IntoPathIterator,
        DependencyError: std::error::Error + Send + Sync + 'static,
        BuildError: std::error::Error + Send + Sync + 'static,
        F: Fn(&TargetPath, &Dependencies) -> Result<(), BuildError>,
    {
        let Make {
            use_existing_target_on_error,
            target_max_age,
            target,
            dependencies,
            action,
        } = make;

        let now = SystemTime::now();

        let target_ref = target.as_ref();
        let build = |target_exists, reason| {
            match self.mode {
                FileMakeMode::Build => (),
                FileMakeMode::ReportMissing => {
                    return Err(MakeError::Missing(
                        target_ref.to_owned().into(),
                    ))
                }
            }

            eprintln!("making target {target_ref:?} ({reason})");
            match action(&target, &dependencies) {
                Ok(()) => Ok(()),
                Err(e) => {
                    if target_exists && use_existing_target_on_error {
                        if let Some(m) = self.ignored_errors.as_ref() {
                            let mut vec =
                                m.lock().expect("no panics during push");
                            vec.push(Box::new(e));
                            return Ok(());
                        }
                    }
                    Err(MakeError::BuildAction(e))
                }
            }
        };
        match target_ref.symlink_metadata() {
            Ok(target_metadata) => {
                if target_metadata.is_symlink() {
                    Err(MakeError::FileHandling(anyhow!(
                        "target path exists but is a symlink: {target_ref:?}"
                    )))?
                }

                let target_modified = target_metadata
                    .modified()
                    .with_context(|| {
                        anyhow!(
                            "getting modified time for target {target_ref:?}"
                        )
                    })
                    .map_err(MakeError::FileHandling)?;

                let mut needs_build = false;

                for dependency in dependencies.into_path_iterator() {
                    let dependency_metadata = dependency
                        .metadata()
                        .with_context(|| {
                            anyhow!(
                            "can't get metadata of dependency {dependency:?}"
                        )
                        })
                        .map_err(MakeError::FileHandling)?;
                    if dependency_metadata.is_symlink() {
                        Err(MakeError::FileHandling(anyhow!(
                        "dependency path exists but is a symlink: {dependency:?}"
                    )))?
                    }
                    let dependency_modified = dependency_metadata
                    .modified()
                    .with_context(|| {
                        anyhow!(
                            "getting modified time for dependency {dependency:?}"
                        )
                    })
                    .map_err(MakeError::FileHandling)?;
                    // Do not use `>=` as that fails when hard-linking (or
                    // cp -a) files, them having identical mtime. Be
                    // careful, though, overwrites to the dependency would
                    // also update the target!
                    if dependency_modified > target_modified {
                        needs_build = true;
                    }
                }

                let mut reason = "fresh dependencies";
                if !needs_build {
                    if let Some(target_max_age) = target_max_age {
                        let target_age = now.duration_since(target_modified)
                            .context("getting elapsed time for the modification time of the target file")
                            .map_err(MakeError::FileHandling)
                            ?;
                        if target_age > target_max_age {
                            needs_build = true;
                            reason = "aged out";
                        }
                    }
                }

                if needs_build {
                    build(true, reason)?;
                } else {
                    eprintln!("target {target_ref:?} is up to date");
                }
            }
            Err(e) => match e.kind() {
                ErrorKind::NotFound => build(false, "does not exist yet")?,
                _ => Err(e)
                    .with_context(|| {
                        anyhow!("getting metadata for {target_ref:?}")
                    })
                    .map_err(MakeError::FileHandling)?,
            },
        }
        Ok(target)
    }

    /// Run `build_action` if `target` does not exist or is older than
    /// any of the paths in `dependencies`.
    ///
    /// See documentation on `Make` for more details and further
    /// options (if you use the `run` method instead of `make`).
    pub fn make<TargetPath, Dependencies, DependencyError, BuildError, F>(
        &self,
        target: TargetPath,
        dependencies: Dependencies,
        action: F,
    ) -> Result<TargetPath, MakeError<DependencyError, BuildError>>
    where
        TargetPath: AsRef<Path>,
        Dependencies: IntoPathIterator,
        DependencyError: std::error::Error + Send + Sync + 'static,
        BuildError: std::error::Error + Send + Sync + 'static,
        F: Fn(&TargetPath, &Dependencies) -> Result<(), BuildError>,
    {
        self.run(Make {
            use_existing_target_on_error: Default::default(),
            target_max_age: Default::default(),
            target,
            dependencies,
            action,
        })
    }
}
