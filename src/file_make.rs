//! A make system (file-based like `make`) for use within Rust programs

pub mod min_age;
pub mod target_info;

use std::{
    collections::HashMap,
    convert::Infallible,
    fmt::Display,
    io::ErrorKind,
    path::{Path, PathBuf},
    sync::{Arc, Mutex},
    time::{Duration, SystemTime},
};

use anyhow::{anyhow, Context, Result};

use crate::{
    file_make::{
        min_age::{MinAge, WithMinAge},
        target_info::{Ageing, TargetInfo},
    },
    sync::lock_anyway::LockAnyway,
    util::display_vec::DebugItems,
    utillib::show_list::ShowList,
};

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
    #[error("cooldown: dependencies are not old enough:\n    {:#}", ShowList(.0))]
    NotOldEnough(Vec<PathBuf>),
}

pub struct CoolDownMessage<'t>(pub &'t [PathBuf]);

impl<'t> Display for CoolDownMessage<'t> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "waiting for {} to cool down", DebugItems(self.0))
    }
}

pub trait MakeErrorInfo {
    /// Returns the paths that were not old enough, if the error
    /// (directly or via its nested types) actually represents a
    /// `MakeError::NotOldEnough` error
    fn maybe_not_old_enough(&self) -> Option<&[PathBuf]>;

    fn maybe_cool_down_message(&self) -> Option<CoolDownMessage<'_>> {
        self.maybe_not_old_enough().map(CoolDownMessage)
    }
}

impl<DependencyError, BuildError> MakeErrorInfo
    for MakeError<DependencyError, BuildError>
where
    DependencyError: MakeErrorInfo + std::error::Error + Send + Sync + 'static,
    BuildError: MakeErrorInfo + std::error::Error + Send + Sync + 'static,
{
    fn maybe_not_old_enough(&self) -> Option<&[PathBuf]> {
        match self {
            MakeError::Dependency(de) => de.maybe_not_old_enough(),
            MakeError::BuildAction(be) => be.maybe_not_old_enough(),
            MakeError::FileHandling(_) => None,
            MakeError::Missing(_) => None,
            MakeError::NotOldEnough(path_bufs) => Some(path_bufs),
        }
    }
}

#[macro_export]
macro_rules! impl_make_error_info_none {
    { { $($param:tt)* } $T:ty } => {
        impl $($param)* $crate::file_make::MakeErrorInfo for $T {
            fn maybe_not_old_enough(&self) -> Option<&[std::path::PathBuf]> {
                None
            }
        }
    }
}

impl_make_error_info_none! {{} Infallible}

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
            MakeError::NotOldEnough(paths) => MakeError::NotOldEnough(paths),
        }
    }
}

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
    TargetPath: AsRef<Path> + TargetInfo,
    Dependencies: IntoPathIterator,
    BuildError: std::error::Error + Send + Sync + 'static,
    F: Fn(&TargetPath, &Dependencies) -> Result<(), BuildError>,
{
    /// If true, then if there is an error from `action`, but `target`
    /// does already exist,
    pub use_existing_target_on_error: bool,
    /// If given, and `target` exists and newer than its dependencies,
    /// but is older than the given duration, `action` is run anyway.
    /// Note: `target` itself can also hold a `max_age` value, which
    /// takes precedence over this.
    pub target_ageing: Option<Ageing>,
    /// If given and a build would be needed, instead return
    /// `Err(MakeError::NotOldEnough)` if any of the dependencies does
    /// not reach at least the specified age (cool down period). Note
    /// that a duration value of 0 is not the same as `None`: given
    /// duration 0, files with modification time in the future are not
    /// accepted.
    pub dependency_min_age: Option<Duration>,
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

pub type ShownTargets = Arc<Mutex<HashMap<PathBuf, Option<&'static str>>>>;

/// General context for running make
#[derive(Debug, Clone, Default)]
pub struct FileMake {
    pub mode: FileMakeMode,
    /// The last-shown message for each target, to avoid printing
    /// duplicates when the same target is needed again from multiple
    /// places.
    pub shown_targets: ShownTargets,
    /// Collected errors from when the `use_existing_target_on_error`
    /// field of `Make` is true and an action returned an error. If
    /// unset, `use_existing_target_on_error` is assumed to be false
    /// (the error is always reported immediately).
    pub ignored_errors: Option<Arc<Mutex<Vec<Box<dyn std::error::Error>>>>>,
}

impl FileMake {
    fn possibly_show_make_message(
        &self,
        target_ref: &Path,
        building_with_reason: Option<&'static str>,
    ) {
        let do_show;
        {
            let mut shown_targets = self.shown_targets.lock_anyway();
            if let Some(m) = shown_targets.get_mut(target_ref) {
                do_show = *m != building_with_reason;
                *m = building_with_reason;
            } else {
                shown_targets
                    .insert(target_ref.to_owned(), building_with_reason);
                do_show = true;
            };
        }
        if do_show {
            if let Some(reason) = building_with_reason {
                eprintln!("making target {target_ref:?} ({reason})");
            } else {
                eprintln!("target {target_ref:?} is up to date");
            }
        }
    }

    /// Run `build_action` if `target` does not exist or is older than any
    /// of the paths in `dependencies`.
    ///
    pub fn run<TargetPath, Dependencies, DependencyError, BuildError, F>(
        &self,
        make: Make<TargetPath, Dependencies, BuildError, F>,
    ) -> Result<TargetPath::Inner, MakeError<DependencyError, BuildError>>
    where
        TargetPath: AsRef<Path> + TargetInfo,
        Dependencies: IntoPathIterator,
        DependencyError: std::error::Error + Send + Sync + 'static,
        BuildError: std::error::Error + Send + Sync + 'static,
        F: Fn(&TargetPath, &Dependencies) -> Result<(), BuildError>,
    {
        let Make {
            use_existing_target_on_error,
            target_ageing,
            dependency_min_age,
            target,
            dependencies,
            action,
        } = make;

        let now = SystemTime::now();

        let target_ref = target.as_ref();
        let build = |target_exists: bool, reason: &'static str| {
            match self.mode {
                FileMakeMode::Build => (),
                FileMakeMode::ReportMissing => {
                    return Err(MakeError::Missing(
                        target_ref.to_owned().into(),
                    ))
                }
            }

            self.possibly_show_make_message(target_ref, Some(reason));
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

                let maybe_reason = {
                    let needs_build = check_dependencies(
                        &dependencies,
                        dependency_min_age,
                        now,
                        Some(target_modified),
                    )
                    .map_err(MakeError::FileHandling)?
                    .into_needs_build()?;

                    match target.ageing().or(target_ageing).unwrap_or_default()
                    {
                        Ageing::None => {
                            needs_build.then_some("fresh dependencies")
                        }
                        Ageing::MaxAge(max_age) => {
                            if needs_build {
                                Some("fresh dependencies")
                            } else {
                                let target_age = now
                                    .duration_since(target_modified)
                                    .unwrap_or(Duration::from_secs(0));
                                if target_age > max_age {
                                    Some("aged out")
                                } else {
                                    None
                                }
                            }
                        }
                        Ageing::Persistent => None,
                    }
                };

                if let Some(reason) = maybe_reason {
                    build(true, reason)?;
                } else {
                    self.possibly_show_make_message(target_ref, None);
                }
            }
            Err(e) => match e.kind() {
                ErrorKind::NotFound => {
                    let _needs_build = check_dependencies(
                        &dependencies,
                        dependency_min_age,
                        now,
                        None,
                    )
                    .map_err(MakeError::FileHandling)?
                    .into_needs_build()?;
                    build(false, "does not exist yet")?;
                }
                _ => Err(e)
                    .with_context(|| {
                        anyhow!("getting metadata for {target_ref:?}")
                    })
                    .map_err(MakeError::FileHandling)?,
            },
        }
        Ok(target.into_inner())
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
    ) -> Result<TargetPath::Inner, MakeError<DependencyError, BuildError>>
    where
        TargetPath: AsRef<Path> + TargetInfo,
        Dependencies: IntoPathIterator,
        DependencyError: std::error::Error + Send + Sync + 'static,
        BuildError: std::error::Error + Send + Sync + 'static,
        F: Fn(&TargetPath, &Dependencies) -> Result<(), BuildError>,
    {
        self.run(Make {
            use_existing_target_on_error: Default::default(),
            target_ageing: Default::default(),
            dependency_min_age: Default::default(),
            target,
            dependencies,
            action,
        })
    }
}

struct DependenciesResult {
    needs_build: bool,
    need_cooling_down: Vec<PathBuf>,
}

impl DependenciesResult {
    /// Report cooling down error, tell the need for build in return.
    // Report cooling down over missing, OK? (Since this will be
    // called before going into the build.)
    fn into_needs_build<DependencyError, BuildError>(
        self,
    ) -> Result<bool, MakeError<DependencyError, BuildError>>
    where
        DependencyError: std::error::Error + Send + Sync + 'static,
        BuildError: std::error::Error + Send + Sync + 'static,
    {
        let DependenciesResult {
            needs_build,
            need_cooling_down,
        } = self;
        if !need_cooling_down.is_empty() {
            Err(MakeError::NotOldEnough(need_cooling_down))
        } else {
            Ok(needs_build)
        }
    }
}

fn check_dependencies<Dependencies>(
    dependencies: &Dependencies,
    dependency_min_age: Option<Duration>,
    now: SystemTime,
    target_modified: Option<SystemTime>,
) -> Result<DependenciesResult>
where
    Dependencies: IntoPathIterator,
{
    let mut needs_build = false;
    let mut need_cooling_down = Vec::new();

    for WithMinAge {
        min_age,
        dependency,
    } in dependencies.into_path_iterator()
    {
        let dependency_metadata = dependency.metadata().with_context(|| {
            anyhow!("can't get metadata of dependency {dependency:?}")
        })?;
        if dependency_metadata.is_symlink() {
            Err(anyhow!(
                "dependency path exists but is a symlink: {dependency:?}"
            ))?
        }
        let dependency_modified =
            dependency_metadata.modified().with_context(|| {
                anyhow!("getting modified time for dependency {dependency:?}")
            })?;
        if let Some(target_modified) = target_modified {
            // Do not use `>=` as that fails when hard-linking (or
            // cp -a) files, them having identical mtime. Be
            // careful, though, overwrites to the dependency would
            // also update the target!
            if dependency_modified > target_modified {
                needs_build = true;
            }
        }

        // The min age for just this dependency has precedence over
        // the general `dependency_min_age`
        if let Some(min_age) = min_age.or(dependency_min_age) {
            match now.duration_since(dependency_modified) {
                Ok(dependency_age) => {
                    if dependency_age < min_age {
                        need_cooling_down.push(dependency.to_owned());
                    }
                }
                Err(_) => {
                    // Dependency was modified in the future,
                    // definitely needs cool down :)
                    need_cooling_down.push(dependency.to_owned());
                }
            }
        }
    }
    Ok(DependenciesResult {
        needs_build,
        need_cooling_down,
    })
}
