//! Provide a handler type with methods for a fixed set of sub-directories

/// Define a struct that holds a `base_dir` path and has methods to get a
/// sub-path (assumed to be a directory) with the same file name as the method
/// name
///
/// Also generates a `create_dirs_if_not_exist` method to eagerly create a
/// directory at each sub-path that does not exist yet (`base_dir` must already
/// exist) and bail on errors.
///
/// Example: `def_subdirs! {Dirs => patches, linux, hashes}`
///
/// The name of the struct is `Dirs` here, and the name of the methods and
/// sub-dirs are the identifiers given after the arrow.
///
#[macro_export]
macro_rules! def_subdirs {
    // Initial call
    { $pub:vis $T:ident => $($subdir:ident $(,)?)* } =>  {
        def_subdirs!{
            { $pub };
            { $($subdir,)* };
            $T,
            0,
            this,
            {}
        }
    };
    // Iteration
    { { $pub:vis }; { $subdir:ident, $($rest:tt)* };
        $T:ident, $i:expr, $this:ident, { $($init:tt)* }
    } =>  {
        impl $T {
            $pub fn $subdir(&self) -> &std::sync::Arc<std::path::Path> {
                &self.subdirs[$i]
            }
        }
        def_subdirs!{
            { $pub };
            { $($rest)* };
            $T,
            $i + 1,
            $this,
            {
                $($init)*
                $this.subdirs.push((&$this.base_dir).append(stringify!($subdir)).into());
            }
        }
    };
    { { $pub:vis }; {};
        $T:ident, $i:expr, $this:ident, { $($init:tt)* }
    } => {

        #[derive(Debug)]
        $pub struct $T {
            base_dir: std::sync::Arc<std::path::Path>,
            subdirs: Vec<std::sync::Arc<std::path::Path>>,
        }

        impl $T {
            $pub fn new(base_dir: std::sync::Arc<std::path::Path>) -> Self {
                use cj_path_util::path_util::AppendToPath;

                let mut $this = Self {
                    base_dir,
                    subdirs: Vec::new()
                };
                $($init)*
                $this
            }

            $pub fn create_dirs_if_not_exist(&self) -> anyhow::Result<()> {
                use $crate::io_utils::dirs::create_dir_if_not_exists;
                use anyhow::Context;

                for path in &self.subdirs {
                    create_dir_if_not_exists(path)
                        .with_context(|| format!("creating dir {path:?}"))?;
                }
                Ok(())
            }

            $pub fn new_create(base_dir: std::sync::Arc<std::path::Path>) -> anyhow::Result<Self> {
                let this = Self::new(base_dir);
                this.create_dirs_if_not_exist()?;
                Ok(this)
            }
        }
    }
}
