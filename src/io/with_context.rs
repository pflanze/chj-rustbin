//! Wrappers for IO operations that take paths, that show the paths in the error messages.
//!
//! For now just uses anyhow.

// Even though I do see the point that Rust is apparently taking that
// the decision whether paths should be shown as context (and how)
// should be left to the caller: it is just too painful(tm).
//
// Todo: invent a protocol for showing or not showing paths, return
// the errors with the paths tucked away in a structured manner?

use std::{fs::rename, path::Path};

use anyhow::{anyhow, Context, Result};

pub fn rename_with_context(from: &Path, to: &Path) -> Result<()> {
    rename(from, to).with_context(|| anyhow!("renaming {from:?} to {to:?}"))
}
