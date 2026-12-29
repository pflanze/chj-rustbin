use anyhow::{Context, Result, anyhow};
use bstr::ByteSlice;

use crate::{
    kernel_upgrade::file_kind::{FileKind, FilePath},
    util::anyhow::AnyhowError,
};

pub trait IsCooling {}

/// Check identical contents of two files, e.g. signature files, or
/// files containing a single hash value.
pub fn check_equal_content<Kind: FileKind + IsCooling>(
    first: &FilePath<Kind>,
    second: &FilePath<Kind>,
) -> Result<Vec<u8>> {
    let first = first.as_ref();
    let second = second.as_ref();
    let a = std::fs::read(first)
        .with_context(|| anyhow!("reading the first file, {first:?}"))
        .map_err(AnyhowError)?;
    let b = std::fs::read(second)
        .with_context(|| anyhow!("reading the second file, {second:?}"))
        .map_err(AnyhowError)?;
    if a != b {
        Err(AnyhowError(anyhow!(
            "{} file has changed:\n\
             {first:?}:\n{:?}\n\
             {second:?}:\n{:?}\n",
            Kind::SHORT_DESC,
            a.as_bstr(),
            b.as_bstr()
        )))?
    }
    Ok(b)
}
