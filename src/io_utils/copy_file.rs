use std::{fs::File, path::Path};

use anyhow::{anyhow, Context, Result};
use cj_path_util::temp_file::unbuffered_temp_file_for;

/// Like `std::fs::copy` except uses a temp file and rename approach
/// to writing to `target`.
pub fn copy_file(source: &Path, target: &Path) -> Result<()> {
    let mut inp = File::open(source).with_context(|| {
        anyhow!("opening input file {source:?} for copying")
    })?;
    let mut outp =
        unbuffered_temp_file_for(target, None).with_context(|| {
            anyhow!("opening output file {target:?} for copying")
        })?;
    std::io::copy(&mut inp, &mut *outp).with_context(|| {
        anyhow!("copying data from {source:?} to {target:?}")
    })?;
    outp.persist()
        .with_context(|| anyhow!("finishing copying to {target:?}"))?;
    Ok(())
}
