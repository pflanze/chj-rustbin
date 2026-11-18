use std::path::Path;

use anyhow::{anyhow, bail, Context, Result};
use bstr::ByteSlice;

use crate::script_tools::ScriptContext;

// Once again.

impl ScriptContext {
    /// Call out to `sha256sum` tool to calculate the SHA-256 hash as a
    /// hex number string
    pub fn sha256sum(&self, path: &Path) -> Result<String> {
        let (out, err) =
            self.cmd_capturing_both("sha256sum", [path], None, &[])?;
        if let Some((hash, _rest)) = out.split_once_str(b" ") {
            let s = String::from_utf8(hash.to_vec()).with_context(|| {
                anyhow!(
                "decoding output of sha256sum tool, {out:?} (stderr: {err:?})"
            )
            })?;
            if s.len() != 64 {
                bail!("sha256sum returned a string with different size than 64: {s:?}")
            }
            Ok(s)
        } else {
            bail!("sha256sum has not returned a splittable output, but {out:?} (stderr: {err:?})")
        }
    }
}
