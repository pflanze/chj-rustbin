use std::{fmt::Display, path::Path};

use anyhow::{Context, Result, bail};
use bstr::{BString, ByteSlice};

use crate::{script_tools::ScriptContext, text::parseutil::parse_hex_digit};

// Once again. With some type safety this time.

#[derive(Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Sha256Hash(String);

impl Display for Sha256Hash {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.0.fmt(f)
    }
}

impl AsRef<str> for Sha256Hash {
    fn as_ref(&self) -> &str {
        self.0.as_ref()
    }
}

impl Sha256Hash {
    pub fn from_bstring(content: BString) -> Result<Self> {
        Self::from_string(
            String::from_utf8(content.to_vec())
                .context("decoding SHA256 hex hash data as string")?,
        )
    }

    pub fn from_string(content: String) -> Result<Self> {
        let expected_len = 64;
        let actual_len = content.len();
        if actual_len != expected_len {
            bail!("expected length {expected_len} but got {actual_len}")
        }
        for c in content.chars() {
            parse_hex_digit(c)?;
        }
        Ok(Self(content))
    }
}

impl ScriptContext {
    /// Call out to `sha256sum` tool to calculate the SHA-256 hash as a
    /// hex number string
    pub fn sha256sum(&self, path: &Path) -> Result<Sha256Hash> {
        let (out, err) =
            self.cmd_capturing_both("sha256sum", [path], None, &[])?;
        if let Some((hash, _rest)) = out.split_once_str(b" ") {
            Sha256Hash::from_bstring(BString::from(hash))
        } else {
            bail!(
                "sha256sum has not returned a splittable output, but {out:?} (stderr: {err:?})"
            )
        }
    }
}
