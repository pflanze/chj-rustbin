use anyhow::{anyhow, bail, Context, Result};
use bstr::{BStr, BString};

use crate::{
    kernel_upgrade::{
        check_equal_content::check_equal_content,
        file_kind::FilePath,
        get_hashes_and_patch::{
            FileKindHashFileChecked, FileKindHashFileCooling,
        },
    },
    text::parseutil::parse_hex_digit,
};

pub struct HashFile {
    sum: BString,
}

impl HashFile {
    pub fn check_equal(
        first: &FilePath<FileKindHashFileCooling>,
        second: &FilePath<FileKindHashFileCooling>,
    ) -> Result<Self> {
        let content = check_equal_content(first, second)?;
        Self::from_bstring(BString::from(content)).with_context(|| {
            anyhow!("checking content of hash files {first:?} / {second:?}")
        })
    }

    fn from_bstring(content: BString) -> Result<Self> {
        let expected_len = 64;
        let actual_len = content.len();
        if actual_len != expected_len {
            bail!("expected length {expected_len} but got {actual_len}")
        }
        for b in &*content {
            let c: char = char::from_u32(*b as u32)
                .ok_or_else(|| anyhow!("invalid character code {b:?}"))?;
            parse_hex_digit(c)?;
        }
        Ok(Self { sum: content })
    }

    pub fn read(path: &FilePath<FileKindHashFileChecked>) -> Result<Self> {
        let content = BString::from(
            std::fs::read(path)
                .with_context(|| anyhow!("reading file {path:?}"))?,
        );
        Self::from_bstring(content)
            .with_context(|| anyhow!("checking content of hash file {path:?}"))
    }

    pub fn sum(&self) -> &BStr {
        self.sum.as_ref()
    }
}
