use anyhow::{anyhow, Context, Result};
use bstr::BString;

use crate::{
    kernel_upgrade::{
        check_equal_content::check_equal_content,
        file_kind::FilePath,
        get_hashes_and_patch::{
            FileKindHashFileChecked, FileKindHashFileCooling,
        },
    },
    scripting::sha256sum::Sha256Hash,
};

impl Sha256Hash {
    /// Ensure two files holding hash values contain the same value
    pub fn check_equal_hash_file(
        first: &FilePath<FileKindHashFileCooling>,
        second: &FilePath<FileKindHashFileCooling>,
    ) -> Result<Self> {
        let content = check_equal_content(first, second)?;
        Self::from_bstring(BString::from(content)).with_context(|| {
            anyhow!("checking content of hash files {first:?} / {second:?}")
        })
    }

    /// Read the hash from a file holding it
    pub fn read_hash_file(
        path: &FilePath<FileKindHashFileChecked>,
    ) -> Result<Self> {
        let content = BString::from(
            std::fs::read(path)
                .with_context(|| anyhow!("reading file {path:?}"))?,
        );
        Self::from_bstring(content)
            .with_context(|| anyhow!("checking content of hash file {path:?}"))
    }
}
