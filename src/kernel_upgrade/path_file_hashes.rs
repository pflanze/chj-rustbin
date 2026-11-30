use std::collections::HashMap;

use anyhow::{anyhow, bail, Context, Result};
use bstr::{BStr, BString, ByteSlice};

use crate::kernel_upgrade::{
    file_kind::{FileName, FilePath},
    get_hashes_and_patch::{FileKindPatchXzChecked, FileKindSumsChecked},
};

/// Map a relative path (or really currently: file name) to the
/// SHA-256 hash hex string
pub struct PathFileHashes(HashMap<FileName<FileKindPatchXzChecked>, BString>);

impl PathFileHashes {
    /// Parse a sha256sum file
    pub fn load(
        sums_path: &FilePath<FileKindSumsChecked>,
    ) -> Result<PathFileHashes> {
        eprintln!("parsing {sums_path:?}");
        let contents: BString = std::fs::read(&sums_path)
            .with_context(|| anyhow!("reading {sums_path:?}"))?
            .into();

        let mut lines: Vec<_> =
            contents.split(|c| *c == b'\n' || *c == b'\r').collect();
        if lines.last() == Some(&b"".as_slice()) {
            lines.pop();
        }

        let table = lines.iter()
            .enumerate()
            .map(|(i, line)|-> Result<(_, _)> {
                let line = line.as_bstr();
                let items : Vec<&BStr> = line.split_str(b"  ").map(|b| b.as_bstr()).collect();
                match items.as_slice() {
                    [hash, path] => {
                        let path_str = std::str::from_utf8(path)
                            .with_context(|| anyhow!("decoding file name as string: {path:?}"))?;
                        let file_name = FileName::new(path_str)?;
                        Ok((file_name, (*hash).to_owned()))
                    },
                    _ =>  bail!(
                        "file {sums_path:?} line {} does not contain 2 items split by '  ': \
                         {items:?}",
                        i + 1
                    )
                }
            }).collect::<Result<HashMap<FileName<FileKindPatchXzChecked>, BString>>>()?;
        Ok(PathFileHashes(table))
    }

    pub fn get(
        &self,
        for_file_name: &FileName<FileKindPatchXzChecked>,
    ) -> Option<&BString> {
        self.0.get(for_file_name)
    }
}
