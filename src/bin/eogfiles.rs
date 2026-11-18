use std::{
    ffi::OsStr,
    io::{stdin, Read},
    os::unix::fs::symlink,
    path::PathBuf,
};

use anyhow::{anyhow, bail, Context, Result};
use bstr::{ByteSlice, ByteVec};
use chj_rustbin::{
    script_tools::ScriptContext, util::forked_drop::ForkedDropper,
};
use cj_path_util::path_util::AppendToPath;
use clap::Parser;
use tempfile::tempdir;

#[derive(clap::Parser, Debug)]
#[clap(next_line_help = true)]
/// Wrapper around the `eog` (Eyes Of Gnome?) image viewer to show a number of
/// files in the given order instead of sorting by path
struct Args {
    /// Say some things about what is done
    #[clap(short, long)]
    verbose: bool,

    /// Read the list of paths from standard input
    #[clap(long)]
    stdin: bool,

    /// When reading the list of paths (`--stdin`), use the null-byte as entry
    /// terminator instead of the newline. Implies `--stdin` for now.
    #[clap(short, long)]
    z: bool,

    /// Passed to `eog` (Open in fullscreen mode)
    #[clap(short, long)]
    fullscreen: bool,

    /// Passed to `eog` (Disable image gallery)
    #[clap(short = 'g', long)]
    disable_gallery: bool,

    /// Passed to `eog` (Open in slideshow mode)
    #[clap(short, long)]
    slide_show: bool,

    /// Passed to `eog` (Start a new instance instead of reusing an existing one)
    #[clap(short, long)]
    new_instance: bool,

    /// Passed to `eog` (Open in a single window, if multiple windows are open the first one is used)
    #[clap(short = 'w', long)]
    single_window: bool,

    /// Passed to `eog` (X display to use)
    #[clap(long)]
    display: Option<String>,

    /// Pass paths to all symlinks as arguments to eog. This means eog
    /// will try to show each item, and if it is unable, will show an
    /// error statement for that item position, which could be useful.
    /// Default: pass only the path to the directory containing the
    /// symlinks, which makes eog build the list of items itself and
    /// for that pick only those that it can display.
    #[clap(short, long)]
    all_paths: bool,

    /// The paths to the files to show, in the order in which they should be
    /// shown. Conflicts with `--stdin`.
    files: Vec<PathBuf>,
}

fn main() -> Result<()> {
    let Args {
        verbose,
        stdin: use_stdin,
        z,
        fullscreen,
        disable_gallery,
        slide_show,
        new_instance,
        single_window,
        display,
        all_paths,
        files,
    } = Args::parse();

    let files = if use_stdin || z {
        if !files.is_empty() {
            bail!("both --stdin and file paths given")
        }
        let mut inp = Vec::new();
        {
            stdin().lock().read_to_end(&mut inp)?;
        }
        let eol = if z { b'\0' } else { b'\n' };
        inp.split(|b| *b == eol)
            .filter(|path| !path.is_empty())
            .map(|path| -> Result<PathBuf> {
                let path: &OsStr = path
                    .to_os_str()
                    .context("converting record from stdin to OsStr")?;
                Ok(PathBuf::from(path))
            })
            .collect::<Result<_>>()?
    } else {
        files
    };

    if verbose {
        dbg!(&files);
    }

    let temp = ForkedDropper::new(tempdir()?)?;
    let temp_path = temp.path();

    let mut eog_path_args = Vec::new();

    for (i, file) in files.iter().enumerate() {
        match file.metadata() {
            Ok(m) => {
                if !m.is_file() {
                    continue;
                }
            }
            Err(e) => match e.kind() {
                std::io::ErrorKind::NotFound => {
                    eprintln!("skipping non-existing path {file:?}");
                    continue;
                }
                _ => Err(e).with_context(|| {
                    anyhow!("getting metadata for path {file:?}")
                })?,
            },
        }

        let target = file
            .canonicalize()
            .with_context(|| anyhow!("canonicalizing path {file:?}"))?;

        let mut filename: Vec<u8> = format!("{i:04}-").into_bytes();
        filename.push_str(
            file.file_name()
                .ok_or_else(|| anyhow!("path has no filename: {file:?}"))?
                .as_encoded_bytes(),
        );
        let filename = filename.to_os_str()?;
        let source = temp_path.append(&filename);
        symlink(&target, &source).with_context(|| {
            anyhow!("creating symlink for {target:?} at {source:?}")
        })?;
        eog_path_args.push(source);
    }

    if !eog_path_args.is_empty() {
        let ctx = ScriptContext {
            x: verbose.then_some(1),
            cwd: None,
            output: None,
        };

        let mut eog_args: Vec<&OsStr> = vec![];

        if fullscreen {
            eog_args.push("--fullscreen".as_ref())
        }
        if disable_gallery {
            eog_args.push("--disable-gallery".as_ref())
        }
        if slide_show {
            eog_args.push("--slide-show".as_ref())
        }
        if new_instance {
            eog_args.push("--new-instance".as_ref())
        }
        if single_window {
            eog_args.push("--single-window".as_ref())
        }
        if let Some(display) = &display {
            eog_args.push("--display".as_ref());
            eog_args.push(display.as_ref());
        }
        if all_paths {
            eog_args.extend(
                eog_path_args.iter().map(|path| -> &OsStr { path.as_ref() }),
            );
        } else {
            eog_args.push(temp_path.as_ref());
        }

        ctx.cmd("eog", eog_args)?;
    }

    Ok(())
}
