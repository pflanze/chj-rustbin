use std::path::PathBuf;

use anyhow::Result;
use chj_rustbin::scripting::linux::config::Config;
use clap::Parser;

#[cfg(not(miri))]
#[global_allocator]
static GLOBAL: mimalloc::MiMalloc = mimalloc::MiMalloc;

#[derive(clap::Parser, Debug)]
#[clap(next_line_help = true)]
/// Show the differences between two Linux kernel `.config` files in an easy to
/// read manner
struct Args {
    /// Do not show entries that are new or disappeared when they were or are not set
    #[clap(short, long)]
    less: bool,

    /// Left-hand file path
    file1: PathBuf,

    /// Right-hand file path
    file2: PathBuf,
}

fn main() -> Result<()> {
    let Args { less, file1, file2 } = Args::parse();

    let config1 = Config::from_path(&file1)?;
    let config2 = Config::from_path(&file2)?;

    let differences = config1.diff(&config2);

    // dbg!(differences);

    for difference in differences {
        if !(less && difference.diff.is_not_set_new_or_disappeared()) {
            println!("{difference}");
        }
    }

    Ok(())
}
