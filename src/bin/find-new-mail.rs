use std::{
    path::{Path, PathBuf},
    str::FromStr,
    time::{Duration, SystemTime},
};

use anyhow::{Context, Result, anyhow};
use clap::Parser;

use chj_rustbin::{
    io::unix::unix_file_content_key::UnixFileContentKey, mystring::MyString31,
};
use log::debug;

fn path_mtime(path: &Path) -> Result<u64> {
    (|| -> Result<_> {
        let m: std::fs::Metadata = path.metadata()?;
        let mtime: SystemTime = m.modified()?;
        let unix: u64 = mtime.duration_since(SystemTime::UNIX_EPOCH)?.as_secs();
        Ok(unix)
    })()
    .with_context(|| anyhow!("getting modification time of path {path:?}"))
}

#[derive(clap::Parser, Debug)]
struct FilterOpts {
    /// Mails must carry a delivery time newer than this unix time
    /// stamp
    #[clap(long)]
    newer_than_unixtime: Option<u64>,

    /// Mails must carry a delivery time newer than the modification
    /// time of the file at this path
    #[clap(long)]
    newer_than_file_path: Option<PathBuf>,

    /// Print the given string if both `--newer-than-...` options were
    /// given and the file is newer than the given unixtime. The
    /// string `{t}` is replaced with the time derived from the file.
    #[clap(long)]
    newer_than_file_print: Option<String>,
}

#[derive(Debug)]
enum NewerThan {
    None,
    Time(u64),
    Switched(String),
}

impl FilterOpts {
    /// Process the given options into a single time point; if both
    /// options were given, returns the newer time. Returns None if no
    /// option was given. Returns an error if a given file's path
    /// couldn't be used.
    fn newer_than_unixtime(&self) -> Result<NewerThan> {
        match self {
            FilterOpts {
                newer_than_unixtime: Some(t),
                newer_than_file_path: None,
                newer_than_file_print: _,
            } => Ok(NewerThan::Time(*t)),
            FilterOpts {
                newer_than_unixtime: None,
                newer_than_file_path: Some(path),
                newer_than_file_print: _,
            } => path_mtime(path).map(NewerThan::Time),
            FilterOpts {
                newer_than_unixtime: Some(t1),
                newer_than_file_path: Some(path),
                newer_than_file_print,
            } => {
                let t2 = path_mtime(path)?;
                if let Some(newer_than_file_print) = newer_than_file_print {
                    if t2 > *t1 {
                        let s = newer_than_file_print
                            .replace("{t}", &t2.to_string());
                        return Ok(NewerThan::Switched(s));
                    }
                }
                Ok(NewerThan::Time((*t1).max(t2)))
            }
            FilterOpts {
                newer_than_unixtime: None,
                newer_than_file_path: None,
                newer_than_file_print: _,
            } => Ok(NewerThan::None),
        }
    }
}

#[derive(clap::Parser, Debug)]
/// Print files in a Maildir that have a newer delivery time than a
/// given time.
#[clap(name = "find-new-mail from chj-rustbin")]
struct Opt {
    /// Show what it's doing
    #[clap(short, long)]
    verbose: bool,

    /// Show what it's doing in more detail
    #[clap(long)]
    debug: bool,

    /// Poll until there are files to be listed
    #[clap(long)]
    poll: bool,

    /// How long to sleep between polls in seconds (float)
    #[clap(long, default_value = "3")]
    sleep_time: f64,

    /// How long to poll in total in seconds (float) before exiting
    /// (default: no limit)
    #[clap(long)]
    poll_total_time: Option<f64>,

    #[clap(flatten)]
    filter_opts: FilterOpts,

    /// Path to the directory with the incoming email
    dir: PathBuf,
}

/// Returns the filenames of the files (that are newer than the given
/// filters, if any).
fn check(
    dir: &Path,
    newer_than_time: Option<u64>,
) -> Result<Vec<(u64, MyString31)>> {
    let dir = std::fs::read_dir(&dir)?;
    let mut items = Vec::new();
    for item in dir {
        let item = item?;
        let name = item.file_name();
        if let Ok(name) = name.into_string() {
            // 1622820231.16542.foo
            if let Some((timestr, _)) = name.split_once('.') {
                if let Ok(time) = u64::from_str(timestr) {
                    if let Some(min_time) = newer_than_time {
                        if time > min_time {
                            items.push((time, name.into()));
                        }
                    } else {
                        // Always print
                        items.push((time, name.into()));
                    }
                } else {
                    // warn?
                }
            } else {
                // warn?
            }
        } else {
            // warn?
        }
    }
    Ok(items)
}

fn main() -> Result<()> {
    let opt: Opt = Opt::parse();

    if opt.verbose {
        unsafe {
            std::env::set_var("RUST_LOG", "info");
        }
    }
    if opt.debug {
        unsafe {
            std::env::set_var("RUST_LOG", "trace");
        }
    }
    env_logger::init();

    let mut found = if opt.poll {
        if let Some(found) = (|| -> Result<Option<Vec<(u64, MyString31)>>> {
            let start = SystemTime::now();
            // The 'key' is used to tell whether anything has changed
            let mut last_key: Option<(UnixFileContentKey, Option<u64>)> = None;
            loop {
                let newer_than_time = {
                    let filter_opts = &opt.filter_opts;
                    let newer_than = filter_opts.newer_than_unixtime()?;
                    debug!("filter_opts = {filter_opts:?} => {newer_than:?}");
                    match newer_than {
                        NewerThan::None => None,
                        NewerThan::Time(t) => Some(t),
                        NewerThan::Switched(s) => {
                            println!("{s}");
                            return Ok(None);
                        }
                    }
                };

                let key = Some((
                    UnixFileContentKey::from_path_metadata(&opt.dir)
                        .with_context(|| {
                            anyhow!("getting metadata from path {:?}", opt.dir)
                        })?,
                    newer_than_time,
                ));

                if key != last_key {
                    last_key = key;

                    let found = check(&opt.dir, newer_than_time)?;
                    debug!("found = {found:?}");
                    if !found.is_empty() {
                        return Ok(Some(found));
                    }
                    if let Some(poll_total_time) = opt.poll_total_time {
                        let dur = SystemTime::now().duration_since(start)?;
                        if dur.as_secs_f64() > poll_total_time {
                            return Ok(None);
                        }
                    }
                }

                std::thread::sleep(Duration::from_secs_f64(opt.sleep_time));
            }
        })()
        .transpose()
        {
            found
        } else {
            return Ok(());
        }
    } else {
        // Stupid COPY
        let newer_than = opt.filter_opts.newer_than_unixtime()?;
        let newer_than_time = match newer_than {
            NewerThan::None => None,
            NewerThan::Time(t) => Some(t),
            NewerThan::Switched(s) => {
                println!("{s}");
                return Ok(());
            }
        };
        check(&opt.dir, newer_than_time)
    }
    .with_context(|| anyhow!("reading directory {:?}", opt.dir))?;

    found.sort();

    for item in found {
        println!("{}", item.1);
    }

    Ok(())
}

#[test]
fn t_size() {
    use chj_rustbin::mystring::{MyString23, MyString31};
    use std::mem::size_of;
    assert_eq!(size_of::<(u64, MyString23)>(), 4 * 8);
    assert_eq!(size_of::<(u64, MyString31)>(), 5 * 8);
    assert_eq!(size_of::<[(u64, MyString31); 10]>(), 10 * 5 * 8);
}
