use std::{
    borrow::Borrow,
    cmp::Ordering,
    collections::HashMap,
    ffi::OsString,
    io::{BufWriter, IoSlice, stdin, stdout},
    marker::PhantomData,
    ops::BitXor,
    os::unix::prelude::OsStrExt,
    path::{Path, PathBuf},
    str::FromStr,
    sync::{Arc, Mutex},
    time::SystemTime,
};

use anstyle::{AnsiColor, Color, Style};
use anyhow::{Context, Result, anyhow, bail};
use bstr::{BStr, ByteSlice};
use chrono::{DateTime, Datelike, Local, Timelike};
use clap_with_warnings::clap_with_warnings;
use internal_iterator::InternalIterator;
use log::info;
use rand::{Rng, rngs::ThreadRng};
use rayon::{
    iter::{IntoParallelIterator, ParallelBridge},
    prelude::ParallelIterator,
    slice::{ParallelSlice, ParallelSliceMut},
};
use regex::Regex;

use chj_rustbin::{
    bag::Bag,
    contents::Contents,
    cpu_probe,
    efficient_regex::EfficientRegex,
    file_location,
    grep::{
        ContentsWithMatchRange, ContextLineKind, file_contents,
        split3_line_range,
    },
    io::{
        unix::unix_file_type::UnixFileTypeMask, unix_gr::GrInfoCache,
        unix_pw::PwInfoCache, write_all_vectored::write_all_vectored,
    },
    io_utils::{
        broken_pipe_to_exit::BrokenPipeToExit,
        read_buf::{ParReadBufStream, ReadBufStream},
    },
    is_a_terminal::is_a_terminal,
    limited_eprintln,
    lst::{
        get_items::{
            GetItems, GetItemsIgnore, GetItemsInfo, Item, UnixFileType,
        },
        possibly_segmented_path::PossiblySegmentedPath,
        segmented_path::{SegmentedPath, tmp_path_buffer},
    },
    merge_trait::Merge,
    probe,
    shared_regions::SharedRegions,
    text::{
        bstr_parseutil::starts_with_word,
        yattable::{Widths, YatTable},
    },
    time::{age_at::AgeAt, small_system_time::SmallSystemTime},
    util::display_vec::DebugItems,
};

const MIN_OUT_SLICE_LEN: usize = 500000;

#[derive(clap::ValueEnum, Clone, Debug)]
enum ColorMode {
    Always,
    Never,
    Auto,
}

impl FromStr for ColorMode {
    type Err = anyhow::Error;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        match s {
            "always" => Ok(Self::Always),
            "never" => Ok(Self::Never),
            "auto" => Ok(Self::Auto),
            _ => bail!(
                "invalid string {s:?} for color mode, expecting always|never|auto"
            ),
        }
    }
}

#[derive(clap::Args, Debug)]
struct PrintOpts {
    /// The exit code to use when writing to stdout reports a broken pipe
    /// (default: 141)
    #[clap(long)]
    broken_pipe_exit_code: Option<i32>,

    /// Disable parallelism in some places; default: use parallelism.
    #[clap(long)]
    dev_single_threaded: bool,

    /// Show the position, if any, of the last file content match, by
    /// appending `:line:col` to each path
    #[clap(short = ':', long)]
    pos: bool,

    /// Show the matched strings (as per the last command doing
    /// content matching). If you want to see the whole line(s)
    /// containing the match, see `--context`.
    #[clap(short = 'm', long)]
    show_matches: bool,

    /// Show full context line(s) containing the match, 0 meaning just
    /// the line(s) containing the match. This is unlike
    /// `--show-matches` which just shows the match itself.
    #[clap(short = 'C', long)]
    context: Option<usize>,

    /// The prefix to use for showing lines when `--show-matches` or `--context` is
    /// used.
    #[clap(long, default_value = "# ")]
    show_matches_prefix: String,

    /// Show the nearest "function" intro (non-whitespace line start,
    /// up to the next '{') above a match
    #[clap(short = 'p', long)]
    show_function: bool,
}

#[clap_with_warnings]
#[derive(clap::Parser, Debug)]
/// Partial `ls` replacement that takes the paths to (sort and) show
/// from stdin
///
/// Formatting should behave exactly like `ls -l`, except for the
/// following known bugs: (1) ACLs are not checked (shown by ls as `+`
/// after permissions); (2) major and minor device numbers are not
/// aligned in columns like ls does.
///
/// Color mode should behave exactly like `ls` on a 16-color terminal.
///
/// There is a difference in behaviour when showing symlinks on
/// world-writable sticky folders (tmp folders), probably because the
/// kernel inhibits following the link for non-symlink `stat`, and
/// `ls` does something different.
///
/// Sorting should behave like `ls` when `--like-ls` is given.
#[clap(name = "lst from chj-rustbin")]
struct Opt {
    /// Use &Path to store paths; default: segmented paths.
    #[clap(long)]
    dev_old_path: bool,

    /// Say what is done
    #[clap(short, long)]
    verbose: bool,

    /// Say what is done
    #[clap(short, long)]
    debug: bool,

    /// Get the path listing internally instead of reading it from
    /// stdin: list the file names in the given directories (1 level
    /// deep)
    #[clap(long)]
    ls: Vec<PathBuf>,

    /// Get the path listing internally instead of reading it from
    /// stdin: list the file tree in the given directories (all depths)
    #[clap(long)]
    find: Vec<PathBuf>,

    /// Do not report an error if the same base path is given multiple
    /// times via --ls or --find (or a mix there-of)
    #[clap(long)]
    allow_duplicate_basepaths: bool,

    /// When using `--find` or `--ls`, include the given directory itself
    /// as an item (by default, only include the items found inside the dir)
    #[clap(long)]
    include_top: bool,

    /// When using `--find` or `--ls`, include the base path when
    /// printing the paths to individual items, otherwise only print
    /// the relative path below the base path (default: on if multiple
    /// base directories are provided, off otherwise)
    #[clap(short, long)]
    fullpath: bool,

    /// Ignore paths matching the given regex (not glob pattern!)
    #[clap(long)]
    ignore_path_regex: Vec<Regex>,

    /// Ignore items matching the given file name (not a regex or glob
    /// pattern, and must not contain slashes)
    #[clap(long)]
    ignore_item_name: Vec<OsString>,

    /// Ignore items for which the file name matches the given regex
    /// (not glob pattern!)
    #[clap(long)]
    ignore_item_regex: Vec<Regex>,

    /// Print entries as "long" listing, like `ls -l`
    #[clap(short, long)]
    long: bool,

    /// In `--long` mode, whether to show color
    #[clap(long, default_value = "auto")]
    color: ColorMode,

    /// Expect inputs trailed by zero-bytes
    #[clap(short, long)]
    z: bool,

    /// Print output records separated by zero-bytes
    #[clap(long)]
    zo: bool,

    /// Sort by modification time
    #[clap(short, long)]
    time: bool,

    /// Sort in the reverse. (This is more efficient than using
    /// default sort order and then the `reverse` processing command.)
    #[clap(short, long)]
    reverse: bool,

    /// When `--time` is given, change the sort order to be with the
    /// newest items at the bottom by default. The fall-back sorting
    /// happens *forward* alphabetically (a file with path `a` is
    /// shown above a file with path `b` if both have the same
    /// time). This is unlike `ls` which requires the `--reverse`
    /// option to get this sort order, and then has the alpha fallback
    /// on its head. `--reverse` reverses both time and alpha fallback
    /// order (meaning alpha is then on its head, as expected).
    #[clap(long)]
    time_reversed: bool,

    /// When using `filter-days`, whether to let through items that
    /// are from the future; by default, only let them through if less
    /// than half a day in the future and 0 days is included in the
    /// filter range
    #[clap(long)]
    show_files_from_future: bool,

    #[clap(flatten)]
    print_opts: PrintOpts,

    /// Disable the optimizer for processing commands (in case there
    /// are bugs in it?)
    #[clap(long)]
    no_optimize: bool,

    /// Any number of post-processing commands after initial sorting:
    /// `skip n` skips up to n items from the top, `skip-tail n` skips
    /// up to n items from the bottom, `head n` takes up to the n top
    /// items, `tail n` takes up to the n bottom items, `reverse`
    /// reverses the items in the selection, `filter-days
    /// n|..n|n..|from..to` filters mtime age in rounded days.
    processing_commands: Vec<String>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum IntRange {
    At(u16),
    RangeFrom(u16),
    RangeTo(u16),
    RangeInclusive(u16, u16),
}

impl FromStr for IntRange {
    type Err = anyhow::Error;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        if let Some((from, to)) = s.split_once("..") {
            if from.is_empty() {
                Ok(IntRange::RangeTo(to.parse()?))
            } else if to.is_empty() {
                Ok(IntRange::RangeFrom(from.parse()?))
            } else {
                Ok(IntRange::RangeInclusive(from.parse()?, to.parse()?))
            }
        } else {
            Ok(IntRange::At(s.parse()?))
        }
    }
}

// XX should impl one of the random value generation traits instead
impl IntRange {
    pub fn random(rng: &mut ThreadRng) -> Self {
        // Reminder to update it
        match IntRange::RangeTo(0) {
            IntRange::At(_) => (),
            IntRange::RangeFrom(_) => (),
            IntRange::RangeTo(_) => (),
            IntRange::RangeInclusive(_, _) => (),
        }
        match rng.gen_range::<u8, _>(0..4) {
            0 => IntRange::At(rng.gen_range(0..10)),
            1 => IntRange::RangeFrom(rng.gen_range(0..12)),
            2 => IntRange::RangeTo(rng.gen_range(0..20)),
            3 => {
                let from = rng.gen_range(0..11);
                IntRange::RangeInclusive(from, from + rng.gen_range(0..8))
            }
            _ => unreachable!(),
        }
    }
}

#[derive(Clone, Debug)]
struct RegexWithEq(regex::bytes::Regex);

impl PartialEq for RegexWithEq {
    fn eq(&self, other: &Self) -> bool {
        self.0.as_str() == other.0.as_str()
    }
}

/// Which items to report when using content search
#[derive(Clone, Debug, PartialEq)]
enum ItemFindMode {
    NonMatching,
    Matching,
    AllMatches,
}

struct InvertAndGlobal {
    invert: bool,
    global: bool,
}

impl ItemFindMode {
    fn from_bools(
        InvertAndGlobal { invert, global }: InvertAndGlobal,
        invert_lines_msg: &str,
    ) -> Result<Self, String> {
        match (invert, global) {
            (false, false) => Ok(ItemFindMode::Matching),
            (false, true) => Ok(ItemFindMode::AllMatches),
            (true, false) => Ok(ItemFindMode::NonMatching),
            (true, true) => Err(format!(
                "both inversion (`!`{invert_lines_msg}) and `g` (global) given"
            )),
        }
    }

    fn to_bools(&self) -> InvertAndGlobal {
        match self {
            ItemFindMode::Matching => InvertAndGlobal {
                invert: false,
                global: false,
            },
            ItemFindMode::AllMatches => InvertAndGlobal {
                invert: false,
                global: true,
            },
            ItemFindMode::NonMatching => InvertAndGlobal {
                invert: true,
                global: false,
            },
        }
    }
}

#[derive(Clone, Debug, PartialEq)]
enum ProcessingCommand {
    Skip(usize),
    SkipTail(usize),
    Head(usize),
    Tail(usize),
    Filter {
        invert: bool,
        file_types: UnixFileTypeMask,
    },
    FilterDays(IntRange),
    Reverse,
    LineGrep {
        item_find_mode: ItemFindMode,
        invert_lines: bool,
        regex: RegexWithEq,
    },
    FileGrep {
        item_find_mode: ItemFindMode,
        regex: RegexWithEq,
    },
}

impl ProcessingCommand {
    /// Return the command to run on a reversed sequence to get the
    /// same results as running the original then reversing the result
    fn reversed(&self) -> Self {
        match self {
            ProcessingCommand::Skip(n) => ProcessingCommand::SkipTail(*n),
            ProcessingCommand::SkipTail(n) => ProcessingCommand::Skip(*n),
            ProcessingCommand::Head(n) => ProcessingCommand::Tail(*n),
            ProcessingCommand::Tail(n) => ProcessingCommand::Head(*n),
            // Weird one, should not be encountered because we already
            // take spans without Reverse
            ProcessingCommand::Reverse => ProcessingCommand::Reverse,
            // No change
            ProcessingCommand::FilterDays(_)
            | ProcessingCommand::Filter {
                invert: _,
                file_types: _,
            }
            | ProcessingCommand::LineGrep {
                item_find_mode: _,
                regex: _,
                invert_lines: _,
            }
            | ProcessingCommand::FileGrep {
                item_find_mode: _,
                regex: _,
            } => self.clone(),
        }
    }
}

fn parse_processing_commands(
    processing_commands: &[String],
) -> Result<Vec<ProcessingCommand>> {
    let mut cmds = Vec::new();
    let mut i = 0;
    while i < processing_commands.len() {
        let cmd_str: &str = processing_commands[i].as_ref();
        i += 1;
        let parse_usize = |i: &mut usize| -> Result<usize> {
            if *i < processing_commands.len() {
                let arg_str: &str = processing_commands[*i].as_ref();
                *i += 1;
                Ok(arg_str.parse().with_context(|| anyhow!(
                    "expecting number argument after processing command {cmd_str:?}, \
                     got {arg_str:?}"))?)
            } else {
                bail!(
                    "missing number argument after processing command {cmd_str:?}"
                )
            }
        };
        let parse_range = |i: &mut usize| -> Result<IntRange> {
            if *i < processing_commands.len() {
                let arg_str: &str = processing_commands[*i].as_ref();
                *i += 1;
                Ok(arg_str.parse().with_context(|| anyhow!(
                    "expecting number/range argument after processing command {cmd_str:?}, \
                     got {arg_str:?}"))?)
            } else {
                bail!(
                    "missing number argument after processing command {cmd_str:?}"
                )
            }
        };
        let parse_filter = |i: &mut usize| -> Result<ProcessingCommand> {
            let help_allowed = "f|d|l|s|c|b|p (or '-' as alias for 'f'), \
                                multiple allowed (with optional '|'), optionally prefixed with '!'";
            let help = || {
                format!(
                    "file type filtering argument ({help_allowed}) \
                     after processing command"
                )
            };
            if *i < processing_commands.len() {
                let arg_str: &str = processing_commands[*i].as_ref();
                *i += 1;
                let all_chars = arg_str.trim().chars();
                let mut chars = all_chars.clone();
                let mut invert = false;
                if chars.next() == Some('!') {
                    invert = true;
                } else {
                    chars = all_chars;
                }
                let mut file_types = 0;
                for c in chars {
                    match c {
                        '|' | ' ' => (),
                        _ => {
                            if let Some(ft) = UnixFileType::from_type_char(c) {
                                file_types |= ft.as_mask();
                            } else {
                                bail!(
                                    "invalid file type character {c:?} in argument {arg_str:?} \
                                     of processing command {cmd_str:?}, allowed: {help_allowed}"
                                )
                            }
                        }
                    }
                }
                Ok(ProcessingCommand::Filter { invert, file_types })
            } else {
                bail!("missing {} {cmd_str:?}", help())
            }
        };
        let parse_grep = |i: &mut usize,
                          cmd_name,
                          line_based: bool|
         -> Result<ProcessingCommand> {
            let help = || {
                format!(
                    "Usage: {cmd_name} <options> <regex>\n  \
                     <options>: a combination of the 4 characters !, g, ~, i (or the empty string),\n    \
                     where repetitions invert the previous value and the default is off:\n    \
                     !: invert the filtering;\n    \
                     g: global search--report all the matches, not just the first (best used with `--pos`); conflicts with `!`;\n    \
                     ~: invert the regular expression match (equivalent to '!' in the case of `file-grep`);\n    \
                     i: case-insensitive search.\n  \
                     <regex>: regular expression to match per line (for `line-grep`) or on the whole file (`file-grep`)"
                )
            };

            let mut get_arg = |missing: &str| -> Result<&str> {
                if *i >= processing_commands.len() {
                    bail!("missing {missing} after {cmd_name:?}.\n{}", help())
                }
                let s = &processing_commands[*i];
                *i += 1;
                Ok(s)
            };

            let options = get_arg("both arguments")?;
            let regex_string = get_arg("the second argument")?;

            let mut invert = false;
            let mut global = false;
            let mut invert_lines = false;
            let mut insensitive = false;
            for c in options.chars() {
                match c {
                    '!' => invert = true.bitxor(invert),
                    '~' => invert_lines = true.bitxor(invert_lines),
                    'g' => global = true.bitxor(global),
                    'i' => insensitive = true.bitxor(insensitive),
                    _ => bail!(
                        "invalid option character {c:?} in options {options:?} after `{cmd_name}`.\n{}",
                        help()
                    ),
                }
            }

            let mut regex = regex::bytes::RegexBuilder::new(regex_string);
            regex.case_insensitive(insensitive);
            // Turn EOL matching on unconditionally since 'line-grep'
            // is handled by `file_lines_grep` which feeds inputs to
            // the regex engine line by line (with line ending
            // stripped), thus never have any in that case.
            regex.dot_matches_new_line(true);
            let regex = RegexWithEq(regex.build().with_context(|| {
                anyhow!("parsing regex {regex_string:?} after `{cmd_name}`")
            })?);

            let options_after_cmd_context = |e: String| {
                anyhow!(
                    "{e} in options {options:?} after `{cmd_name}`.\n{}",
                    help()
                )
            };

            if line_based {
                let item_find_mode = ItemFindMode::from_bools(
                    InvertAndGlobal { invert, global },
                    "",
                )
                .map_err(options_after_cmd_context)?;
                Ok(ProcessingCommand::LineGrep {
                    item_find_mode,
                    invert_lines,
                    regex,
                })
            } else {
                let invert = invert.bitxor(invert_lines);
                let item_find_mode = ItemFindMode::from_bools(
                    InvertAndGlobal { invert, global },
                    " or `~`",
                )
                .map_err(options_after_cmd_context)?;
                Ok(ProcessingCommand::FileGrep {
                    item_find_mode,
                    regex,
                })
            }
        };

        let cmd = match cmd_str {
            "skip" => ProcessingCommand::Skip(parse_usize(&mut i)?),
            "skip-tail" => ProcessingCommand::SkipTail(parse_usize(&mut i)?),
            "head" => ProcessingCommand::Head(parse_usize(&mut i)?),
            "tail" => ProcessingCommand::Tail(parse_usize(&mut i)?),
            "reverse" => ProcessingCommand::Reverse,
            "filter" => parse_filter(&mut i)?,
            "filter-days" => {
                ProcessingCommand::FilterDays(parse_range(&mut i)?)
            }
            "line-grep" => parse_grep(&mut i, "line-grep", true)?,
            "file-grep" => parse_grep(&mut i, "file-grep", false)?,
            _ => bail!(
                "unknown processing command {cmd_str:?} -- \
                 valid are: \
                 skip, head, tail, reverse, filter, filter-days, line-grep, file-grep"
            ),
        };
        cmds.push(cmd);
    }
    Ok(cmds)
}

fn remove_two<T>(vec: &mut Vec<T>, i1: usize, i2: usize) {
    assert!(i1 < i2);
    // Could optimize further to move the part after i2 by 2
    // positions, but don't want to do unsafe right now, OK?
    vec.remove(i2);
    vec.remove(i1);
}

fn optimize_processing_commands(
    cmds: &[ProcessingCommand],
) -> Vec<ProcessingCommand> {
    let mut out: Vec<ProcessingCommand> = cmds.to_vec();

    loop {
        // Eliminate duplicate Reverse commands
        if let Some((i, _v)) = out
            .iter()
            .enumerate()
            .find(|(_i, v)| **v == ProcessingCommand::Reverse)
        {
            let rest = &mut out[i + 1..];
            if let Some((i2, _v)) = rest
                .iter()
                .enumerate()
                .find(|(_i, v)| **v == ProcessingCommand::Reverse)
            {
                let inbetween = &mut rest[..i2];
                for item in inbetween {
                    *item = item.reversed();
                }
                remove_two(&mut out, i, i + 1 + i2);
                continue;
            }
        }

        break;
    }

    // Can only do these after the above is finished!

    // Move the single remaining `Reverse` to the end, if present
    if let Some((i, _v)) = out
        .iter()
        .enumerate()
        .find(|(_i, v)| **v == ProcessingCommand::Reverse)
    {
        out.remove(i);
        for item in &mut out[i..] {
            *item = item.reversed();
        }
        out.push(ProcessingCommand::Reverse);
    }

    out
}

#[cfg(test)]
mod tests {
    use super::*;
    use chj_rustbin::lst::get_items::EssentialMetadata;
    use rand::{Rng, thread_rng};
    use rayon::{iter::IntoParallelIterator, slice::ParallelSliceMut};
    use std::{ffi::OsStr, path::Path, time::Duration};

    #[test]
    fn randomt_optimize_processing_commands() {
        let mut rng = thread_rng();

        const APPROX_NUM_PATHS: u16 = if cfg!(miri) { 50 } else { 1000 };

        let num_attempts = if cfg!(miri) { 100 } else { 10000 };

        // Make some random 'paths', each ~20 B long, matching the
        // frequency of 0-bytes we insert
        let backing: Vec<u8> = (0..u32::from(APPROX_NUM_PATHS) * 20)
            .map(|_| {
                if rng.gen_range::<u8, _>(0..20) == 0 {
                    0
                } else {
                    rng.gen_range(65..91)
                }
            })
            .collect();

        // Make items from it
        let now = SystemTime::now();
        let items: Vec<Item<_, _>> = backing
            .split(|c| *c == 0)
            .map(|path| {
                let path: &OsStr = OsStr::from_bytes(path);
                let path: &Path = path.as_ref();
                let ago_seconds: u64 =
                    // 10 days, so that the values for day patterns
                    // actually matter (and the random ranges are
                    // around and a bit over 10 days to match this)
                    rng.gen_range(0..10*24*3600);
                let mtime = now
                    .checked_sub(Duration::from_secs(ago_seconds))
                    .expect("always OK");
                Item::new(
                    path,
                    EssentialMetadata {
                        mtime: mtime.into(),
                        size: 0,
                        mode: 0.into(),
                        uid: 0.into(),
                        gid: 0.into(),
                        nlink: 0,
                        device: None,
                        file_kind: None,
                    },
                    None,
                )
            })
            .collect();
        let mut mini_items: Vec<_> = items.iter().map(MiniItem::from).collect();
        let cmp = cmp_function(
            rng.gen_bool(0.5),
            rng.gen_bool(0.5),
            rng.gen_bool(0.5),
        );
        mini_items.par_sort_by(|a, b| cmp(a, b));

        // Search for invalid optimizations
        let num_runs = match std::env::var_os("LST_NUM_TEST_RUNS") {
            Some(s) => u32::from_str(&s.to_string_lossy())
                .expect("LST_NUM_TEST_RUNS needs a u32 number"),
            None => 4,
        };
        (0..num_runs).into_par_iter().for_each(|thread_i| {
            let mut rng = thread_rng();

            for i in 0..num_attempts {
                let max_len: usize = match rng.gen_range::<u8, _>(0..5) {
                    0 | 1 => 5,
                    2 => 10,
                    3 => 20,
                    4 => 100,
                    _ => unreachable!(),
                };
                let cmds_len: usize = rng.gen_range(1..max_len);
                let cmds_original: Vec<ProcessingCommand> = (0..cmds_len)
                    .map(|_| {
                        // reminder to add cases when it changes:
                        match ProcessingCommand::Reverse {
                            ProcessingCommand::Skip(_) => (),
                            ProcessingCommand::SkipTail(_) => (),
                            ProcessingCommand::Head(_) => (),
                            ProcessingCommand::Tail(_) => (),
                            ProcessingCommand::FilterDays(_) => (),
                            ProcessingCommand::Reverse => (),
                            ProcessingCommand::Filter {
                                invert: _,
                                file_types: _,
                            } => (),
                            ProcessingCommand::LineGrep {
                                item_find_mode: _,
                                invert_lines: _,
                                regex: _,
                            } => (),
                            ProcessingCommand::FileGrep {
                                item_find_mode: _,
                                regex: _,
                            } => (),
                        }
                        match rng.gen_range::<u8, _>(0..7) {
                            0 => ProcessingCommand::Skip(
                                rng.gen_range(0..APPROX_NUM_PATHS.into()),
                            ),
                            1 => ProcessingCommand::SkipTail(
                                rng.gen_range(0..APPROX_NUM_PATHS.into()),
                            ),
                            2 => ProcessingCommand::Head(
                                rng.gen_range(0..APPROX_NUM_PATHS.into()),
                            ),
                            3 => ProcessingCommand::Tail(
                                rng.gen_range(0..APPROX_NUM_PATHS.into()),
                            ),
                            4 => ProcessingCommand::FilterDays(
                                IntRange::random(&mut rng),
                            ),
                            5 => ProcessingCommand::Reverse,
                            6 => ProcessingCommand::Filter {
                                invert: rng.gen_bool(0.5),
                                file_types: rng.r#gen(),
                            },
                            // These just cost expensive file path accesses
                            // 7 => ProcessingCommand::LineGrep {
                            //     invert_outside: rng.gen_bool(0.2),
                            //     invert: rng.gen_bool(0.2),
                            //     regex: RegexWithEq(
                            //         regex::bytes::Regex::new("").expect("OK"),
                            //     ),
                            // },
                            // 8 => ProcessingCommand::FileGrep {
                            //     invert: rng.gen_bool(0.2),
                            //     regex: RegexWithEq(
                            //         regex::bytes::Regex::new("").expect("OK"),
                            //     ),
                            // },
                            _ => unreachable!(),
                        }
                    })
                    .collect();
                let cmds_optimized =
                    optimize_processing_commands(&cmds_original);

                let mut items1 = mini_items.clone();
                let results_original = run_processing_commands(
                    &mut items1,
                    &cmds_original,
                    now,
                    false,
                );
                let mut items2 = mini_items.clone();
                let results_optimized = run_processing_commands(
                    &mut items2,
                    &cmds_optimized,
                    now,
                    false,
                );
                if results_original != results_optimized {
                    panic!(
                        "optimizer failure (thread/i={thread_i}/{i}):\n\
                         items={mini_items:#?}\n\
                         results_original={results_original:#?}\n\
                         results_optimized={results_optimized:#?}\n\
                         cmds_original={cmds_original:#?}\n\
                         cmds_optimized={cmds_optimized:#?}\n\
                     "
                    )
                }
            }
        });
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct InlineLst;

/// If `time_reversed`, then time sorting is with newest items at the
/// bottom by default; this also changes to forward alphanumeric
/// fallback for that sorting.
fn cmp_function<
    'region,
    P: PossiblySegmentedPath<'region, InlineLst> + Copy + Sync + Send + 'region,
>(
    reverse: bool,
    time: bool,
    time_reversed: bool,
) -> for<'i> fn(
    a: &MiniItem<'i, 'region, P>,
    b: &MiniItem<'i, 'region, P>,
) -> Ordering {
    if !time {
        if reverse {
            |b, a| a.path.ci_cmp(b.path)
        } else {
            |a, b| a.path.ci_cmp(b.path)
        }
    } else {
        if time_reversed {
            if !reverse {
                |a, b| a.mtime.cmp(&b.mtime).then_with(|| a.path.ci_cmp(b.path))
            } else {
                |b, a| a.mtime.cmp(&b.mtime).then_with(|| a.path.ci_cmp(b.path))
            }
        } else {
            if reverse {
                |a, b| a.mtime.cmp(&b.mtime).then_with(|| b.path.ci_cmp(a.path))
            } else {
                |b, a| a.mtime.cmp(&b.mtime).then_with(|| b.path.ci_cmp(a.path))
            }
        }
    }
}

/// Only warns on errors, grep_kind is e.g. "file-grep"
fn contents_of_mini_item<
    'i,
    'region: 'i,
    P: PossiblySegmentedPath<'region, InlineLst> + Copy + Sync + Send + 'region,
>(
    grep_kind: &str,
    mini_item: &MiniItem<'i, 'region, P>,
) -> Option<Contents> {
    if let Some(cwmr) = mini_item.content_match.as_ref() {
        Some(cwmr.contents.backing().to_contents())
    } else {
        let mut path_buf = tmp_path_buffer();
        let path = mini_item.path.psp_to_path(None, &mut path_buf);
        match file_contents(path, b'\n') {
            Ok(contents) => Some(contents),
            Err(e) => {
                limited_eprintln!(
                    "{grep_kind}: ignoring file {path:?} with error: {e:#}"
                );
                None
            }
        }
    }
}

/// `invert` is both the signal to invert and provides a clone of the
/// contents, since that may be needed in that case.
fn contents_grep_single<
    'i,
    'region: 'i,
    P: PossiblySegmentedPath<'region, InlineLst> + Copy + Sync + Send + 'region,
>(
    invert: Option<Contents>,
    mini_item: &MiniItem<'i, 'region, P>,
    matches: impl InternalIterator<Item = ContentsWithMatchRange>,
) -> Option<MiniItem<'i, 'region, P>> {
    match matches.next() {
        None => {
            if let Some(contents) = invert {
                Some(mini_item.set_content_match(Some(
                    ContentsWithMatchRange::from_contents(contents).into(),
                )))
            } else {
                None
            }
        }
        Some(m) => {
            if let Some(_contents) = invert {
                None
            } else {
                Some(mini_item.set_content_match(Some(m.into())))
            }
        }
    }
}

fn contents_grep_global<
    'i,
    'region: 'i,
    P: PossiblySegmentedPath<'region, InlineLst> + Copy + Sync + Send + 'region,
>(
    mini_item: &MiniItem<'i, 'region, P>,
    matches: impl InternalIterator<Item = ContentsWithMatchRange>,
) -> Vec<MiniItem<'i, 'region, P>> {
    matches
        .map(|m| mini_item.set_content_match(Some(m.into())))
        .collect()
}

/// Mutates `items`. Requires a mutable sequence because sorting
/// in-place needs to move the slots around. And it needs to be a Vec
/// since filtering changes the size of it.
///
/// `will_use_positions` indicates whether doing costly position
/// calculations are worth it
fn run_processing_commands<
    'region: 'v + 'i,
    'v,
    'i,
    P: PossiblySegmentedPath<'region, InlineLst> + Copy + Sync + Send + 'region,
>(
    items: &'v mut Vec<MiniItem<'i, 'region, P>>,
    cmds: &[ProcessingCommand],
    now: SystemTime,
    show_files_from_future: bool,
) -> &'v [MiniItem<'i, 'region, P>] {
    probe!("run_processing_commands");
    let mut selected_items = 0..items.len();
    for cmd in cmds {
        match cmd {
            ProcessingCommand::Skip(n) => {
                let n = selected_items.len().min(*n);
                // selected_items[n..]
                selected_items.start += n;
            }
            ProcessingCommand::SkipTail(n) => {
                let n = selected_items.len() - selected_items.len().min(*n);
                // selected_items[..n]
                selected_items.end = selected_items.start + n;
            }
            ProcessingCommand::Head(n) => {
                let n = selected_items.len().min(*n);
                // selected_items[..n]
                selected_items.end = selected_items.start + n;
            }
            ProcessingCommand::Tail(n) => {
                let n = selected_items.len().saturating_sub(*n);
                // selected_items[n..]
                selected_items.start += n;
            }
            ProcessingCommand::Reverse => {
                items[selected_items.clone()].reverse()
            }
            ProcessingCommand::FilterDays(range) => {
                let new_items: Vec<MiniItem<_>> = (&items[selected_items])
                    .into_iter()
                    .filter(|item| {
                        let f = |age_days| match range {
                            IntRange::At(n) => u64::from(*n) == age_days,
                            IntRange::RangeFrom(n) => age_days >= u64::from(*n),
                            IntRange::RangeTo(n) => age_days <= u64::from(*n),
                            IntRange::RangeInclusive(from, to) => {
                                age_days >= u64::from(*from)
                                    && age_days <= u64::from(*to)
                            }
                        };
                        match item.item.age_days_at(now) {
                            Ok(age_days) => f(age_days),
                            Err(_e) => {
                                if show_files_from_future {
                                    true
                                } else {
                                    match now
                                        .age_days_at(item.mtime.system_time())
                                    {
                                        Ok(0) => f(0),
                                        _ => false,
                                    }
                                }
                            }
                        }
                    })
                    .map(Clone::clone)
                    .collect();
                *items = new_items;
                selected_items = 0..items.len();
            }
            ProcessingCommand::Filter { invert, file_types } => {
                let new_items: Vec<MiniItem<_>> = (&items[selected_items])
                    .into_iter()
                    .filter(|mini_item| {
                        invert.bitxor(
                            (mini_item.file_type_mask & file_types) != 0,
                        )
                    })
                    .map(Clone::clone)
                    .collect();
                *items = new_items;
                selected_items = 0..items.len();
            }
            ProcessingCommand::LineGrep {
                item_find_mode,
                invert_lines,
                regex,
            } => {
                let InvertAndGlobal { invert, global } =
                    item_find_mode.to_bools();
                #[allow(unused)]
                let item_find_mode = ();

                let new_items: Vec<MiniItem<_>> = if global {
                    #[allow(unused)]
                    let invert = ();

                    // Flatten-in all matches (copying `mini_item` but
                    // with separate locations)
                    (&items[selected_items])
                        .into_par_iter()
                        .flat_map(|mini_item| {
                            contents_of_mini_item("line-grep", mini_item)
                                .map(|contents| {
                                    contents_grep_global(
                                        mini_item,
                                        contents.lines_grep(
                                            &regex.0,
                                            *invert_lines,
                                        ),
                                    )
                                })
                                .unwrap_or_else(Vec::new)
                        })
                        .collect()
                } else {
                    // Keep only the first match per `mini_item`, but
                    // add location information if possible
                    (&items[selected_items])
                        .into_par_iter()
                        .filter_map(|mini_item| {
                            contents_of_mini_item("line-grep", mini_item)
                                .and_then(|contents| {
                                    contents_grep_single(
                                        if invert {
                                            Some(contents.clone())
                                        } else {
                                            None
                                        },
                                        mini_item,
                                        contents.lines_grep(
                                            &regex.0,
                                            *invert_lines,
                                        ),
                                    )
                                })
                        })
                        .collect()
                };
                *items = new_items;
                selected_items = 0..items.len();
            }
            ProcessingCommand::FileGrep {
                item_find_mode,
                regex,
            } => {
                let InvertAndGlobal { invert, global } =
                    item_find_mode.to_bools();
                #[allow(unused)]
                let item_find_mode = ();

                let new_items: Vec<MiniItem<_>> = if global {
                    #[allow(unused)]
                    let invert = ();

                    // Flatten-in all matches (copying `mini_item` but with
                    // separate locations (if `will_use_positions` is true))
                    (&items[selected_items])
                        .into_par_iter()
                        .flat_map(|mini_item| -> Vec<MiniItem<_>> {
                            contents_of_mini_item("file-grep", mini_item)
                                .map(|contents| {
                                    contents_grep_global(
                                        mini_item,
                                        contents.file_grep(&regex.0),
                                    )
                                })
                                .unwrap_or_else(Vec::new)
                        })
                        .collect()
                } else {
                    // Keep only the first match per `mini_item`, but
                    // add location information if possible and
                    // desired
                    (&items[selected_items])
                        .into_par_iter()
                        .filter_map(|mini_item| {
                            contents_of_mini_item("file-grep", mini_item)
                                .and_then(|contents| {
                                    contents_grep_single(
                                        if invert {
                                            Some(contents.clone())
                                        } else {
                                            None
                                        },
                                        mini_item,
                                        contents.file_grep(&regex.0),
                                    )
                                })
                        })
                        .collect()
                };
                *items = new_items;
                selected_items = 0..items.len();
            }
        }
    }
    &items[selected_items]
}

struct TableFromItems {
    use_color: bool,
    pos: bool,
    pw_info_cache: PwInfoCache,
    gr_info_cache: GrInfoCache,
}

impl TableFromItems {
    fn run<
        'region: 'i,
        'i,
        P: PossiblySegmentedPath<'region, InlineLst>
            + Copy
            + Sync
            + Send
            + 'region,
    >(
        &self,
        omit_this_base_path: Option<P>,
        mini_items: &[impl Borrow<MiniItem<'i, 'region, P>>],
    ) -> YatTable<7> {
        let Self {
            use_color,
            pos,
            pw_info_cache,
            gr_info_cache,
        } = self;
        let mut table = YatTable::new();
        let mut tmp = tmp_path_buffer();
        for mini_item in mini_items {
            let mini_item: &MiniItem<'i, 'region, P> = mini_item.borrow();
            let metadata = &mini_item.item.metadata;
            let mode = metadata.mode;
            let nlink = metadata.nlink;
            let size = metadata.size;
            let uid = metadata.uid;
            let gid = metadata.gid;

            let mut row = table.new_row();
            row.add_cell_fmt(format_args!("{mode}"));
            row.add_cell_fmt(format_args!("{nlink}"));
            {
                let username = pw_info_cache
                    .get_by_uid(uid)
                    .and_then(|u| u.username())
                    .unwrap_or("<unknown>");
                row.add_cell_fmt(format_args!("{username}"));
            }
            {
                let groupname = gr_info_cache
                    .get_by_gid(gid)
                    .and_then(|g| g.groupname())
                    .unwrap_or("<unknown>");
                row.add_cell_fmt(format_args!("{groupname}"));
            }
            if let Some(rdev) = metadata.device {
                row.add_cell_fmt(format_args!(
                    "{}, {}",
                    rdev.major(),
                    rdev.minor()
                ));
            } else {
                row.add_cell_fmt(format_args!("{size}"));
            }
            let t: DateTime<Local> = metadata.mtime.system_time().into();
            let (year, month, day, hour, minute) =
                (t.year(), t.month(), t.day(), t.hour(), t.minute());
            row.add_cell_fmt(format_args!(
                "{year:04}-{month:02}-{day:02} {hour:02}:{minute:02}"
            ));

            let is_broken_link = *use_color
                && metadata.mode.file_type().is_link()
                && !mini_item
                    .item
                    .link_target
                    .as_ref()
                    .map(|(_, m)| m.is_some())
                    .unwrap_or(false);
            let style = if *use_color {
                // Special color if it's a broken link
                if is_broken_link {
                    Some(
                        Style::new()
                            .bold()
                            .fg_color(Some(Color::Ansi(AnsiColor::Red)))
                            .bg_color(Some(Color::Ansi(AnsiColor::Black))),
                    )
                } else {
                    // Otherwise (not a link, or not broken) what
                    // the metadata dictates
                    metadata.style()
                }
            } else {
                None
            };

            let path_bytes = mini_item
                .path
                .psp_to_path(omit_this_base_path, &mut tmp)
                .as_os_str()
                .as_bytes();
            if let Some(style) = style {
                row.add_cell_fmt(format_args!("{style}"));
                row.amend_cell_bytes(path_bytes);
            } else {
                row.add_cell_bytes(path_bytes);
            }

            if *pos {
                if let Some(m) = mini_item.content_match.as_deref() {
                    row.amend_cell_fmt(format_args!(":{}", m.start_position()));
                }
            }

            if let Some(style) = style {
                row.amend_cell_fmt(format_args!("{style:#}"));
            }

            if let Some((target_path, target_metadata)) =
                &mini_item.item.link_target
            {
                row.amend_cell_bytes(b" -> ");

                let target_style = if *use_color {
                    // If it's a broken link, re-use the same style as the main item
                    if is_broken_link {
                        style
                    } else {
                        target_metadata.as_ref().and_then(|m| m.style())
                    }
                } else {
                    None
                };

                if let Some(target_style) = target_style {
                    row.amend_cell_fmt(format_args!("{target_style}"));
                }
                row.amend_cell_bytes(target_path.as_os_str().as_bytes());
                if let Some(target_style) = target_style {
                    row.amend_cell_fmt(format_args!("{target_style:#}"));
                }
            }
        }
        table
    }
}

#[cfg(not(miri))]
#[global_allocator]
static GLOBAL: mimalloc::MiMalloc = mimalloc::MiMalloc;

fn main() -> Result<()> {
    cpu_probe::init()?;

    let opt = Arc::new(Opt::parse());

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

    let orig_cmds = parse_processing_commands(&opt.processing_commands)?;
    let cmds = Arc::new(if opt.no_optimize {
        orig_cmds
    } else {
        let cmds = optimize_processing_commands(&orig_cmds);
        info!("original:\n{orig_cmds:?}\noptimized:\n{cmds:?}");
        cmds
    });

    let input_record_separator = if opt.z { 0 } else { b'\n' };
    let output_record_separator = if opt.zo { 0 } else { b'\n' };

    let use_color = match opt.color {
        ColorMode::Always => true,
        ColorMode::Never => false,
        ColorMode::Auto => is_a_terminal(1),
    };

    let now = SystemTime::now();

    let desired_number_of_paths_per_chunk = 1000;
    let buf_size = desired_number_of_paths_per_chunk * 100;

    let ignore_path_regex = if opt.ignore_path_regex.is_empty() {
        None
    } else {
        Some(EfficientRegex::new_either_from(&opt.ignore_path_regex))
    };

    let ignore_item_regex = if opt.ignore_item_regex.is_empty() {
        None
    } else {
        Some(EfficientRegex::new_either_from(&opt.ignore_item_regex))
    };

    let get_items = GetItems {
        ignore: GetItemsIgnore {
            ignore_path_regex,
            ignore_item_names: opt.ignore_item_name.clone(),
            ignore_item_regex,
            _phantom: PhantomData,
        },
        info: GetItemsInfo {
            long: opt.long,
            use_color,
            _phantom: PhantomData,
        },
        _phantom: PhantomData,
    };

    let shared_regions = SharedRegions::new(
        8 * 1048576,
        file_location!(),
        opt.verbose || opt.debug,
    );

    // Pack up the context to pass it to the continuation
    macro_rules! cont_values {
        () => {
            ContVals {
                opt: opt.clone(),
                cmds: cmds.clone(),
                now,
                output_record_separator,
                use_color,
                shared_regions: &shared_regions,
            }
        };
    }

    let basepaths: Vec<(GetKind, &Path)> = {
        let mut v: Vec<_> =
            opt.ls.iter().map(|p| (GetKind::Ls, &**p)).collect();
        v.extend(opt.find.iter().map(|p| (GetKind::Find, &**p)));
        v
    };

    if !opt.allow_duplicate_basepaths {
        let mut path_duplicate_counts = HashMap::new();
        for (_kind, path) in &basepaths {
            match path_duplicate_counts.entry(path) {
                std::collections::hash_map::Entry::Occupied(occupied_entry) => {
                    *occupied_entry.into_mut() += 1;
                }
                std::collections::hash_map::Entry::Vacant(vacant_entry) => {
                    vacant_entry.insert(0);
                }
            }
        }
        let duplicates: Vec<_> = path_duplicate_counts
            .iter()
            .filter_map(
                |(path, count)| if *count > 0 { Some(**path) } else { None },
            )
            .collect();
        if !duplicates.is_empty() {
            bail!(
                "these/this basepath(s) were/was given multiple times:\n  {}",
                DebugItems(&duplicates)
            )
        }
    }

    let path_in_region = |basepath: &Path| -> Result<_> {
        let mut region = shared_regions.get_region();
        Ok(region.allocate_path(basepath))
    };

    let path_segmented = |basepath: &Path| -> Result<_> {
        let mut region = shared_regions.get_region();
        SegmentedPath::new_from_path(&basepath, &mut region)
            .ok_or_else(|| anyhow!("path {basepath:?} is not valid"))
    };

    if !basepaths.is_empty() {
        if opt.dev_old_path {
            cont_get_items_from_dirs(
                cont_values!(),
                &get_items,
                basepaths,
                &path_in_region,
            )
        } else {
            cont_get_items_from_dirs(
                cont_values!(),
                &get_items,
                basepaths,
                &path_segmented,
            )
        }
    } else {
        let res = {
            probe!("get items");
            get_items.get_from_read_buf_stream(
                ParReadBufStream::from(ReadBufStream::new(
                    stdin().lock(),
                    buf_size,
                    input_record_separator,
                ))
                .par_bridge(),
                input_record_separator,
            )
        };
        main_cont(cont_values!(), None, res)
    }
}

enum GetKind {
    Ls,
    Find,
}

fn cont_get_items_from_dirs<'region, P>(
    cont_vals: ContVals<'region>,
    get_items: &GetItems<InlineLst>,
    basepaths: Vec<(GetKind, &Path)>,
    convert_path: impl Fn(&Path) -> Result<P> + Sync + Send,
) -> Result<()>
where
    P: PossiblySegmentedPath<'region, InlineLst> + Copy + Sync + Send + 'region,
{
    let ContVals {
        opt,
        cmds: _,
        now: _,
        output_record_separator: _,
        use_color: _,
        shared_regions,
    } = &cont_vals;

    let mut num_paths = 0;
    let mut basepath_to_omit = None;
    let mut paths = Bag::Empty;
    let mut errors = Bag::Empty;
    {
        probe!("get items");

        let bags: Vec<_> = basepaths
            .into_par_iter()
            .map(|(get_kind, basepath)| {
                let basepath = convert_path(basepath)?;
                Ok((
                    basepath,
                    match get_kind {
                        GetKind::Ls => get_items.ls(
                            basepath,
                            opt.include_top,
                            shared_regions,
                        ),
                        GetKind::Find => get_items.find(
                            basepath,
                            opt.include_top,
                            shared_regions,
                        ),
                    }?,
                ))
            })
            .collect::<Result<_>>()?;
        for (basepath, (pths, errs)) in bags {
            basepath_to_omit = Some(basepath);
            num_paths += 1;
            paths.push_bag(pths);
            errors.push_bag(errs);
        }
    }
    let omit_this_base_path = if opt.fullpath {
        None
    } else {
        if num_paths == 1 {
            basepath_to_omit
        } else {
            // show full paths to avoid ambiguity
            None
        }
    };
    main_cont(cont_vals, omit_this_base_path, (paths, errors))
}

struct ContVals<'region> {
    opt: Arc<Opt>,
    cmds: Arc<Vec<ProcessingCommand>>,
    now: SystemTime,
    output_record_separator: u8,
    use_color: bool,
    shared_regions: &'region SharedRegions,
}

/// Flattened Item for more performant sorting, and with additional
/// information like optional position
#[derive(Debug, PartialEq, Eq, Clone)]
struct MiniItem<
    'i,
    'region: 'i,
    P: PossiblySegmentedPath<'region, InlineLst> + Copy + Sync + Send + 'region,
> {
    mtime: SmallSystemTime,
    file_type_mask: UnixFileTypeMask,
    path: P,
    // Bummer about costly double Arc (another is inside
    // ContentsWithMatchRange) for each e.g. line match, but then
    // usage cases for content matching should have few matches thus
    // it's fine, and want to keep the size of MiniItem small for
    // purely path based processing. Not using Box since
    // `run_processing_commands` clones MiniItem multiple times (and
    // such a clone would still do refcounting, then on the
    // second-level Arc).
    content_match: Option<Arc<ContentsWithMatchRange>>,
    item: &'i Item<'region, P, InlineLst>,
}

impl<
    'i,
    'region: 'i,
    P: PossiblySegmentedPath<'region, InlineLst> + Copy + Sync + Send + 'region,
> MiniItem<'i, 'region, P>
{
    fn set_content_match(
        &self,
        content_match: Option<Arc<ContentsWithMatchRange>>,
    ) -> Self {
        let mut this = self.clone();
        this.content_match = content_match;
        this
    }
}

impl<
    'i,
    'region: 'i,
    P: PossiblySegmentedPath<'region, InlineLst> + Copy + Sync + Send + 'region,
> From<&'i Item<'region, P, InlineLst>> for MiniItem<'i, 'region, P>
{
    fn from(item: &'i Item<'region, P, InlineLst>) -> Self {
        MiniItem {
            mtime: item.mtime(),
            file_type_mask: item.metadata.file_type().as_mask(),
            path: item.path,
            item,
            content_match: None,
        }
    }
}

#[test]
fn t_sizeof_mini_item() {
    use std::mem::size_of;

    // But now using:
    assert_eq!(size_of::<SmallSystemTime>(), 12);
    assert_eq!(size_of::<UnixFileTypeMask>(), 1);
    assert_eq!(size_of::<&SegmentedPath>(), 8);
    assert_eq!(size_of::<Option<Arc<ContentsWithMatchRange>>>(), 8);
    // plus another normal reference, giving:
    assert_eq!(16 + 8 + 8 + 8, 40);

    assert_eq!(size_of::<MiniItem<&SegmentedPath>>(), 40);
    assert_eq!(size_of::<[MiniItem<&SegmentedPath>; 10]>(), 400);
}

fn main_cont<'region, P>(
    ContVals {
        opt,
        cmds,
        now,
        output_record_separator,
        use_color,
        shared_regions,
    }: ContVals<'region>,
    omit_this_base_path: Option<P>,
    (items_bag, errors): (Bag<Item<'region, P, InlineLst>>, Bag<anyhow::Error>),
) -> Result<()>
where
    P: PossiblySegmentedPath<'region, InlineLst> + Copy + Sync + Send + 'region,
{
    let mut mini_items: Vec<MiniItem<'_, 'region, P>> = {
        probe!("map_flatten_refs");
        items_bag.map_flatten_refs(MiniItem::from)
    };
    let cmp = cmp_function::<P>(opt.reverse, opt.time, opt.time_reversed);
    {
        probe!("sort_items");
        mini_items.par_sort_by(|a, b| cmp(a, b));
    }

    let filtered_items = run_processing_commands(
        &mut mini_items,
        &cmds,
        now,
        opt.show_files_from_future,
    );

    probe!("writing to stdout");
    (|| -> Result<()> {
        if !opt.long {
            print_paths(
                &opt.print_opts,
                omit_this_base_path,
                filtered_items,
                output_record_separator,
                shared_regions,
            )?
        } else {
            print_listing(
                &opt.print_opts,
                omit_this_base_path,
                filtered_items,
                output_record_separator,
                use_color,
            )?
        }
        Ok(())
    })()
    .context("writing to stdout")?;

    if !errors.is_empty() {
        let mut msgs: Vec<u8> = Vec::new();

        let errors = {
            probe!("flattening");
            errors.par_flatten(MIN_OUT_SLICE_LEN)
        };

        for error in errors {
            use std::io::Write;
            if opt.debug {
                _ = writeln!(&mut msgs, "{error:#}\n{}", error.backtrace());
            } else {
                _ = writeln!(&mut msgs, "{error:#}");
            }
        }
        let msgs: &str = std::str::from_utf8(&msgs).expect("already utf8");
        bail!("while generating the above list:\n{msgs}");
    }

    Ok(())
}

fn print_paths<
    'region: 'i,
    'i,
    P: PossiblySegmentedPath<'region, InlineLst> + Copy + Sync + Send + 'region,
    I: Borrow<MiniItem<'i, 'region, P>> + Sync,
>(
    opts: &PrintOpts,
    omit_this_base_path: Option<P>,
    selected_items: &[I],
    output_record_separator: u8,
    _regions: &'region SharedRegions,
) -> Result<()> {
    let PrintOpts {
        broken_pipe_exit_code,
        dev_single_threaded,
        pos,
        show_matches,
        show_matches_prefix,
        context,
        show_function,
    } = opts;

    use std::io::Write;

    if *dev_single_threaded {
        let mut outp = BufWriter::new(stdout().lock());
        let mut tmp = tmp_path_buffer();
        for item in selected_items {
            let mini_item: &MiniItem<P> = item.borrow();
            let path =
                mini_item.path.psp_to_path(omit_this_base_path, &mut tmp);
            outp.write_all(path.as_os_str().as_bytes())?;
            if *pos {
                if let Some(m) = mini_item.content_match.as_deref() {
                    write!(outp, ":{}", m.start_position())?;
                }
            }
            outp.write_all(&[output_record_separator])?;
        }
        outp.flush()?;
    } else {
        let buffers: Vec<Vec<u8>> = {
            probe!("fill output buffers");
            selected_items
                .par_chunks(2000)
                .map(|items| {
                    let mut alloc = Vec::with_capacity(2000 * 20);
                    let mut tmp = tmp_path_buffer();
                    for item in items {
                        let mini_item: &MiniItem<P> = item.borrow();
                        let path = mini_item.path.psp_to_path(omit_this_base_path, &mut tmp);
                        alloc.extend_from_slice(path.as_os_str().as_bytes());
                        if *pos {
                            if let Some(m) = mini_item.content_match.as_deref()
                            {
                                _ = write!(alloc, ":{}", m.start_position());
                                let need_nl;
                                if let Some(context) = context {
                                    const STYLE_CONTEXT: Style = Style::new()
                                        .fg_color(Some(Color::Ansi(AnsiColor::BrightBlue)),
                                    );
                                    const STYLE_MATCH: Style = Style::new()
                                        .bold()
                                        .fg_color(Some(Color::Ansi(AnsiColor::Red)));
                                    // HACK for Rust source code, add options?
                                    let is_function = if *show_function {
                                        Some(
                                            |s: &BStr| s.first()
                                                .map(|c| c.is_ascii_alphabetic()).unwrap_or_default()
                                                &&
                                                !starts_with_word(s, "where".as_ref())
                                        )
                                    } else {
                                        None
                                    };
                                    for (line, opt_range) in
                                        m.lines_around_match(is_function, *context, *context)
                                    {
                                        if let ContextLineKind::Match(range) = opt_range {
                                            let (a, b, c) =
                                                split3_line_range(line, range);
                                            _ = write!(
                                                alloc,
                                                "\n{}{STYLE_CONTEXT}{a}{STYLE_CONTEXT:#}\
                                                 {STYLE_MATCH}{b}{STYLE_MATCH:#}\
                                                 {STYLE_CONTEXT}{c}{STYLE_CONTEXT:#}",
                                                show_matches_prefix
                                            );
                                        } else {
                                            _ = write!(
                                                alloc,
                                                "\n{}{STYLE_CONTEXT}{}{STYLE_CONTEXT:#}",
                                                show_matches_prefix,
                                                line.as_bstr()
                                            );
                                        }
                                    }
                                    need_nl = true;
                                } else if *show_matches {
                                    for line in m.match_as_slice().split(|b| {
                                        *b == m.contents.line_terminator()
                                    }) {
                                        _ = write!(
                                            alloc,
                                            "\n{}{}",
                                            show_matches_prefix,
                                            line.as_bstr()
                                        );
                                    }
                                    need_nl = true;
                                } else {
                                    need_nl = false;
                                }
                                // Add spacer line for better
                                // visibility
                                if need_nl {
                                    // As above, don't use
                                    // output_record_separator here
                                    // which could be \0, but actual
                                    // \n, OK?
                                    alloc.push(b'\n');
                                }
                            }
                        }
                        alloc.push(output_record_separator);
                    }
                    alloc
                })
                .collect()
        };
        let mut tot_size = 0;
        let mut ioslices: Vec<_> = {
            probe!("bag to ioslices");
            buffers
                .iter()
                .map(|sl| {
                    tot_size += sl.len();
                    IoSlice::new(sl)
                })
                .collect()
        };
        probe!("write all vectored");
        let mut outp = stdout().lock();
        (|| -> std::io::Result<()> {
            write_all_vectored(&mut ioslices, tot_size, &mut outp)?;
            outp.flush()
        })()
        .broken_pipe_to_exit(*broken_pipe_exit_code)?
    }

    Ok(())
}

fn get_pw_gr_info<
    'region: 'i,
    'i,
    P: PossiblySegmentedPath<'region, InlineLst> + Copy + Sync + Send + 'region,
>(
    items: &[impl Borrow<MiniItem<'i, 'region, P>> + Sync],
) -> (PwInfoCache, GrInfoCache) {
    let mut pw_info_cache = PwInfoCache::new();
    let mut gr_info_cache = GrInfoCache::new();
    if let Some(item) = items.first() {
        let item = item.borrow();
        let (uid, gid) = (item.item.metadata.uid, item.item.metadata.gid);
        pw_info_cache.lookup_by_uid(uid);
        gr_info_cache.lookup_by_gid(gid);
        let (mut last_uid, mut last_gid) = (uid, gid);
        for item in items {
            let item: &MiniItem<_> = item.borrow();
            let (uid, gid) = (item.item.metadata.uid, item.item.metadata.gid);
            if uid != last_uid {
                pw_info_cache.lookup_by_uid(uid);
            }
            if gid != last_gid {
                gr_info_cache.lookup_by_gid(gid);
            }
            (last_uid, last_gid) = (uid, gid)
        }
    }
    (pw_info_cache, gr_info_cache)
}

fn print_listing<
    'region: 'i,
    'i,
    P: PossiblySegmentedPath<'region, InlineLst> + Copy + Sync + Send + 'region,
>(
    opts: &PrintOpts,
    omit_this_base_path: Option<P>,
    selected_items: &[impl Borrow<MiniItem<'i, 'region, P>> + Sync],
    output_record_separator: u8,
    use_color: bool,
) -> Result<()> {
    use std::io::Write;

    let table_from_items = {
        probe!("resolve pw+gr info");

        let chunk_size = 100000;
        let num_tasks = selected_items.len().div_ceil(chunk_size);
        let mut results: Vec<Mutex<Option<(PwInfoCache, GrInfoCache)>>> =
            Vec::new();
        results.resize_with(num_tasks, Default::default);
        rayon::scope(|scope| {
            let mut remainder = selected_items;
            let mut i = 0;
            while !remainder.is_empty() {
                let head;
                (head, remainder) =
                    remainder.split_at(chunk_size.min(remainder.len()));
                let result = &results[i];
                scope.spawn(move |_| {
                    let r = get_pw_gr_info(head);
                    *result.lock().expect("not locked before") = Some(r);
                });
                i += 1;
            }
        });
        let mut pw_info_cache = PwInfoCache::new();
        let mut gr_info_cache = GrInfoCache::new();
        for result in results {
            let (pw, gr) =
                result.into_inner().expect("no panic").expect("was set");
            pw_info_cache.mut_merge(pw);
            gr_info_cache.mut_merge(gr);
        }

        TableFromItems {
            use_color,
            pos: opts.pos,
            pw_info_cache,
            gr_info_cache,
        }
    };

    let subtables: Vec<YatTable<7>> = {
        probe!("subtables");
        selected_items
            .par_chunks(2000)
            .map(|items| table_from_items.run(omit_this_base_path, items))
            .collect()
    };

    let max_widths = {
        probe!("max_widths");
        let mut max_widths = Widths::default();
        for table in &subtables {
            max_widths.update_max(table.max_widths());
        }
        max_widths
    };

    let alignments = &[false, true, false, false, true, false, false];

    let output_chunks: Vec<Vec<u8>> = {
        probe!("output_chunks");
        subtables
            .into_par_iter()
            .map(|mut table| {
                table.set_max_widths(max_widths.clone());
                let mut outp = Vec::new();
                table
                    .write_out(alignments, output_record_separator, &mut outp)
                    .expect("writing to mem doesn't fail");
                outp
            })
            .collect()
    };

    {
        probe!("write out");
        let mut ioslices = Vec::new();
        let mut tot_size = 0;
        for v in &output_chunks {
            ioslices.push(IoSlice::new(v));
            tot_size += v.len();
        }
        let mut outp = stdout().lock();
        (|| -> std::io::Result<()> {
            write_all_vectored(&mut ioslices, tot_size, &mut outp)?;
            outp.flush()
        })()
        .broken_pipe_to_exit(opts.broken_pipe_exit_code)?
    }
    Ok(())
}
