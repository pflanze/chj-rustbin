use std::{
    ffi::OsString,
    io::{Write, stdout},
    marker::PhantomData,
    num::NonZeroUsize,
    path::{Path, PathBuf},
};

use anyhow::{Context, Result, anyhow, bail};
use chj_rustbin::{
    efficient_regex::EfficientRegex,
    file_location,
    lst::{
        get_items::{GetItems, GetItemsIgnore, GetItemsInfo, Item},
        segmented_path::{SegmentedPath, tmp_path_buffer},
    },
    parse::parsers::ParseableStr,
    priorities::parse_dates::{
        ParseDatOptions, parse_dat, parse_path_parse_dat_options,
    },
    shared_regions::{NonCollecting, SharedRegion, SharedRegions},
    util::display_vec::DisplayItems,
};
use chrono::NaiveDateTime;
use clap_with_warnings::clap_with_warnings;
use editdistancek::edit_distance_bounded;
use rayon::{
    iter::{IntoParallelIterator, ParallelIterator},
    slice::ParallelSliceMut,
};
use regex::Regex;
use saturate::SaturatingInto;

#[cfg(not(miri))]
#[global_allocator]
static GLOBAL: mimalloc::MiMalloc = mimalloc::MiMalloc;

#[clap_with_warnings]
#[derive(clap::Parser, Debug)]
#[clap(next_line_help = true)]
/// Find the existing path(s) below a base directory that matches (a)
/// given path(s) most closely by edit distance
struct Opts {
    #[clap(short, long)]
    verbose: bool,
    #[clap(long)]
    debug: bool,

    /// Base directory path
    #[clap(short, long, default_value = ".")]
    base: PathBuf,

    /// Show that many of the top paths (by default, only the
    /// alphabetically first path of the smallest edit distance is
    /// shown)
    #[clap(short, long, default_value = "1")]
    n: NonZeroUsize,

    /// Show the score for each path, too
    #[clap(short, long)]
    show_score: bool,

    /// If no path exist with an edit distance <= k from a given path
    /// argument, by default an error is reported; with this option,
    /// instead no output is shown for such paths.
    #[clap(short, long)]
    allow_missing: bool,

    /// The maximum edit distance to consider before reporting an
    /// error instead. The higher the value the costlier.
    #[clap(short, long, default_value = "25")]
    k: usize,

    /// Try to match dates in the format `2027-01-01_135752_Fri` at
    /// the beginning of file names, with the given number subtracted
    /// from the edit distance value
    #[clap(short, long)]
    date_match: Option<usize>,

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

    paths: Vec<PathBuf>,
}

fn path_to_segmented<'g>(
    path: &Path,
    region: &mut SharedRegion<'g, NonCollecting>,
) -> Result<&'g SegmentedPath<'g>> {
    SegmentedPath::new_from_path(path, region)
        .ok_or_else(|| anyhow!("path {path:?} is not valid"))
}

fn parse_dat_from_spath<'t>(
    spath: &'t SegmentedPath<'t>,
    parse_dat_options: &ParseDatOptions,
) -> Option<NaiveDateTime> {
    let file_name = spath.orig_name();
    let s = file_name.to_str()?;
    let ps = ParseableStr::new(s);
    let (dat, _rest) = parse_dat(&ps, parse_dat_options).ok()?;
    dat.into_naive_date_time().ok()
}

#[derive(Debug)]
struct ScoredPath<'g> {
    score: isize,
    spath: &'g SegmentedPath<'g>,
}

/// Convert `path` to the actually existing path that fits best
///
/// `k` is the max edit distance above which a path is ignored
fn scored_paths_in<'g>(
    found_items: &[Item<'g, &'g SegmentedPath<'g>, Inline>],
    path_to_resolve: &'g SegmentedPath<'g>,
    k: usize,
    date_match: &Option<(NaiveDateTime, isize, &ParseDatOptions)>,
) -> Vec<ScoredPath<'g>> {
    // Convert path back, to canonicalize (clean it up the same way)
    let mut buf = tmp_path_buffer();
    let path_to_resolve = path_to_resolve.to_path(&mut buf);

    let mut scored_paths: Vec<ScoredPath> = found_items
        .into_par_iter()
        .filter_map(|item| -> Option<_> {
            let mut buf = tmp_path_buffer();

            let spath = item.path;
            let (sub_score, is_dat_match) = 'score: {
                if let Some((expected_dat, sub_score, parse_dat_options)) =
                    date_match
                {
                    if let Some(dat) =
                        parse_dat_from_spath(spath, parse_dat_options)
                    {
                        if dat == *expected_dat {
                            break 'score (*sub_score, true);
                        }
                    }
                }
                (0, false)
            };

            let path: &Path = spath.to_path(&mut buf);
            let score: isize = match edit_distance_bounded(
                path.as_os_str().as_encoded_bytes(),
                path_to_resolve.as_os_str().as_encoded_bytes(),
                k,
            ) {
                Some(score) => score.saturating_into(),
                None => {
                    if is_dat_match {
                        k.saturating_add(1).saturating_into()
                    } else {
                        return None;
                    }
                }
            };
            let score = score.saturating_sub(sub_score);

            Some(ScoredPath { score, spath })
        })
        .collect();

    scored_paths.par_sort_by(|a, b| {
        a.score.cmp(&b.score).then_with(|| a.spath.cmp(b.spath))
    });

    scored_paths
}

#[derive(Debug, Clone, Copy)]
struct Inline;

fn main() -> Result<()> {
    let opts = Opts::parse();
    let eol = b"\n";

    if opts.paths.is_empty() {
        return Ok(());
    }

    let ignore_path_regex = if opts.ignore_path_regex.is_empty() {
        None
    } else {
        Some(EfficientRegex::new_either_from(&opts.ignore_path_regex))
    };

    let ignore_item_regex = if opts.ignore_item_regex.is_empty() {
        None
    } else {
        Some(EfficientRegex::new_either_from(&opts.ignore_item_regex))
    };

    // Get all paths below current working directory

    let get_items = GetItems::<Inline> {
        ignore: GetItemsIgnore {
            ignore_path_regex,
            ignore_item_names: opts.ignore_item_name.clone(),
            ignore_item_regex,
            _phantom: PhantomData,
        },
        info: GetItemsInfo {
            long: false,
            use_color: false,
            _phantom: PhantomData,
        },
        _phantom: PhantomData,
    };

    let shared_regions = SharedRegions::new(
        8 * 1048576,
        file_location!(),
        opts.verbose || opts.debug,
    );

    let mut region = shared_regions.get_region();
    let base_path = path_to_segmented(&opts.base, &mut region)?;

    let (all_paths, all_errors) =
        get_items.find(base_path, false, &shared_regions)?;
    let all_errors = all_errors.par_flatten(500000);
    if !all_errors.is_empty() {
        bail!("errors collecting paths:\n  {}", DisplayItems(&all_errors));
    }

    let all_paths = all_paths.par_flatten(500000);

    let parse_dat_options = parse_path_parse_dat_options(true);

    let scored_pathss: Vec<_> = opts
        .paths
        .into_par_iter()
        .map(|path| -> Result<_> {
            if !path.is_relative() {
                bail!("path is not relative: {path:?}")
            }

            let mut region = shared_regions.get_region();
            let spath = path_to_segmented(&path, &mut region)?;

            let date_match: Option<(NaiveDateTime, isize, &ParseDatOptions)> =
                if let Some(score) = opts.date_match {
                    if let Some(dat) =
                        parse_dat_from_spath(&spath, &parse_dat_options)
                    {
                        Some((dat, score.saturating_into(), &parse_dat_options))
                    } else {
                        None
                    }
                } else {
                    None
                };

            let scored_paths =
                scored_paths_in(&all_paths, spath, opts.k, &date_match);
            if !opts.allow_missing {
                if scored_paths.is_empty() {
                    bail!("no match for path {path:?}")
                }
            }
            Ok(scored_paths)
        })
        .collect::<Vec<_>>();

    let scored_pathss: Vec<_> =
        scored_pathss.into_iter().collect::<Result<_>>()?;

    (|| -> Result<()> {
        let n: usize = opts.n.into();
        let mut buf = tmp_path_buffer();
        let mut out = stdout().lock();

        for scored_paths in &scored_pathss {
            for ScoredPath { score, spath } in
                &scored_paths[0..n.min(scored_paths.len())]
            {
                if opts.show_score {
                    write!(out, "{score}\t")?;
                }
                out.write_all(
                    spath.to_path(&mut buf).as_os_str().as_encoded_bytes(),
                )?;
                out.write_all(eol)?
            }
        }
        Ok(())
    })()
    .context("writing to stdout")
}
