use std::{env::home_dir, path::PathBuf};

use anyhow::{Result, anyhow};
use chj_rustbin::{gen_calendar::holidays::Holidays, mystring::MyString23};
use chrono::{Datelike, Local, NaiveDate, Weekday};
use cj_path_util::path_util::AppendToPath;
use clap::Parser;
use itertools::Itertools;

pub const DAYS_SHORT: [&str; 7] = ["Mo", "Di", "Mi", "Do", "Fr", "Sa", "So"];

#[derive(clap::Parser, Debug)]
#[clap(next_line_help = true)]
#[clap(name = "intersection from chj-rustbin")]
struct Args {
    /// How many days to print
    #[clap(default_value = "61")]
    num_days: usize,

    /// The first day to print (default: today)
    start: Option<NaiveDate>,
}

fn main() -> Result<()> {
    let Args { start, num_days } = Args::parse();

    let home = home_dir().ok_or_else(|| anyhow!("cannot get home dir"))?;

    let holidays_paths: &[(PathBuf, &dyn Fn(&str) -> MyString23)] = &[
        // path, conversion
        ((&home).append(".holidays.tsv"), &|s: &str| s.into()),
        ((&home).append(".festivaldays.tsv"), &|s: &str| {
            format!("({s})").into()
        }),
    ];

    let holidayss: Vec<_> = holidays_paths
        .iter()
        .map(|(path, conversion)| Holidays::read_file(path, conversion))
        .collect::<Result<_>>()?;

    let holidays = holidayss
        .into_iter()
        .reduce(|a, b| a.merge(b))
        .ok_or_else(|| anyhow!("have no hollidays files"))?;
    // dbg!(&holidays);

    let hr = "========================================================================";

    let mut t = start.unwrap_or_else(|| Local::now().date_naive());

    for _ in 1..num_days {
        let wday = t.weekday();
        if wday == Weekday::Mon {
            println!("{hr}");
        }

        let iso_week = t.iso_week();
        let week = iso_week.week();

        let holiday_str = if let Some(items) = holidays.get(&t) {
            let s = items.iter().join(", ");
            format!("  {s}")
        } else {
            "".into()
        };

        let wdays = DAYS_SHORT;
        let wday_str = wdays[wday as usize];
        let mday = t.day();
        let mon = t.month();
        let year = t.year();

        println!("{wday_str} {mday:2}.{mon}.{year}-W{week}{holiday_str}\n");

        t = t
            .succ_opt()
            .ok_or_else(|| anyhow!("no successor for {t}"))?;
    }

    Ok(())
}
