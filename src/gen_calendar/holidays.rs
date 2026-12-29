use std::{collections::HashMap, fs::read_to_string, path::Path, sync::Arc};

use anyhow::{Context, Result, anyhow, bail};
use chrono::{Datelike, NaiveDate};

use crate::{
    mystring::MyString23,
    text::parseutil::find_word,
    util::{display_vec::DebugItems, hashmap::hashmap_union_add},
};

pub const DAYS_LONG: [[&str; 2]; 7] = [
    ["Montag", "Monday"],
    ["Dienstag", "Tuesday"],
    ["Mittwoch", "Wednesday"],
    ["Donnerstag", "Thursday"],
    ["Freitag", "Friday"],
    ["Samstag", "Saturday"],
    ["Sonntag", "Sunday"],
];

pub const MONTHS: [[&str; 2]; 12] = [
    ["Januar", "January"],
    ["Februar", "February"],
    ["März", "March"],
    ["April", "April"],
    ["Mai", "May"],
    ["Juni", "June"],
    ["Juli", "July"],
    ["August", "August"],
    ["September", "September"],
    ["Oktober", "October"],
    ["November", "November"],
    ["Dezember", "December"],
];

/// Translate date to use English words
fn translate_date(mut s: String) -> String {
    for [de, en] in DAYS_LONG {
        s = s.replace(de, en);
    }
    for [de, en] in MONTHS {
        s = s.replace(de, en);
    }
    s
}

#[derive(Debug, Clone, Default)]
pub struct Holidays {
    /// to holiday name
    h: Arc<HashMap<NaiveDate, Vec<MyString23>>>,
}

impl Holidays {
    pub fn read_file(
        path: &Path,
        convert: impl Fn(&str) -> MyString23,
    ) -> Result<Self> {
        let contents = read_to_string(path)?;

        let mut h: HashMap<NaiveDate, Vec<MyString23>> = HashMap::new();

        for (lineno, line) in contents.split_terminator('\n').enumerate() {
            (|| -> Result<()> {
                let trimmed = line.trim();
                if trimmed.is_empty() || trimmed.starts_with('#') {
                    return Ok(());
                }

                let v: Vec<_> = trimmed.split('\t').map(|s| s.trim()).collect();
                match v.as_slice() {
                    [holiday_name, date, week] => {
                        let week: u8 = week.parse().with_context(|| {
                            anyhow!("parsing week {week:?}")
                        })?;

                        let date_en = translate_date((*date).to_owned());
                        // Parsing "Monday 1 January 2024"
                        let date_t =
                            NaiveDate::parse_from_str(&date_en, "%A %d %B %Y")
                                .with_context(|| {
                                    anyhow!("parsing date {date_en:?}")
                                })?;

                        // Strip stupid year from holiday name:
                        let holiday_name = if let Some(range) = find_word(
                            holiday_name,
                            true,
                            &date_t.year().to_string(),
                            true,
                        ) {
                            &holiday_name[0..range.start]
                        } else {
                            // give error?
                            holiday_name
                        }
                        .trim();

                        let expected_week = date_t.iso_week().week();
                        if u32::from(week) != expected_week {
                            bail!(
                                "holiday with invalid week given: {week} \
                                 instead of {expected_week} for {date_t}"
                            )
                        }

                        let val = convert(holiday_name);
                        match h.entry(date_t) {
                            std::collections::hash_map::Entry::Occupied(
                                occupied_entry,
                            ) => {
                                occupied_entry.into_mut().push(val);
                            }
                            std::collections::hash_map::Entry::Vacant(
                                vacant_entry,
                            ) => {
                                vacant_entry.insert(vec![val]);
                            }
                        }
                    }
                    _ => bail!("expected 3 fields, got: {}", DebugItems(&v)),
                }

                Ok(())
            })()
            .with_context(|| {
                anyhow!("parsing holiday at {}:{}", path.display(), lineno + 1)
            })?;
        }

        Ok(Self { h: Arc::new(h) })
    }

    pub fn merge(self, other: Self) -> Self {
        let Self { h: a } = self;
        let Self { h: b } = other;
        Self {
            h: hashmap_union_add(a, b),
        }
    }

    /// If returning Some, always has items in the slice.
    pub fn get(&self, day: &NaiveDate) -> Option<&[MyString23]> {
        self.h.get(day).map(|v| v.as_slice())
    }
}
