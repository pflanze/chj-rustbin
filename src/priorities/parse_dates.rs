use std::{fmt::Debug, str::FromStr};

use anyhow::Result;
use chrono::{Datelike, NaiveDateTime, NaiveTime, Timelike, Weekday};

use crate::{
    T,
    parse::{
        parse_error::{
            Backing, IntoOwningBacking, ParseContext, ParseError,
            StringParseContext,
        },
        parsers::{ParseableStr, Separator},
    },
    parse_error,
    time::naive_date_time_without_year::NaiveDateTimeWithoutYear,
};

// fn is_word_char(c: char) -> bool {
//     c == '_' || c == '-' || c.is_ascii_alphanumeric()
// }

fn is_ascii_digit_char(c: char) -> bool {
    c.is_ascii_digit()
}

pub struct ParseDatOptions {
    /// If None, the time must be present in the input string
    default_time: Option<NaiveTime>,
    weekday_is_optional: bool,
    /// Separator between year, month and mday
    date_separator: Separator,
    /// Separator between hour, minute and seconds
    time_separator: Separator,
    /// Separator between date and time as well as between time and wday
    separator_between_parts: Separator,
}

enum ParseTimeWdayErrorKind {
    NoProperTime,
    NoProperWeekday,
}

// This is really the continuation of parsing the date part of a
// datetime value; it expects a separator at first. Returns (hour,
// minute, second) along weekday info and the input rest.
#[allow(clippy::type_complexity)]
fn parse_time_wday<'s, B: Backing + ?Sized>(
    s: ParseableStr<'s, B>,
    options: &ParseDatOptions,
) -> Result<
    ((u8, u8, u8), Option<(Weekday, usize)>, ParseableStr<'s, B>),
    (
        ParseTimeWdayErrorKind,
        ParseError<StringParseContext<&'s B>>,
    ),
>
where
    &'s B: Backing,
{
    let ((hour, minute, second), rest) =
        (|| -> Result<((u8, u8, u8), ParseableStr<'s, B>),
                      ParseError<StringParseContext<&'s B>>> {
            let rest = T!(s.expect_separator(&options.separator_between_parts))?;

            let (digits, rest_after_digits) = rest.take_while(is_ascii_digit_char);
            let is_separator_less = match digits.len() {
                4 | 6 => true,
                _ => false
            };
            let ((hh, mm, opt_ss), rest) = if is_separator_less {
                if options.time_separator.required {
                    // XX actually take ':' from time_separator
                    return Err(parse_error! {
                            message: format!("got {} digits where time is expected, but expecting ':' \
                                              separator between digit pairs", digits.len()),
                            context: digits.into(),
                    });
                }
                let (hh, rest) = digits.split_at(2);
                let (mm, rest) = rest.split_at(2);
                match digits.len() {
                    4 => {
                        assert!(rest.is_empty());
                        ((hh, mm, None), rest_after_digits)
                    }
                    6 => {
                        let (ss, rest) = rest.split_at(2);
                        assert!(rest.is_empty());
                        ((hh, mm, Some(ss)), rest_after_digits)
                    }
                    _ => unreachable!()
                }
            } else {
                let msg = "digit as part of time";
                let (hh, rest) = T!(rest.take_nrange_while(1, 2, is_ascii_digit_char, msg))?;
                let rest = T!(rest.expect_separator(&options.time_separator))?;
                let (mm, rest) = T!(rest.take_n_while(2, is_ascii_digit_char, msg))?;
                let rest = T!(rest.expect_separator(&options.time_separator))?;
                if let Ok((ss, rest)) = rest.take_n_while(2, is_ascii_digit_char, msg) {
                    ((hh, mm, Some(ss)), rest)
                } else {
                    ((hh, mm, None), rest)
                }
            };

            let hour = u8::from_str(hh.s).map_err(|e| parse_error! {
                message: format!("can't parse hour {:?}: {e}", hh.s),
                context: hh.into()
            })?;
            let minute = u8::from_str(mm.s).map_err(|e| parse_error! {
                message: format!("can't parse minute {:?}: {e}", mm.s),
                context: mm.into()
            })?;
            let second = if let Some(ss) = opt_ss {
                u8::from_str(ss.s).map_err(|e| parse_error! {
                    message: format!("can't parse second {:?}: {e}", ss.s),
                    context: ss.into()
                })?
            } else {
                0
            };
            Ok(((hour, minute, second), rest))
        })().map_err(|e| (ParseTimeWdayErrorKind::NoProperTime, e))?;

    let time = (hour, minute, second);

    let weekday_result =
        (|| -> Result<((Weekday, usize), ParseableStr<_>), ParseError<_>> {
            // "_Sun"
            let rest =
                T!(rest.expect_separator(&options.separator_between_parts))?;
            let (wdaystr, rest) =
                rest.take_while(|c: char| c.is_ascii_alphabetic());
            match wdaystr.len() {
                2 | 3 | 4 | 5 | 6 | 7 | 8 => (),
                _ => Err(
                    parse_error! { message: format!("no match for weekday name"),
                    context: (&wdaystr).into() },
                )?,
            }
            let wday = Weekday::from_str(wdaystr.s).map_err(
            |e| parse_error! { message: format!("unknown weekday name {:?}: {e}", wdaystr.s),
                               context: (&wdaystr).into() })?;
            Ok(((wday, wdaystr.position), rest))
        })();
    match weekday_result {
        Ok((weekday_and_position, rest)) => {
            Ok((time, Some(weekday_and_position), rest))
        }
        Err(e) => {
            if options.weekday_is_optional {
                Ok((time, None, rest))
            } else {
                Err((ParseTimeWdayErrorKind::NoProperWeekday, e))
            }
        }
    }
}

/// "09-29_205249_Sun"; does not verify weekday (just returns it)
/// because it doesn't have the year. If `weekday_is_optional` is
/// true, still parse weekday if present, but do not report match
/// failures.
#[allow(clippy::type_complexity)]
pub fn parse_dat_without_year<'s, B: Backing + Debug + ?Sized>(
    s: &ParseableStr<'s, B>,
    options: &ParseDatOptions,
) -> Result<
    (
        NaiveDateTimeWithoutYear<StringParseContext<&'s B>>,
        Option<(Weekday, usize)>,
        ParseableStr<'s, B>,
    ),
    ParseError<StringParseContext<&'s B>>,
>
where
    &'s B: Backing,
{
    let rest = s;
    let (month, rest) = T!(rest.take_nrange_while(
        1,
        2,
        is_ascii_digit_char,
        "digit as part of month number"
    ))?;
    let month = u8::from_str(month.s).map_err(|e| {
        parse_error! {
            message: format!("can't parse month {:?}: {e}", month.s),
            context: month.into()
        }
    })?;
    let rest = T!(rest.expect_separator(&options.date_separator))?;
    let (day, rest) = T!(rest.take_nrange_while(
        1,
        2,
        is_ascii_digit_char,
        "digit as part of day number"
    ))?;
    let day = u8::from_str(day.s).map_err(|e| {
        parse_error! {
            message: format!("can't parse day {:?}: {e}", day.s),
            context: day.into()
        }
    })?;

    // Try parsing the time; it is allowed to fail if
    // options.time_is_optional is true, but if time succeeds and
    // options.weekday_is_optional is false and weekday fails, then
    // the whole thing should fail, too!
    match parse_time_wday(rest.clone(), options) {
        Ok(((hour, minute, second), opt_weekday_position, rest)) => {
            let ndt_no_year = NaiveDateTimeWithoutYear {
                context: s.into(),
                month,
                day,
                hour,
                minute,
                second,
            };
            Ok((ndt_no_year, opt_weekday_position, rest))
        }
        Err((ParseTimeWdayErrorKind::NoProperTime, _e)) => {
            if let Some(dt) = options.default_time {
                let ndt_no_year = NaiveDateTimeWithoutYear {
                    context: s.into(),
                    month,
                    day,
                    hour: dt.hour() as u8,
                    minute: dt.minute() as u8,
                    second: dt.second() as u8,
                };
                Ok((ndt_no_year, None, rest))
            } else {
                Err(parse_error! {
                    message: format!("time is required but missing after {:?}",
                                     s.up_to(&rest).s),
                    context: rest.into()
                })
            }
        }
        Err((ParseTimeWdayErrorKind::NoProperWeekday, e)) => T!(Err(e)),
    }
}

// Do not implement PartialEq, as it would be ambiguous in the
// `NaiveDateTimeWithoutYear` case!
#[derive(Debug, Clone)]
pub enum NaiveDateTimeWithOrWithoutYear<C: ParseContext> {
    NaiveDateTime(NaiveDateTime),
    NaiveDateTimeWithoutYear(NaiveDateTimeWithoutYear<C>),
}

impl<'s, B: Backing + ?Sized> IntoOwningBacking<B::Owned>
    for NaiveDateTimeWithOrWithoutYear<StringParseContext<&'s B>>
where
    &'s B: Backing,
    B::Owned: Backing,
{
    type Owning = NaiveDateTimeWithOrWithoutYear<StringParseContext<B::Owned>>;

    fn into_owning_backing(self) -> Self::Owning {
        use NaiveDateTimeWithOrWithoutYear::*;
        match self {
            NaiveDateTime(v) => NaiveDateTime(v),
            NaiveDateTimeWithoutYear(ndt_noyear) => {
                NaiveDateTimeWithoutYear(ndt_noyear.into_owning_backing())
            }
        }
    }
}

impl<C: ParseContext> NaiveDateTimeWithOrWithoutYear<C> {
    pub fn into_naive_date_time(self) -> Result<NaiveDateTime, ParseError<C>> {
        match self {
            NaiveDateTimeWithOrWithoutYear::NaiveDateTime(ndt) => Ok(ndt),
            NaiveDateTimeWithOrWithoutYear::NaiveDateTimeWithoutYear(ndtwy) => {
                ndtwy.into_naive_date_time()
            }
        }
    }
}

// "2024-09-29_205249_Sun" -- XX update
#[allow(clippy::type_complexity)]
pub fn parse_dat<'s, B: Backing + Debug + ?Sized>(
    s: &ParseableStr<'s, B>,
    options: &ParseDatOptions,
) -> Result<
    (
        NaiveDateTimeWithOrWithoutYear<StringParseContext<&'s B>>,
        ParseableStr<'s, B>,
    ),
    ParseError<StringParseContext<&'s B>>,
>
where
    &'s B: Backing,
{
    match T!(s.take_n_while(
        4,
        is_ascii_digit_char,
        "digit as part of year number"
    )) {
        Ok((year, rest)) => {
            let rest = T!(rest.expect_separator(&options.date_separator))?;
            let (datetime_no_year, opt_weekday_and_position, rest) =
                T!(parse_dat_without_year(&rest, options))?;
            let datetime = datetime_no_year.with_year(
                u16::from_str(year.s)
                    .map_err(|e| {
                        parse_error! {
                            message: e.to_string(),
                            context: year.into()
                        }
                    })?
                    .into(),
            )?;
            if let Some((weekday, _weekday_position)) = opt_weekday_and_position
            {
                let date_weekday = datetime.weekday();
                if date_weekday != weekday {
                    Err(parse_error! {
                        message: format!("invalid weekday: given {weekday}, \
                                          but date is for {date_weekday}"),
                        context: s.into()
                    })?
                }
            }
            Ok((
                NaiveDateTimeWithOrWithoutYear::NaiveDateTime(datetime),
                rest,
            ))
        }
        Err(_e1) => {
            let (datetime_no_year, _opt_weekday_and_position, rest) =
                T!(parse_dat_without_year(s, options))?;
            // TODO: Pass on the weekday
            Ok((
                NaiveDateTimeWithOrWithoutYear::NaiveDateTimeWithoutYear(
                    datetime_no_year,
                ),
                rest,
            ))
        }
    }
}

// For parsing user input, to allow "2024-09-29 20:52:49 Sun" and
// similar formats (see parse_date_time_argument tests).
pub const fn flexible_parse_dat_options(
    default_time: Option<NaiveTime>,
) -> ParseDatOptions {
    ParseDatOptions {
        default_time,
        weekday_is_optional: true,
        date_separator: Separator {
            required: true,
            alternatives: &["-", "/"],
        },
        time_separator: Separator {
            required: false, // XX only if then requiring exactly 6 digits !
            alternatives: &[":"],
        },
        separator_between_parts: Separator {
            required: true,
            alternatives: &["_", " "],
        },
    }
}

// For command line arguments and the date in `OPEN{2024-11-10}` or `OPEN{11-10}`.
pub fn parse_date_time_argument<'s, B: Backing + Debug + ?Sized>(
    s: &ParseableStr<'s, B>,
    time_is_optional: bool,
) -> Result<
    NaiveDateTimeWithOrWithoutYear<StringParseContext<&'s B>>,
    ParseError<StringParseContext<&'s B>>,
>
where
    &'s B: Backing,
{
    let (ndt, rest) = parse_dat(
        s,
        &flexible_parse_dat_options(if time_is_optional {
            Some(NaiveTime::from_hms_opt(12, 0, 0).unwrap())
        } else {
            None
        }),
    )?;
    let rest = rest.trim_start();
    if rest.is_empty() {
        Ok(ndt)
    } else {
        let ndt_string = s.up_to(&rest).trim_end();
        Err(parse_error! {
            message: format!("garbage after datetime string {:?}", ndt_string.s),
            context: rest.into()
        })
    }
}

pub const fn parse_path_parse_dat_options(
    weekday_is_optional: bool,
) -> ParseDatOptions {
    ParseDatOptions {
        default_time: None,
        weekday_is_optional,
        date_separator: Separator {
            required: true,
            alternatives: &["-"],
        },
        time_separator: Separator {
            required: false,
            alternatives: &[],
        },
        separator_between_parts: Separator {
            required: true,
            alternatives: &["_"],
        },
    }
}

// It's actually OK to compare NaiveDateTimeWithoutYear given
// tests where we compare to other without-year values and only
// want to know if the parsing step was correct.
fn naivedatetimewithoutyear_partial_eq<C: ParseContext>(
    a: &NaiveDateTimeWithoutYear<C>,
    b: &NaiveDateTimeWithoutYear<C>,
) -> bool {
    macro_rules! cmp {
            { $field_name:tt } => {
                a.$field_name == b.$field_name
            }
        }
    cmp!(context)
        && cmp!(month)
        && cmp!(day)
        && cmp!(hour)
        && cmp!(minute)
        && cmp!(second)
}

/// An implementation that may not make sense in general (like for a
/// naive date without year, who says we are comparing the same
/// year?), or that may panic for uncomparable items, like comparing a
/// `NaiveDateTimeWithOrWithoutYear` without year with one with year
pub trait WaryPartialEq {
    fn wary_partial_eq(&self, other: &Self) -> bool;
}

impl<C: ParseContext> WaryPartialEq for NaiveDateTimeWithoutYear<C> {
    fn wary_partial_eq(&self, other: &Self) -> bool {
        naivedatetimewithoutyear_partial_eq(self, other)
    }
}

impl<C: ParseContext> WaryPartialEq for NaiveDateTimeWithOrWithoutYear<C> {
    fn wary_partial_eq(&self, other: &Self) -> bool {
        match self {
                NaiveDateTimeWithOrWithoutYear::NaiveDateTime(ndt1) => match other {
                    NaiveDateTimeWithOrWithoutYear::NaiveDateTime(ndt2) => ndt1 == ndt2,
                    NaiveDateTimeWithOrWithoutYear::NaiveDateTimeWithoutYear(_) => panic!("can't compare")
                },
                NaiveDateTimeWithOrWithoutYear::NaiveDateTimeWithoutYear(d) => match other {
                    NaiveDateTimeWithOrWithoutYear::NaiveDateTime(_) => panic!("can't compare"),
                    NaiveDateTimeWithOrWithoutYear::NaiveDateTimeWithoutYear(d2) =>
                        naivedatetimewithoutyear_partial_eq(d, d2)
                }
            }
    }
}

#[cfg(test)]
mod tests {
    use std::cell::RefCell;

    use super::*;
    use chrono::NaiveDate;

    // Only implement PartialEq for the tests--don't want it in normal
    // code to prevent accidental comparisons with the year
    // potentially missing.

    impl<C: ParseContext> PartialEq for NaiveDateTimeWithOrWithoutYear<C> {
        fn eq(&self, other: &Self) -> bool {
            self.wary_partial_eq(other)
        }
    }
    #[test]
    fn t_parse_date_time_argument() {
        // Hack for `backing`, to avoid having to use ugly macros like
        // in parsers.rs...
        let backing = RefCell::new(String::new());

        let ok: Result<
            NaiveDateTimeWithOrWithoutYear<StringParseContext<String>>,
            _,
        > = Ok(NaiveDateTimeWithOrWithoutYear::NaiveDateTime(
            NaiveDateTime::new(
                NaiveDate::from_ymd_opt(2024, 9, 29).unwrap(),
                NaiveTime::from_hms_opt(20, 52, 49).unwrap(),
            ),
        ));
        fn _t<'t>(
            backing: &'t String,
            s: &'t str,
        ) -> Result<
            NaiveDateTimeWithOrWithoutYear<StringParseContext<&'t String>>,
            ParseError<StringParseContext<&'t String>>,
        > {
            parse_date_time_argument(
                &ParseableStr {
                    backing,
                    position: 0,
                    s,
                },
                false,
            )
        }
        let t = |s| {
            let backing = backing.borrow();
            _t(&*backing, s)
                .map(|v| v.into_owning_backing())
                .map_err(|v| v.into_owning_backing())
        };

        // hack: fill in backing so that `t` uses it.
        let te = |s| {
            {
                let mut backing = backing.borrow_mut();
                backing.clear();
                backing.push_str(s);
            }
            t(s).unwrap_err().to_string_showing_location(false)
        };
        assert_eq!(t("2024-09-29_205249_Sun"), ok);
        assert_eq!(t("2024-09-29 20:52:49 Sun"), ok);
        assert_eq!(
            te("2024-09-29 20:52:49 Mon"),
            "invalid weekday: given Mon, but date is for Sun at \"2024-09-29 20:52:49 Mon\""
        );
        assert_eq!(t("2024/09/29 20:52:49 Sun"), ok);
        assert_eq!(t("2024/09/29 20:52:49"), ok);
        assert_eq!(
            te("2024/09/29 20:52:49 foo"),
            "garbage after datetime string \"2024/09/29 20:52:49\" at \"foo\""
        );
        assert_eq!(
            te("2024-09-29_205249_Mon"),
            "invalid weekday: given Mon, but date is for Sun at \"2024-09-29_205249_Mon\""
        );
        assert_eq!(t("2024-09-29_205249 Sun"), ok);
        assert_eq!(t("2024-09-29_205249 Sun   "), ok);
        assert_eq!(t("2024-09-29_205249 Sunday   "), ok);
        assert_eq!(t("2024-09-29_20:52:49 Sun   "), ok);
        assert_eq!(
            te("2024-09-29_2052:49 Sun   "),
            "garbage after datetime string \"2024-09-29_2052\" at \":49 Sun   \""
        );
        assert_eq!(t("2024-09-29_20:5249 Sun   "), ok);
        // allow this?:
        assert_eq!(
            te("2024-09-29_205249  Sun   "),
            "garbage after datetime string \"2024-09-29_205249\" at \"Sun   \""
        );
        assert_eq!(
            te("2024-09-29_205249 Sund"),
            "garbage after datetime string \"2024-09-29_205249\" at \"Sund\""
        );
        assert_eq!(
            te("2024-09-29_205249 Sun Sun"),
            "garbage after datetime string \"2024-09-29_205249 Sun\" at \"Sun\""
        );
        assert_eq!(
            te("2024/09/29"),
            "time is required but missing after \"09/29\" at end of input"
        );
        assert_eq!(
            te("2024/09/29 foo"),
            "time is required but missing after \"09/29\" at \" foo\""
        );

        let ok2: Result<
            NaiveDateTimeWithOrWithoutYear<StringParseContext<String>>,
            _,
        > = Ok(NaiveDateTimeWithOrWithoutYear::NaiveDateTime(
            NaiveDateTime::new(
                NaiveDate::from_ymd_opt(2024, 9, 29).unwrap(),
                NaiveTime::from_hms_opt(12, 0, 0).unwrap(),
            ),
        ));
        // This t is with value `true`
        fn t_<'t>(
            backing: &'t String,
            s: &'t str,
        ) -> Result<
            NaiveDateTimeWithOrWithoutYear<StringParseContext<&'t String>>,
            ParseError<StringParseContext<&'t String>>,
        > {
            parse_date_time_argument(
                &ParseableStr {
                    backing,
                    position: 0,
                    s,
                },
                true,
            )
        }
        let t = |s| {
            t_(&*backing.borrow(), s)
                .map(|v| v.into_owning_backing())
                .map_err(|v| v.into_owning_backing())
        };
        let te = |s| t(s).unwrap_err().to_string_showing_location(false);
        assert_eq!(t("2024/09/29"), ok2);
        assert_eq!(t("2024/09/29 20:52:49 Sun"), ok);
        assert_eq!(
            te("2024/09/29 foo"),
            "garbage after datetime string \"2024/09/29\" at \"foo\""
        );
    }
}
