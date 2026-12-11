use std::ops::Range;

use anyhow::{anyhow, bail, Result};

pub fn is_all(s: &str, pred: impl Fn(char) -> bool) -> bool {
    s.chars().all(pred)
}

pub fn is_all_white(s: &str) -> bool {
    is_all(s, |c| c.is_ascii_whitespace())
}

// pub fn is_all_alphanum(s: &str) -> bool {
//     is_all(s, |c| c.is_alphanumeric())
// }

pub fn key_val(s: &str) -> Option<(&str, &str)> {
    let i = s.find(':')?;
    Some((&s[0..i], &s[i + 1..]))
}

pub fn first_rest(s: &str) -> Option<(char, &str)> {
    let c = s.chars().next()?;
    Some((c, &s[c.len_utf8()..]))
}

pub fn drop_white(s: &str) -> &str {
    // s.chars().skip_while(|c| c.is_ascii_whitespace())  but now ?  lol
    let mut p = s;
    while let Some((c, r)) = first_rest(p) {
        if !c.is_ascii_whitespace() {
            return p;
        }
        p = r;
    }
    p
}

/// drop whitespace from the end
pub fn drop_white_end(s: &str) -> &str {
    for (i, b) in s.bytes().rev().enumerate() {
        if !(b as char).is_ascii_whitespace() {
            return &s[0..s.len() - i];
        }
    }
    ""
}

pub fn after_white(s: &str) -> Option<&str> {
    let s2 = drop_white(s);
    if std::ptr::eq(s, s2) {
        None
    } else {
        Some(s2)
    }
}

pub fn cleanwhite(s: &str) -> &str {
    // I forgot the std function, there was one, right? Just:
    drop_white(drop_white_end(s))
}

pub fn take_while(s: &str, pred: impl Fn(char) -> bool) -> (&str, &str) {
    for (i, c) in s.char_indices() {
        if !pred(c) {
            return (&s[0..i], &s[i..]);
        }
    }
    (s, "")
}

pub fn parse_hex_digit(c: char) -> Result<u32> {
    let n = c as u32;
    if (n >= '0' as u32) && (n <= '9' as u32) {
        Ok(n - ('0' as u32))
    } else if (n >= 'a' as u32) && (n <= 'f' as u32) {
        Ok(n - ('a' as u32) + 10)
    } else if (n >= 'A' as u32) && (n <= 'F' as u32) {
        Ok(n - ('A' as u32) + 10)
    } else {
        bail!("invalid hex digit {c:?}")
    }
}

pub fn next_hex_digit<I>(cs: &mut I) -> Result<u32>
where
    I: Iterator<Item = char>,
{
    parse_hex_digit(cs.next().ok_or_else(|| anyhow!("hex string too short"))?)
}

pub fn parse_hex<const N: usize>(s: &str) -> Result<[u8; N]> {
    let mut r = [0; N];
    let mut cs = s.chars();
    for rref in &mut r {
        let a = next_hex_digit(&mut cs)?;
        let b = next_hex_digit(&mut cs)?;
        *rref = (a * 16 + b) as u8;
    }
    Ok(r)
}

pub fn char_is_white(c: char) -> bool {
    c.is_ascii_whitespace()
}

pub fn drop_n(s: &str, n: usize, f: impl Fn(char) -> bool) -> Result<&str> {
    let mut p = s;
    let mut i = 0;
    while i < n {
        if let Some((c, r)) = first_rest(p) {
            if !f(c) {
                bail!(
                    "drop_n: non-matching character after {i} \
                       instead of {n} characters"
                )
            }
            p = r;
        } else {
            bail!("drop_n: end of string after {i} instead of {n} characters")
        }
        i += 1;
    }
    Ok(&s[n..])
}

pub fn parse_byte_multiplier(s: &str) -> Result<u64> {
    if s == "B" {
        Ok(1)
    } else if s == "KiB" {
        Ok(1024)
    } else if s == "MiB" {
        Ok(1024 * 1024)
    } else if s == "GiB" {
        Ok(1024 * 1024 * 1024)
    } else if s == "TiB" {
        Ok(1024 * 1024 * 1024 * 1024)
    } else if s == "PiB" {
        Ok(1024 * 1024 * 1024 * 1024 * 1024)
    } else {
        bail!("unknown multiplier {s:?}")
    }
}

/// Find a needle that is surrounded by either the start or end of the
/// haystack, or non-word characters if so requested. (The wording of
/// the `require_boundary_*` parameters matches the situation when
/// `needle` starts and ends with a word character itself, but that is
/// not checked.)
///
/// Needle must not be empty, or None is returned.
pub fn find_word<'s>(
    haystack: &'s str,
    require_boundary_left: bool,
    needle: &str,
    require_boundary_right: bool,
) -> Option<Range<usize>> {
    if needle.is_empty() {
        return None;
    }

    let mut start = 0;
    loop {
        if let Some(substart) = haystack[start..].find(needle) {
            start += substart;
            let left_is_ok = if require_boundary_left {
                if let Some(c) = haystack[0..start].chars().rev().next() {
                    !c.is_alphanumeric()
                } else {
                    true
                }
            } else {
                true
            };
            let end = start + needle.len();
            let mut post = haystack[end..].char_indices();
            let first_post = post.next();
            let right_is_ok = if require_boundary_right {
                if let Some((_, c)) = first_post {
                    !c.is_alphanumeric()
                } else {
                    true
                }
            } else {
                true
            };
            if left_is_ok && right_is_ok {
                return Some(start..end);
            }

            if let Some((i, _)) = post.next() {
                start += i;
            } else {
                // reached EOF after the needle
                return None;
            }
        } else {
            return None;
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn t_drop_white() {
        fn t(inp: &str, outp: &str) {
            assert_eq!(drop_white(inp), outp)
        }
        t("foo", "foo");
        t("  foo", "foo");
        t("foo  ", "foo  ");
        t(" foo  ", "foo  ");
        t(" f oo  ", "f oo  ");
        t("  ", "");
    }

    #[test]
    fn t_drop_white_end() {
        fn t(inp: &str, outp: &str) {
            assert_eq!(drop_white_end(inp), outp)
        }
        t("foo", "foo");
        t("  foo", "  foo");
        t("foo  ", "foo");
        t(" foo  ", " foo");
        t(" f oo  ", " f oo");
        t("  ", "");
    }

    #[test]
    fn t_cleanwhite() {
        fn t(inp: &str, outp: &str) {
            assert_eq!(cleanwhite(inp), outp)
        }
        t("foo", "foo");
        t("  foo", "foo");
        t("foo  ", "foo");
        t(" foo  ", "foo");
        t(" f oo  ", "f oo");
        t("  ", "");
    }

    #[test]
    fn t_take_while() {
        let t = take_while;
        let not_f = |c: char| -> bool { c != 'f' };
        assert_eq!(t("", not_f), ("", ""));
        assert_eq!(t("ab", not_f), ("ab", ""));
        assert_eq!(t("abf", not_f), ("ab", "f"));
        assert_eq!(t("abfg", not_f), ("ab", "fg"));
        assert_eq!(t("äbfg", not_f), ("äb", "fg"));
    }

    #[test]
    fn t_parse_hex() {
        assert_eq!(parse_hex("").unwrap(), []);
        assert_eq!(parse_hex("abcd").unwrap(), [0xab, 0xcd]);
        assert_eq!(parse_hex("abcd0f").unwrap(), [0xab, 0xcd, 0x0f]);
        // XX: is this a bug?:
        assert_eq!(parse_hex::<2>("abcd0f").unwrap(), [0xab, 0xcd]);
        assert_eq!(
            parse_hex::<2>("bcd").err().unwrap().to_string(),
            "hex string too short"
        );
    }

    #[test]
    fn t_find_word() {
        let t = find_word;
        assert_eq!(t(" 2024", true, "2024", true), Some(1..5));
        assert_eq!(t(" 2024", false, "2024", false), Some(1..5));
        assert_eq!(t(" 2024", false, "20", false), Some(1..3));
        assert_eq!(t(" 2024", true, "20", false), Some(1..3));
        assert_eq!(t(" 2024", false, "20", true), None);

        assert_eq!(t(" 2024 2320", false, "20", false), Some(1..3));
        assert_eq!(t(" 2024 2320", false, "20", true), Some(8..10));
        assert_eq!(t(" 2024 2320", true, "20", true), None);

        assert_eq!(t(" 2024 2320", true, "33", true), None);
        assert_eq!(t(" 2024 2320", true, "", true), None);
        assert_eq!(t("", true, "", true), None);
        assert_eq!(t("", true, "33", true), None);
    }
}
