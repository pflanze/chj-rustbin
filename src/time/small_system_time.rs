//! Small time stamp representations
//!
//! Alternatives:
//!
//! [ntime::Timestamp](https://docs.rs/ntime/latest/ntime/): 12 bytes
//!
//! [time::Timestamp](https://docs.rs/ntime/latest/ntime/): ?

use std::time::{Duration, SystemTime, UNIX_EPOCH};

use frugalnum::i40;

// SystemTime is (on POSIX, anyway?):

// pub(crate) struct Timespec {
//     pub tv_sec: i64,
//     pub tv_nsec: Nanoseconds,
// }

// pub struct Nanoseconds(u32 is 0..=999_999_999);

/// A representation of SystemTime that only takes up 9 instead of 16
/// bytes of storage space and can still represent all time values in
/// the relevant range (unix epoch +/- 8716 years) with the same
/// precision (nanoseconds).
// Simply nanoseconds since epoch with a smaller range would fit in 8
// bytes. But be more costly to convert? But then, comparison would be
// cheaper and the conversion is contorted anyway?
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
#[repr(packed)]
pub struct SmallSystemTime9 {
    tv_sec: i40,
    tv_nsec: u32,
}

/// A representation of SystemTime that only takes up 12 instead of 16
/// bytes of storage space and can still represent all of the same
/// values; it simply is packed (does not include filler space).
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
#[repr(packed)]
pub struct SmallSystemTime {
    tv_sec: i64,
    tv_nsec: u32,
}

#[test]
fn t_size() {
    assert_eq!(size_of::<SmallSystemTime9>(), 9);
    assert_eq!(size_of::<SmallSystemTime>(), 12);
}

#[derive(Debug, thiserror::Error)]
#[error("nano-second value out of range")]
pub struct NanoSecondsOutOfRange;

impl SmallSystemTime9 {
    /// `tv_nsec` must be in the range 0..=999_999_999
    pub fn new(
        tv_sec: i40,
        tv_nsec: u32,
    ) -> Result<Self, NanoSecondsOutOfRange> {
        if tv_nsec > 999_999_999 {
            Err(NanoSecondsOutOfRange)
        } else {
            Ok(Self { tv_sec, tv_nsec })
        }
    }

    pub fn system_time(&self) -> SystemTime {
        (*self).into()
    }
}

#[derive(Debug, thiserror::Error)]
#[error("date out of range")]
pub struct DateOutOfRangeError;

impl TryFrom<SystemTime> for SmallSystemTime9 {
    type Error = DateOutOfRangeError;

    fn try_from(value: SystemTime) -> Result<Self, Self::Error> {
        // Sadly, there's no direct access to the `Timespec.tv_sec`
        // value, so we have to reconstruct it
        match value.duration_since(SystemTime::UNIX_EPOCH) {
            Ok(d) => {
                let secs: u64 = d.as_secs();
                let secs: i64 = secs.try_into().expect(
                    "always fits since the duration was calculated from an i64 value");
                let tv_nsec = d.subsec_nanos();
                let tv_sec = i40::from_i64(secs).ok_or(DateOutOfRangeError)?;
                Ok(Self { tv_sec, tv_nsec })
            }
            Err(e) => {
                let d = e.duration();
                let secs: u64 = d.as_secs();
                let secs: i64 = secs.try_into().expect(
                    "always fits since the duration was calculated from an i64 value");
                let nanos: u32 = d.subsec_nanos();

                let (secs, tv_nsec): (i64, u32) = (
                    secs.checked_neg()
                        .expect("always fits since always coming from positive")
                        .checked_sub(1)
                        .expect(
                            "always fits since always coming from positive",
                        ),
                    1_000_000_000 - nanos,
                );
                let tv_sec = i40::from_i64(secs).ok_or(DateOutOfRangeError)?;
                Ok(Self { tv_sec, tv_nsec })
            }
        }
    }
}

impl From<SmallSystemTime9> for SystemTime {
    fn from(value: SmallSystemTime9) -> Self {
        let SmallSystemTime9 { tv_sec, tv_nsec } = value;
        let tv_sec: i64 = tv_sec.into();

        let t = if tv_sec < 0 {
            let secs: u64 = tv_sec.unsigned_abs() - 1;
            let nanos = 1_000_000_000 - tv_nsec;
            UNIX_EPOCH.checked_sub(Duration::new(secs, nanos))
        } else {
            UNIX_EPOCH.checked_add(Duration::new(tv_sec as u64, tv_nsec))
        };
        t.expect("input range is smaller thus always fits")
    }
}

impl SmallSystemTime {
    /// `tv_nsec` must be in the range 0..=999_999_999
    pub fn new(
        tv_sec: i64,
        tv_nsec: u32,
    ) -> Result<Self, NanoSecondsOutOfRange> {
        if tv_nsec > 999_999_999 {
            Err(NanoSecondsOutOfRange)
        } else {
            Ok(Self { tv_sec, tv_nsec })
        }
    }

    pub fn system_time(&self) -> SystemTime {
        (*self).into()
    }
}

impl From<SystemTime> for SmallSystemTime {
    fn from(value: SystemTime) -> Self {
        // Sadly, there's no direct access to the `Timespec.tv_sec`
        // value, so we have to reconstruct it
        match value.duration_since(SystemTime::UNIX_EPOCH) {
            Ok(d) => {
                let secs: u64 = d.as_secs();
                let tv_sec: i64 = secs.try_into().expect(
                    "always fits since the duration was calculated from an i64 value");
                let tv_nsec = d.subsec_nanos();
                Self { tv_sec, tv_nsec }
            }
            Err(e) => {
                let d = e.duration();
                let secs: u64 = d.as_secs();
                let secs: i64 = secs.try_into().expect(
                    "always fits since the duration was calculated from an i64 value");
                let nanos: u32 = d.subsec_nanos();
                let (tv_sec, tv_nsec): (i64, u32) = (
                    secs.checked_neg()
                        .expect("always fits since always coming from positive")
                        .checked_sub(1)
                        .expect(
                            "always fits since always coming from positive",
                        ),
                    1_000_000_000 - nanos,
                );
                Self { tv_sec, tv_nsec }
            }
        }
    }
}

impl From<SmallSystemTime> for SystemTime {
    fn from(value: SmallSystemTime) -> Self {
        let SmallSystemTime { tv_sec, tv_nsec } = value;

        let t = if tv_sec < 0 {
            let secs: u64 = tv_sec.unsigned_abs() - 1;
            let nanos = 1_000_000_000 - tv_nsec;
            UNIX_EPOCH.checked_sub(Duration::new(secs, nanos))
        } else {
            UNIX_EPOCH.checked_add(Duration::new(tv_sec as u64, tv_nsec))
        };
        t.expect("input range is the same thus always fits")
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn t_() -> Result<(), DateOutOfRangeError> {
        let durations = [
            // In strictly increasing order!
            Duration::new(0, 0),
            Duration::new(0, 200),
            Duration::new(0, 18912893),
            Duration::new(1, 0),
            Duration::new(1, 200),
            Duration::new(1, 18912893),
            Duration::new(2, 0),
            Duration::new(1798552193, 0),
            Duration::new(1798552193, 546546546),
        ];

        for duration in durations {
            {
                let post = UNIX_EPOCH.checked_add(duration).unwrap();
                let postsmall = SmallSystemTime9::try_from(post)?;
                let postagain = SystemTime::from(postsmall);
                assert_eq!(post, postagain);
            }

            {
                let pre = UNIX_EPOCH.checked_sub(duration).unwrap();
                let presmall = SmallSystemTime9::try_from(pre)?;
                let preagain = SystemTime::from(presmall);
                assert_eq!(pre, preagain);
            }
        }

        let ts = durations.map(|d| UNIX_EPOCH.checked_add(d).unwrap());
        assert!(ts.iter().is_sorted());
        assert!(!ts.iter().rev().is_sorted());
        {
            let ts = ts.map(|t| SmallSystemTime9::try_from(t).unwrap());
            assert!(ts.iter().is_sorted());
            assert!(!ts.iter().rev().is_sorted());
        }
        {
            let ts = ts.map(|t| SmallSystemTime::try_from(t).unwrap());
            assert!(ts.iter().is_sorted());
            assert!(!ts.iter().rev().is_sorted());
        }

        let ts = durations.map(|d| UNIX_EPOCH.checked_sub(d).unwrap());
        assert!(!ts.iter().is_sorted());
        assert!(ts.iter().rev().is_sorted());
        {
            let ts = ts.map(|t| SmallSystemTime9::try_from(t).unwrap());
            assert!(!ts.iter().is_sorted());
            assert!(ts.iter().rev().is_sorted());
        }
        {
            let ts = ts.map(|t| SmallSystemTime::try_from(t).unwrap());
            assert!(!ts.iter().is_sorted());
            assert!(ts.iter().rev().is_sorted());
        }

        Ok(())
    }
}
