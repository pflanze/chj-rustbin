/// Yet another small string implementation, with more optimized space
/// than KString offers, and flexible inline sizes.
// ~Just for fun.
use std::{
    borrow::Borrow,
    cell::Cell,
    convert::Infallible,
    fmt::{Debug, Display},
    hash::Hash,
    mem::{ManuallyDrop, transmute},
    num::NonZeroU8,
    ops::Deref,
    path::Path,
    str::FromStr,
    sync::Arc,
};

/// The counters wrap around
#[derive(Debug, Clone, Copy)]
pub struct Stats {
    /// Number of MyString creations that put the string inline
    pub immediate_count: u32,
    /// Number of MyString creations that put the string into an Arc<str>
    pub alloc_count: u32,
}

thread_local! {
    static STATS: Cell<Stats> = Stats { immediate_count: 0, alloc_count: 0 }.into();
}

pub fn get_stats() -> Stats {
    STATS.get()
}

const DISCRIMINATOR_BOXED: NonZeroU8 = unsafe {
    // Safe since 255 is not zero
    NonZeroU8::new_unchecked(255)
};

// Need the union for pointer provenance (Miri complains
// otherwise). It needs to be packed or the storage for MAX_INLINE==23
// would grow to 24.
#[repr(packed)]
union StoragePacked<const MAX_INLINE: usize> {
    inline: [u8; MAX_INLINE],
    boxed: ManuallyDrop<Arc<str>>,
}

// The same without packed, to cast to, to avoid missing alignment
// issue that comes from `packed`
union StorageAligned<const MAX_INLINE: usize> {
    inline: [u8; MAX_INLINE],
    boxed: ManuallyDrop<Arc<str>>,
}

impl<const MAX_INLINE: usize> StoragePacked<MAX_INLINE> {
    unsafe fn aligned(&self) -> &StorageAligned<MAX_INLINE> {
        unsafe {
            transmute::<&StoragePacked<MAX_INLINE>, &StorageAligned<MAX_INLINE>>(
                self,
            )
        }
    }

    unsafe fn aligned_mut(&mut self) -> &mut StorageAligned<MAX_INLINE> {
        unsafe {
            transmute::<
                &mut StoragePacked<MAX_INLINE>,
                &mut StorageAligned<MAX_INLINE>,
            >(self)
        }
    }
}

/// An immutable string that can store up to `MAX_INLINE` bytes
/// directly
///
/// Making construction of small strings cheap. Larger strings are
/// stored in an `Arc<str>` representation, making their cloning
/// constant time and space.
///
/// `MAX_INLINE` is the maximum `len` of a string that can be stored
/// inline. The size of `MyString` is at least 1 byte longer to store
/// the discriminator / len when inlined. For the best use of the space,
/// use sizes that are a multiple of 8 minus 1 (e.g. 23). There are type
/// aliases for the smallest best sizes (`MyString23` up to
/// `MyString47`). `MAX_INLINE` must be a value between 16 and 253
/// (inclusive).
// XX see Git history for previous attempts
#[repr(C, align(8))]
pub struct MyString<const MAX_INLINE: usize> {
    // storage must come first so that its start, which is also the
    // start of the Arc, is align(8)!
    storage: StoragePacked<MAX_INLINE>,
    discriminator: NonZeroU8,
}

pub type MyString23 = MyString<23>;
pub type MyString31 = MyString<31>;
pub type MyString39 = MyString<39>;
pub type MyString47 = MyString<47>;

impl<const MAX_INLINE: usize> MyString<MAX_INLINE> {
    /// Only defined if `self.discriminator == DISCRIMINATOR_BOXED`
    #[inline]
    unsafe fn boxed(&self) -> &Arc<str> {
        unsafe { &self.storage.aligned().boxed }
    }

    /// Only defined if `self.discriminator == DISCRIMINATOR_BOXED`
    #[inline]
    unsafe fn boxed_mut(&mut self) -> &mut ManuallyDrop<Arc<str>> {
        unsafe { &mut self.storage.aligned_mut().boxed }
    }

    /// Give access to the stored `Arc<str>` if that's how the string
    /// is stored
    pub fn as_arc_str(&self) -> Option<&Arc<str>> {
        if self.discriminator == DISCRIMINATOR_BOXED {
            unsafe { Some(self.boxed()) }
        } else {
            None
        }
    }

    /// Clones the existing `Arc<str>` if the string is already stored
    /// as such, otherwise copies the inline string to the heap.
    pub fn to_arc_str(&self) -> Arc<str> {
        if let Some(b) = self.as_arc_str() {
            b.clone()
        } else {
            self.as_str().into()
        }
    }

    /// Re-uses the existing `Arc<str>` if the string is already
    /// stored as such, otherwise copies the inline string to the
    /// heap.
    pub fn into_arc_str(mut self) -> Arc<str> {
        if self.discriminator == DISCRIMINATOR_BOXED {
            let result = unsafe {
                // Safe because we checked the discriminator to match
                // and we forget self afterwards
                ManuallyDrop::take(&mut self.storage.aligned_mut().boxed)
            };
            std::mem::forget(self);
            result
        } else {
            self.as_str().into()
        }
    }

    /// Only defined if `self.discriminator != DISCRIMINATOR_BOXED` and the
    /// discriminator value is passed
    #[inline]
    unsafe fn inline(&self, checked_discriminator: NonZeroU8) -> &str {
        let len = u8::from(checked_discriminator) - 1;
        unsafe {
            std::str::from_utf8_unchecked(
                &self.storage.aligned().inline[0..len as usize],
            )
        }
    }

    #[inline]
    pub fn is_short(&self) -> bool {
        self.discriminator != DISCRIMINATOR_BOXED
    }

    #[inline]
    pub fn as_str(&self) -> &str {
        let t = self.discriminator;
        if t == DISCRIMINATOR_BOXED {
            unsafe { self.boxed() }
        } else {
            unsafe { self.inline(t) }
        }
    }
}

impl<const MAX_INLINE: usize> Clone for MyString<MAX_INLINE> {
    fn clone(&self) -> Self {
        if self.discriminator == DISCRIMINATOR_BOXED {
            let boxed = ManuallyDrop::new(unsafe { self.boxed() }.clone());
            Self {
                storage: StoragePacked { boxed },
                discriminator: DISCRIMINATOR_BOXED,
            }
        } else {
            let inline = unsafe { self.storage.inline };
            Self {
                storage: StoragePacked { inline },
                discriminator: self.discriminator,
            }
        }
    }
}

impl<const MAX_INLINE: usize> Drop for MyString<MAX_INLINE> {
    fn drop(&mut self) {
        if self.discriminator == DISCRIMINATOR_BOXED {
            unsafe {
                // Safe because drop is guaranteed to only run once
                drop(ManuallyDrop::take(self.boxed_mut()));
            }
        }
    }
}

impl<const MAX_INLINE: usize> Debug for MyString<MAX_INLINE> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        std::fmt::Debug::fmt(self.as_str(), f)
    }
}

impl<const MAX_INLINE: usize> Hash for MyString<MAX_INLINE> {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.as_str().hash(state);
    }
}

impl<const N: usize, const N2: usize> PartialEq<MyString<N2>> for MyString<N> {
    #[inline]
    fn eq(&self, other: &MyString<N2>) -> bool {
        if N == N2 {
            let t1 = self.discriminator;
            let t2 = other.discriminator;
            if t1 == DISCRIMINATOR_BOXED && t2 == DISCRIMINATOR_BOXED {
                unsafe {
                    // Safe as both tags indicate boxed
                    self.boxed() == other.boxed()
                }
            } else if t1 != DISCRIMINATOR_BOXED && t1 == t2 {
                unsafe {
                    // - Transmute is safe because N == N2 as checked above.
                    &self.storage.aligned().inline
                        == transmute::<&[u8; N2], &[u8; N]>(
                            &other.storage.aligned().inline,
                        )
                }
            } else {
                false
            }
        } else {
            self.as_str() == other.as_str()
        }
    }
}

impl<const MAX_INLINE: usize> Eq for MyString<MAX_INLINE> {}

impl<const MAX_INLINE: usize> Ord for MyString<MAX_INLINE> {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        self.as_str().cmp(other.as_str())
    }
}

impl<const MAX_INLINE: usize> PartialOrd for MyString<MAX_INLINE> {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl<const MAX_INLINE: usize, T: Into<Arc<str>> + AsRef<str>> From<T>
    for MyString<MAX_INLINE>
{
    fn from(t: T) -> Self {
        const {
            // len 253 can be stored as discriminator 254;
            // discriminator 255 is special, as is 0 (1 is added to
            // len)
            assert!(MAX_INLINE <= 253);
            // Must have at least as many bytes for the inline storage
            // as the width of the Arc
            assert!(MAX_INLINE >= size_of::<Arc<str>>());
            // ManuallyDrop should never add to the size (it is
            // transparent, even), just checking
            assert!(
                size_of::<ManuallyDrop<Arc<str>>>() == size_of::<Arc<str>>()
            );
        }
        let s: &str = t.as_ref();
        let len = s.len();
        if len <= MAX_INLINE {
            // {
            //     let mut stats = STATS.get();
            //     stats.immediate_count = stats.immediate_count.wrapping_add(1);
            //     STATS.set(stats);
            // }
            let mut inline = [0; MAX_INLINE];
            (&mut inline[0..len]).copy_from_slice(s.as_bytes());
            let discriminator = unsafe {
                // Safe because len is at most 253 (`len <=
                // MAX_INLINE` and `MAX_INLINE <= 253`), +1 gives 254,
                // which is distinct from `DISCRIMINATOR_BOXED`, and
                // it's never zero.
                NonZeroU8::new_unchecked((len + 1) as u8)
            };
            MyString {
                storage: StoragePacked { inline },
                discriminator,
            }
        } else {
            // {
            //     let mut stats = STATS.get();
            //     stats.alloc_count = stats.alloc_count.wrapping_add(1);
            //     STATS.set(stats);
            // }
            let boxed: ManuallyDrop<Arc<str>> = ManuallyDrop::new(s.into());
            MyString {
                storage: StoragePacked { boxed },
                discriminator: DISCRIMINATOR_BOXED,
            }
        }
    }
}

impl<const MAX_INLINE: usize> From<&MyString<MAX_INLINE>> for Arc<str> {
    fn from(value: &MyString<MAX_INLINE>) -> Self {
        value.to_arc_str()
    }
}

// Can't have the following impl since it conflicts with
// `From<MyString<_>> for MyString<_>` above.

// impl<const MAX_INLINE: usize> From<MyString<MAX_INLINE>> for Arc<str> {
//     fn from(value: MyString<MAX_INLINE>) -> Self {
//         value.into_arc_str()
//     }
// }

impl<const MAX_INLINE: usize> AsRef<str> for MyString<MAX_INLINE> {
    fn as_ref(&self) -> &str {
        self.as_str()
    }
}

impl<const MAX_INLINE: usize> AsRef<Path> for MyString<MAX_INLINE> {
    fn as_ref(&self) -> &Path {
        self.as_str().as_ref()
    }
}

impl<const MAX_INLINE: usize> Deref for MyString<MAX_INLINE> {
    type Target = str;

    fn deref(&self) -> &Self::Target {
        self.as_ref()
    }
}

impl<const MAX_INLINE: usize> Borrow<str> for MyString<MAX_INLINE> {
    fn borrow(&self) -> &str {
        self.as_ref()
    }
}

impl<const MAX_INLINE: usize> FromStr for MyString<MAX_INLINE> {
    type Err = Infallible;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        Ok(Self::from(s))
    }
}

impl<const MAX_INLINE: usize> Display for MyString<MAX_INLINE> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        std::fmt::Display::fmt(self.as_str(), f)
    }
}

#[cfg(test)]
mod tests {
    use std::mem::{size_of, size_of_val};

    use super::*;

    #[test]
    fn t_size() {
        assert_eq!(size_of::<MyString<22>>(), 24);
        assert_eq!(size_of::<MyString<23>>(), 24);
        assert_eq!(size_of::<MyString<24>>(), 32);
        _ = MyString::<23>::from("foo");
        // _ = MyString::<15>::from("foo"); // assertion failed: N > size_of::<Arc<str>>()
        _ = MyString::<16>::from("foo");
        // The type can still be used, though. Bummer, can I put a
        // const panic somewhere to disallow this?
        assert_eq!(size_of::<MyString<16>>(), 24);

        assert_eq!(size_of::<MyString23>(), 24);
        assert_eq!(size_of::<MyString31>(), 32);
        assert_eq!(size_of::<MyString39>(), 40);
        assert_eq!(size_of::<MyString47>(), 48);
    }

    #[test]
    fn t_niche() {
        // String can do it:
        assert_eq!(size_of::<String>(), 24);
        assert_eq!(size_of::<Option<String>>(), 24);

        // As can we:
        assert_eq!(size_of::<MyString<23>>(), 24);
        assert_eq!(size_of::<Option<MyString<23>>>(), 24);
        assert_eq!(size_of::<MyString23>(), 24);
        assert_eq!(size_of::<Option<MyString23>>(), 24);

        assert_eq!(size_of::<MyString<31>>(), 32);
        assert_eq!(size_of::<Option<MyString<31>>>(), 32);
    }

    fn m(s: &str) -> MyString<23> {
        s.into()
    }

    #[test]
    fn t_correctness() {
        let s = "foo";
        let ms = m(s);
        assert_eq!(&*ms, s);
        assert!(ms.is_short());

        let s = "hellö wörld";
        let ms = m(s);
        assert_eq!(&*ms, s);
        assert!(ms.is_short());

        let s = "01234567890123456789012";
        let ms = m(s);
        assert_eq!(&*ms, s);
        assert!(ms.is_short());

        let s = "012345678901234567890123";
        let ms = m(s);
        assert_eq!(&*ms, s);
        assert!(!ms.is_short());
    }

    #[test]
    fn t_kstring() {
        // Verify my claim that MyString offers more inline space than
        // KString.
        use kstring::KString;

        let s = "01234567890123456789012";
        let ms = m(s);
        assert_eq!(&*ms, s);
        assert!(ms.is_short());

        fn is_inline(ks: &KString) -> bool {
            let s = format!("{ks:?}");
            s.contains("Inline")
        }

        let ks = KString::from_ref(s);
        assert!(!is_inline(&ks));

        // vs.                               "01234567890123456789012" // 23
        assert!(is_inline(&KString::from_ref("012345678901234"))); // 15
        assert!(!is_inline(&KString::from_ref("0123456789012345")));

        assert_eq!(size_of_val(&ms), size_of_val(&ks));
    }

    #[test]
    fn t_eq() {
        // 23 -> inline
        let a = m("01234567890123456789012");
        let a2 = m("01234567890123456789012");
        // 24 -> boxed
        let b = m("012345678901234567890123");
        let b2 = m("012345678901234567890123");
        assert_eq!(a, a2);
        assert_eq!(b, b2);
        assert!(!(a == b));
        assert!(!(a.clone() == b));
        assert!(!(a.clone() == b.clone()));

        let a = m("012345678901234567890\0\0");
        let a2 = m("012345678901234567890");
        assert!(!(a.as_str() == a2.as_str()));
        assert!(!(a == a2));
        assert!(!(a.clone() == a2));
        assert!(!(a.clone() == a2.clone()));

        let a = m("012345678901234567890123\0\0");
        let a2 = m("012345678901234567890123");
        assert!(!(a.as_str() == a2.as_str()));
        assert!(!(a == a2));
        assert!(!(a.clone() == a2));
        assert!(!(a.clone() == a2.clone()));
    }

    #[test]
    fn t_arc() {
        // 23 -> inline
        let a = m("01234567890123456789012");
        assert!(a.is_short());
        // 24 -> boxed
        let b = m("012345678901234567890123");
        assert!(!b.is_short());
        let aa = a.as_arc_str();
        assert!(aa.is_none());
        let ba = b.as_arc_str();
        let ba1 = ba.unwrap().clone();
        let aac = a.into_arc_str();
        let bac = b.into_arc_str();
        assert_eq!(&*aac, &bac[0..23]);
        let bs1: &str = &*ba1;
        let bs2: &str = &*bac;
        assert_eq!(bs1, bs2);
        let addr1: *const _ = bs1;
        let addr2: *const _ = bs2;
        assert_eq!(addr1, addr2);
    }
}
