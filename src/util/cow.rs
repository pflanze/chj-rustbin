use std::borrow::Cow;

/// Syntactical short-cut for wrapping a reference in a `Cow`
pub const fn b<T: ToOwned + ?Sized>(s: &T) -> Cow<'_, T> {
    Cow::Borrowed(s)
}
