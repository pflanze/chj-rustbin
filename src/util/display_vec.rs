//! Wrappers for easy display of sequences of displayable or debuggable items

// I *did* something like this somewhere?

use std::fmt::{Debug, Display};

pub struct DisplayItems<'s, Seq: ?Sized>(pub &'s Seq)
where
    &'s Seq: IntoIterator,
    <&'s Seq as IntoIterator>::Item: Display;

impl<'s, Seq: ?Sized> Display for DisplayItems<'s, Seq>
where
    &'s Seq: IntoIterator,
    <&'s Seq as IntoIterator>::Item: Display,
{
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let (separator, end_of_output) = if f.alternate() {
            ("\n  ", "")
        } else {
            (", ", "")
        };
        let mut first = true;
        for item in self.0.into_iter() {
            write!(f, "{}{item}", if first { "" } else { separator })?;
            first = false;
        }
        f.write_str(end_of_output)
    }
}

pub struct DebugItems<'s, Seq: ?Sized>(pub &'s Seq)
where
    &'s Seq: IntoIterator,
    <&'s Seq as IntoIterator>::Item: Debug;

impl<'s, Seq: ?Sized> Display for DebugItems<'s, Seq>
where
    &'s Seq: IntoIterator,
    <&'s Seq as IntoIterator>::Item: Debug,
{
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let (separator, end_of_output) = if f.alternate() {
            ("\n  ", "")
        } else {
            (", ", "")
        };
        let mut first = true;
        for item in self.0.into_iter() {
            write!(f, "{}{item:?}", if first { "" } else { separator })?;
            first = false;
        }
        f.write_str(end_of_output)
    }
}
