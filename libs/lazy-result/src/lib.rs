//! Easy lazily constructed values with errors

use std::{
    cell::UnsafeCell,
    fmt::{self, Debug, Display},
};

#[derive(Debug, PartialEq, Eq, PartialOrd, Ord)]
pub enum ForceError<E> {
    Eval(E),
    Poisoned,
}

impl<E: Display> Display for ForceError<E> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            ForceError::Eval(e) => e.fmt(f),
            ForceError::Poisoned => {
                f.write_str("lazy instance has previously been poisoned")
            }
        }
    }
}

impl<E: Debug + std::error::Error + 'static> std::error::Error
    for ForceError<E>
{
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            ForceError::Eval(e) => Some(e),
            ForceError::Poisoned => None,
        }
    }
}

pub trait TryForce {
    type Value;
    type Error;

    /// Only ever returns `Self::Error` once; may panic if called
    /// again after already returning it.
    fn try_force(&self) -> Result<&Self::Value, ForceError<Self::Error>>;

    /// Only ever returns `Self::Error` once; may panic if called
    /// again after already returning it.
    fn try_force_mut(
        &mut self,
    ) -> Result<&mut Self::Value, ForceError<Self::Error>>;

    /// Like `try_force` but returns `Self::Error` and panics when the
    /// instance is poisoned
    fn force(&self) -> Result<&Self::Value, Self::Error> {
        match self.try_force() {
            Ok(v) => Ok(v),
            Err(ForceError::Eval(e)) => Err(e),
            Err(ForceError::Poisoned) => {
                panic!("lazy instance has previously been poisoned")
            }
        }
    }

    /// Like `try_force_mut` but returns `Self::Error` and panics when
    /// the instance is poisoned
    fn force_mut(&mut self) -> Result<&mut Self::Value, Self::Error> {
        match self.try_force_mut() {
            Ok(v) => Ok(v),
            Err(ForceError::Eval(e)) => Err(e),
            Err(ForceError::Poisoned) => {
                panic!("lazy instance has previously been poisoned")
            }
        }
    }
}

enum InnerLazyResult<T, E, F: FnOnce() -> Result<T, E>> {
    Thunk(F),
    Poisoned,
    Value(T),
}

/// A promise for a value, that upon forcing can produce an error
///
/// Does not store error resuls from the thunk in the promise, so that
/// `E` does not need to support clone, yet errors can still be
/// propagated. But after forcing the first time, `F` has been used up
/// (since it is `FnOnce`), thus a `Poisoned` error or panic is
/// reported if forced again.
pub struct LazyResult<T, E, F: FnOnce() -> Result<T, E>>(
    UnsafeCell<InnerLazyResult<T, E, F>>,
);

impl<T, E, F: FnOnce() -> Result<T, E>> LazyResult<T, E, F> {
    pub fn new(f: F) -> Self {
        Self(UnsafeCell::new(InnerLazyResult::Thunk(f)))
    }

    pub fn into_inner(self) -> Result<T, ForceError<F>> {
        match self.0.into_inner() {
            InnerLazyResult::Value(v) => Ok(v),
            InnerLazyResult::Thunk(f) => Err(ForceError::Eval(f)),
            InnerLazyResult::Poisoned => Err(ForceError::Poisoned),
        }
    }

    /// Forces evaluation if not already evaluated
    pub fn into_value(self) -> Result<T, ForceError<E>> {
        match self.into_inner() {
            Ok(v) => Ok(v),
            Err(ForceError::Eval(f)) => f().map_err(ForceError::Eval),
            Err(ForceError::Poisoned) => Err(ForceError::Poisoned),
        }
    }
}

impl<T, E, F: FnOnce() -> Result<T, E>> TryForce for LazyResult<T, E, F> {
    type Value = T;
    type Error = E;

    fn try_force(&self) -> Result<&T, ForceError<E>> {
        let rf = unsafe {
            // Safe because access is private, Self is not Sync or
            // Send, it is initialized, and swapped. Drop still runs
            // on the UnsafeCell contents, as verified by the test
            // further down.
            &mut *self.0.get()
        };
        match rf {
            InnerLazyResult::Thunk(_) => {
                let mut thunk = InnerLazyResult::Poisoned;
                std::mem::swap(rf, &mut thunk);
                match thunk {
                    InnerLazyResult::Thunk(t) => {
                        let mut new = InnerLazyResult::Value(
                            t().map_err(ForceError::Eval)?,
                        );
                        std::mem::swap(rf, &mut new);
                        match rf {
                            InnerLazyResult::Value(v) => Ok(v),
                            _ => unreachable!(),
                        }
                    }
                    _ => unreachable!(),
                }
            }
            InnerLazyResult::Value(v) => Ok(v),
            InnerLazyResult::Poisoned => Err(ForceError::Poisoned),
        }
    }

    fn try_force_mut(&mut self) -> Result<&mut T, ForceError<E>> {
        let rf = self.0.get_mut();
        match rf {
            InnerLazyResult::Thunk(_) => {
                let mut thunk = InnerLazyResult::Poisoned;
                std::mem::swap(rf, &mut thunk);
                match thunk {
                    InnerLazyResult::Thunk(t) => {
                        let mut new = InnerLazyResult::Value(
                            t().map_err(ForceError::Eval)?,
                        );
                        std::mem::swap(rf, &mut new);
                        match rf {
                            InnerLazyResult::Value(v) => Ok(v),
                            _ => unreachable!(),
                        }
                    }
                    _ => unreachable!(),
                }
            }
            InnerLazyResult::Value(v) => Ok(v),
            InnerLazyResult::Poisoned => Err(ForceError::Poisoned),
        }
    }
}

impl<T: fmt::Debug, E, F: FnOnce() -> Result<T, E>> fmt::Debug
    for LazyResult<T, E, F>
{
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let mut d = f.debug_tuple("LazyResult");
        let rf = unsafe {
            // See notes above, also, self is not called recursively
            &*self.0.get()
        };
        match rf {
            InnerLazyResult::Thunk(_) => d.field(&format_args!("<unforced>")),
            InnerLazyResult::Poisoned => d.field(&format_args!("<poisoned>")),
            InnerLazyResult::Value(v) => d.field(v),
        };
        d.finish()
    }
}

#[cfg(test)]
mod tests {
    use std::cell::Cell;

    use crate::{lazyresult, TryForce};

    struct Foo<'t>(&'t Cell<i32>);

    impl<'t> Drop for Foo<'t> {
        fn drop(&mut self) {
            self.0.set(self.0.get() + 1);
        }
    }

    #[test]
    fn t_() -> Result<(), String> {
        let counter = Cell::new(0);
        let x: Option<i32> = None;
        let l = lazyresult! {
            if let Some(x) = x {
                return Err(format!("x = {x}"))
            }
            Ok(Foo(&counter))
        };
        // This must not compile:
        // {
        //     let (write, read) = std::sync::mpsc::channel();
        //     let other_thread = std::thread::spawn(|| {
        //         for msg in read {
        //             dbg!("uh");
        //         }
        //     });
        //     write.send(l);
        // }
        assert_eq!(counter.get(), 0);
        let foo = l.force()?;
        assert_eq!(foo.0.get(), 0);
        drop(l);
        assert_eq!(counter.get(), 1);

        Ok(())
    }
}

// I'd prefer the move keyword to be in front of the { } but that
// doesn't work, lazy(move { }) is the next best (the { } are optional
// though, but then emacs indentation won't work right if using more
// than 1 expr).

/// Construct a value lazily, with the possibility for errors
///
/// Careful!: if `force()` returns an error, do not call it again or
/// it will panic.
#[macro_export]
macro_rules! lazyresult {
    { move $($body:tt)* } => {
        $crate::LazyResult::new(move || { $($body)* })
    };
    { $($body:tt)* } => {
        $crate::LazyResult::new(|| { $($body)* })
    }
}

/// Shadow a variable with its forced value
///
/// Dispatches `ForceError` errors via `?` (does not panic).
#[macro_export]
macro_rules! try_forceresult {
    { $var:ident } => {
        let $var = $var.try_force()?;
    }
}

/// Shadow a variable with its forced value
///
/// Dispatches eval errors via `?`, panics for poisoned errors.
#[macro_export]
macro_rules! forceresult {
    { $var:ident } => {
        let $var = $var.force()?;
    }
}
