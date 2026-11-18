use std::sync::{Mutex, MutexGuard};

pub trait LockAnyway<T> {
    fn lock_anyway(&self) -> MutexGuard<'_, T>;
}

impl<T> LockAnyway<T> for Mutex<T> {
    fn lock_anyway(&self) -> MutexGuard<'_, T> {
        match self.lock() {
            Ok(v) => v,
            Err(e) => e.into_inner(),
        }
    }
}
