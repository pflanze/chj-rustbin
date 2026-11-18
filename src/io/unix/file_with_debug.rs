use std::{
    fmt::Debug,
    fs::File,
    os::fd::{AsRawFd, BorrowedFd, FromRawFd, OwnedFd},
    sync::{Arc, Mutex, MutexGuard},
};

use anyhow::Result;

use nix::unistd::dup;

use crate::sync::lock_anyway::LockAnyway;

#[derive(Clone)]
pub struct FileWithDebug {
    fd: i32,
    // Are we actually making any sensible use of the locking, or is
    // it only for consistency with stderr() which has to be locked,
    // too, and/or for getting a &mut File, do we need that?
    file: Arc<Mutex<File>>,
}

impl FileWithDebug {
    // pub fn as_fd(&self) -> BorrowedFd<'_> {
    //     self.file.lock_anyway().as_fd()
    // }

    /// Does *not* lock even temporarily, be careful
    pub fn as_raw_fd(&self) -> i32 {
        self.fd
    }

    /// Does *not* lock even temporarily, be careful
    pub fn as_fd(&self) -> BorrowedFd<'_> {
        unsafe { BorrowedFd::borrow_raw(self.fd) }
    }

    pub fn lock(&self) -> MutexGuard<'_, File> {
        self.file.lock_anyway()
    }

    /// Temporarily lock the mutex! (Non-sensibly?)
    pub fn blocking_dup(&self) -> Result<File, std::io::Error> {
        // let i = self.lock().as_raw_fd();
        // let i2 = dup(i)?;
        // Ok(unsafe { File::from_raw_fd(i2) })

        // The code of `try_clone` does more than dup, hence use it:
        self.lock().try_clone()
    }

    /// Does *not* lock even temporarily, be careful
    pub fn nonblocking_dup_to_fd(&self) -> Result<OwnedFd, std::io::Error> {
        // let i = self.lock().as_raw_fd();
        // let i2 = dup(i)?;
        // Ok(unsafe { File::from_raw_fd(i2) })

        // The code of `try_clone` does more than dup, hence use it:
        self.as_fd().try_clone_to_owned()
    }

    /// Does not take a mutex lock, be careful.
    pub fn nonblocking_dup(&self) -> Result<File, std::io::Error> {
        Ok(self.nonblocking_dup_to_fd()?.into())
    }

    /// Does not take a mutex lock, be careful. Also, just uses a
    /// `dup` system call underneath, does not do all of the same
    /// things as `blocking_dup` does! Not recommended?
    pub fn _unclean_nonblocking_dup(&self) -> Result<File, std::io::Error> {
        let i = self.as_raw_fd();
        let i2 = dup(i)?;
        Ok(unsafe { File::from_raw_fd(i2) })
    }
}

impl Debug for FileWithDebug {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "FileWithDebug(\"with use count {} for fd {}\")",
            Arc::strong_count(&self.file),
            self.as_raw_fd()
        )
    }
}

impl From<File> for FileWithDebug {
    fn from(value: File) -> Self {
        let fd = value.as_raw_fd();
        Self {
            fd,
            file: Arc::new(Mutex::new(value)),
        }
    }
}
