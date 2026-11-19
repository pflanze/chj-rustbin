//! Sync data to disk in an efficient way, via, currently, Linux
//! `syncfs`.

use std::{
    ffi::{CString, NulError, OsStr},
    fs::File,
    os::{fd::AsRawFd, unix::ffi::OsStrExt},
    path::Path,
};

use libc::O_RDONLY;
use nix::{errno::Errno, unistd::close};

// Why does nix not have these? It has `close` but not `open`, and
// `sync` but not `syncfs`.

// XX Ah, `syncfs` is Linux-only. Todo: fall back to `sync` on other
// Unix systems.

/// man 2 syncfs: like sync(), but synchronizes just the filesystem
/// containing file referred to by the open file descriptor fd.
pub fn syncfs(fd: i32) -> Result<(), Errno> {
    let r = unsafe {
        // This can't cause UB, right? Probably just unsafe due to
        // being direct FFI?
        libc::syncfs(fd)
    };
    if r < 0 {
        Err(Errno::last())
    } else {
        Ok(())
    }
}

pub fn open<P: AsRef<OsStr>>(
    path: P,
    flags: libc::c_int,
    mode: libc::mode_t,
) -> Result<i32, Errno> {
    let os_path = path.as_ref();
    let c_path = CString::new(os_path.as_bytes())
        .map_err(|_: NulError| Errno::UnknownErrno)?;
    let r = unsafe {
        // Safe because c_path lives for the duration of the call and
        // is properly null-terminated (XX right?)
        libc::open(c_path.as_ptr(), flags, mode)
    };
    if r < 0 {
        Err(Errno::last())
    } else {
        Ok(r)
    }
}

pub trait SyncFs {
    fn sync_fs(&self) -> Result<(), Errno>;
}

pub trait HasRawFd {
    fn raw_fd(&self) -> i32;
}

impl<T: HasRawFd> SyncFs for T {
    fn sync_fs(&self) -> Result<(), Errno> {
        syncfs(self.raw_fd())
    }
}

impl HasRawFd for File {
    fn raw_fd(&self) -> i32 {
        self.as_raw_fd()
    }
}

impl SyncFs for Path {
    fn sync_fs(&self) -> Result<(), Errno> {
        let fd = open(self, O_RDONLY, 0)?;
        let r = syncfs(fd);
        close(fd)?;
        r
    }
}

/// An open filehandle that allows to call `sync_fs`
pub struct SyncFsHandle {
    fd: i32,
}

impl Drop for SyncFsHandle {
    fn drop(&mut self) {
        _ = close(self.fd);
    }
}

impl SyncFsHandle {
    pub fn open(path: &Path) -> Result<Self, Errno> {
        Ok(Self {
            fd: open(path, O_RDONLY, 0)?,
        })
    }

    pub fn sync_fs(&self) -> Result<(), Errno> {
        syncfs(self.fd)
    }
}
