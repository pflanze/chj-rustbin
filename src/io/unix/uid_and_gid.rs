use nix::{
    unistd::{getegid, geteuid, setegid, seteuid, Gid, Uid},
    Error,
};
use num_threads::is_single_threaded;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct UidAndGid {
    pub uid: Uid,
    pub gid: Gid,
}

#[derive(Debug, thiserror::Error)]
pub enum SetIdError {
    #[error(
        "system error setting the effective uid of the process to {0}: {1:#}"
    )]
    Seteuid(Uid, Error),
    #[error(
        "system error setting the effective gid of the process to {0}: {1:#}"
    )]
    Setegid(Gid, Error),
    #[error(
        "cannot set effective uid or gid due to additional threads running"
    )]
    NotSingleThreaded,
    #[error("cannot check if additional threads are running")]
    CannotDetermineNumThreads,
}

impl UidAndGid {
    /// Call `seteuid` then `setegid` of the current process
    ///
    /// Returns what the original ids were.
    ///
    /// To (try to, signal handlers could still be an issue) avoid
    /// concurrent code from being exposed to the changes (or doing
    /// their own changes concurrently) returns an error if it
    /// couldn't be verified that this thread was the only one running
    /// in the process.
    pub fn set_effective_uid_gid(&self) -> Result<Self, SetIdError> {
        if let Some(is) = is_single_threaded() {
            if !is {
                return Err(SetIdError::NotSingleThreaded);
            }
        } else {
            return Err(SetIdError::CannotDetermineNumThreads);
        }

        let Self { uid, gid } = *self;
        let original = Self {
            uid: geteuid(),
            gid: getegid(),
        };
        seteuid(uid).map_err(|e| SetIdError::Seteuid(uid, e))?;
        setegid(gid).map_err(|e| SetIdError::Setegid(gid, e))?;
        Ok(original)
    }

    /// Runs `proc` with the effective uid and gid set to those in
    /// `self`, then resets them to the original values.
    ///
    /// Note: does *not* reset the values on panics! (Should it?
    /// Probably not?) (It does reset them irrespective of `R` though,
    /// of course, thus normal error returns (if `R` is a `Result`) do
    /// not prevent resetting.)
    pub fn with_effective_uid_gid<R, F: FnOnce() -> R>(
        &self,
        proc: F,
    ) -> Result<R, SetIdError> {
        let orig = self.set_effective_uid_gid()?;
        let r = proc();
        orig.set_effective_uid_gid()?;
        Ok(r)
    }
}

// Copy saved ids to effective?
// pub fn restore_effective_uid_gid() -> Result<()> {
// }
