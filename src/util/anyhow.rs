use std::{convert::Infallible, fmt::Display, path::PathBuf};

use crate::{file_make::MakeErrorInfo, impl_make_error_info_none};

/// Wrapper around `anyhow::Error` that implements `std::error::Error`
#[derive(Debug)]
pub struct AnyhowError(pub anyhow::Error);

impl Display for AnyhowError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.0.fmt(f)
    }
}

impl std::error::Error for AnyhowError {}

impl From<anyhow::Error> for AnyhowError {
    fn from(value: anyhow::Error) -> Self {
        Self(value)
    }
}

impl From<Infallible> for AnyhowError {
    fn from(_value: Infallible) -> Self {
        unreachable!("Infallible cannot be constructed")
    }
}

impl_make_error_info_none! {{} AnyhowError}

/// Either some existing type or `anyhow::Error`
#[derive(Debug, thiserror::Error)]
pub enum OrAnyhowError<E: std::error::Error> {
    #[error("{0:#}")]
    Typed(E),
    #[error("{0:#}")]
    Anyhow(#[from] anyhow::Error),
}

impl<E: std::error::Error + MakeErrorInfo> MakeErrorInfo for OrAnyhowError<E> {
    fn maybe_not_old_enough(&self) -> Option<&[PathBuf]> {
        match self {
            OrAnyhowError::Typed(e) => e.maybe_not_old_enough(),
            OrAnyhowError::Anyhow(_) => None,
        }
    }
}
