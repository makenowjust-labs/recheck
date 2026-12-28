#![doc = include_str!("../README.md")]

mod codec;
mod diagnostics;
mod error;
mod library;
mod parameters;

pub use diagnostics::*;
pub use error::Error;
pub use library::CancellationToken;
pub use parameters::*;

/// Checks whether the pattern is vulnerable to ReDoS.
///
/// It blocks the current thread until the check finishes.
pub fn check(source: &str, flags: &str, params: &Parameters) -> Result<Diagnostics, Error> {
    library::check(source, flags, params, None)
}

/// Checks the pattern as [`check`] does, until the token is cancelled.
///
/// The diagnostics of a cancelled check are [`Diagnostics::Unknown`] with [`ErrorKind::Cancel`].
pub fn check_with_token(
    source: &str,
    flags: &str,
    params: &Parameters,
    token: &CancellationToken,
) -> Result<Diagnostics, Error> {
    library::check(source, flags, params, Some(token))
}
