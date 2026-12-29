#![doc = include_str!("../README.md")]

mod codec;
mod diagnostics;
mod error;
mod json;
mod library;
mod parameters;

pub use diagnostics::*;
pub use error::Error;
pub use json::{DiagnosticsJson, Status};
pub use library::{CancellationToken, CheckBuilder};
pub use parameters::*;

/// Checks whether the pattern is vulnerable to ReDoS.
///
/// It blocks the current thread until the check finishes.
pub fn check(source: &str, flags: &str, params: &Parameters) -> Result<DiagnosticsJson, Error> {
    CheckBuilder::new(params).check(source, flags)
}
