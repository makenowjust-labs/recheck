#![doc = include_str!("../README.md")]

mod codec;
mod diagnostics;
mod error;
mod json;
mod library;
mod parameters;
mod repair;
mod validation;

pub use diagnostics::*;
pub use error::Error;
pub use json::{DiagnosticsJson, RxJson, RxStatus, Status};
pub use library::{CancellationToken, CheckBuilder, RepairBuilder};
pub use parameters::*;
pub use repair::*;

/// Checks whether the pattern is vulnerable to ReDoS.
///
/// It blocks the current thread until the check finishes.
pub fn check(source: &str, flags: &str, params: &Parameters) -> Result<DiagnosticsJson, Error> {
    CheckBuilder::new(params).check(source, flags)
}

/// Finds a better pattern for a vulnerable one, keeping [`Keep::All`].
///
/// It blocks the current thread until the repair finishes, whose time [`repair_timeout`](Parameters::repair_timeout) limits.
pub fn repair(source: &str, flags: &str, params: &Parameters) -> Result<RxJson, Error> {
    RepairBuilder::new(params).repair(source, flags)
}
