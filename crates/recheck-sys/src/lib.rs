#![doc = include_str!("../README.md")]
#![no_std]

use core::ffi::{c_char, c_int, c_void};

/// A logger takes the messages in UTF-8, which are freed after the call, with the data given to [`recheck_check`] or [`recheck_repair`].
///
/// A message ends with a NUL, which the length does not count, but it may have other ones.
#[allow(non_camel_case_types)]
pub type recheck_logger =
    unsafe extern "C" fn(message: *const c_char, length: usize, data: *mut c_void);

unsafe extern "C" {
    /// Initializes the runtime, and returns zero on success.
    ///
    /// Call it once before the other functions.
    pub fn ScalaNativeInit() -> c_int;

    /// Returns the version of recheck, which is not freed.
    pub fn recheck_version() -> *const c_char;

    /// Returns a new token, which cancels the checks and the repairs that take it from another thread.
    pub fn recheck_token_new() -> u64;

    /// Cancels the checks and the repairs taking the token, whose results have the error of the kind `cancel`.
    pub fn recheck_token_cancel(token: u64);

    /// Frees the token, which the running checks and repairs may still have.
    pub fn recheck_token_free(token: u64);

    /// Checks the pattern of the request, and returns the response, which [`recheck_free`] frees, or null without memory.
    ///
    /// Both are JSON in UTF-8, and the token is zero if the check takes no token.
    /// The request is `{"source": ..., "flags": ..., "params": {...}}`, and the response is `{"result": ...}` with the diagnostics or `{"error": {"message": ...}}`.
    /// `source`, `flags` and `message` are arrays of UTF-16 code units instead of strings when they have a lone surrogate.
    ///
    /// The check calls the logger on the current thread.
    pub fn recheck_check(
        request: *const c_char,
        token: u64,
        logger: Option<recheck_logger>,
        data: *mut c_void,
    ) -> *mut c_char;

    /// Formats diagnostics as the CLI shows them, and returns the response, which [`recheck_free`] frees, or null without memory.
    ///
    /// It takes the `result` of [`recheck_check`], and `result` of its response is the text, which highlights the hotspots by escape sequences, or lists their spots if `color` is zero.
    /// The response has `error` for invalid diagnostics.
    pub fn recheck_diagnostics_format(diagnostics: *const c_char, color: c_int) -> *mut c_char;

    /// Repairs the pattern of the request, and returns the response as [`recheck_check`] does.
    ///
    /// The request may also have `"keep"`, which tells what the repair keeps of the matches: `"all"` (the default), `"named"`, `"match-range"`, `"match"`, or an array of capture numbers and names.
    /// `repaired` of the result and `text` of its edits are also arrays of UTF-16 code units when they have a lone surrogate.
    pub fn recheck_repair(
        request: *const c_char,
        token: u64,
        logger: Option<recheck_logger>,
        data: *mut c_void,
    ) -> *mut c_char;

    /// Formats the `result` of [`recheck_repair`] as the CLI shows it, and returns the response as [`recheck_diagnostics_format`] does.
    ///
    /// The text highlights the diff by escape sequences, or lists its changes if `color` is zero.
    pub fn recheck_rx_format(rx: *const c_char, color: c_int) -> *mut c_char;

    pub fn recheck_free(response: *mut c_char);
}
