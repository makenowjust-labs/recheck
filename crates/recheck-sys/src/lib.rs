#![doc = include_str!("../README.md")]
#![no_std]

use core::ffi::{c_char, c_int};

unsafe extern "C" {
    /// Initializes the runtime, and returns zero on success.
    ///
    /// Call it once before the other functions.
    pub fn ScalaNativeInit() -> c_int;

    /// Returns the version of recheck, which is not freed.
    pub fn recheck_version() -> *const c_char;

    /// Returns a new token, which cancels the checks that take it from another thread.
    pub fn recheck_token_new() -> u64;

    /// Cancels the checks taking the token, whose results have the error of the kind `cancel`.
    pub fn recheck_token_cancel(token: u64);

    /// Frees the token, which the running checks may still have.
    pub fn recheck_token_free(token: u64);

    /// Checks the pattern of the request, and returns the response, which [`recheck_free`] frees, or null without memory.
    ///
    /// Both are JSON in UTF-8, and the token is zero if the check takes no token.
    /// The request is `{"source": ..., "flags": ..., "params": {...}}`, and the response is `{"result": ...}` with the diagnostics or `{"error": {"message": ...}}`.
    /// `source` and `message` are arrays of UTF-16 code units instead of strings when they have a lone surrogate.
    pub fn recheck_check(request: *const c_char, token: u64) -> *mut c_char;

    pub fn recheck_free(response: *mut c_char);
}
