//! The safe calls of the C interface.

use std::any::Any;
use std::ffi::{CStr, CString, c_char, c_void};
use std::panic::{AssertUnwindSafe, catch_unwind, resume_unwind};
use std::ptr;
use std::slice;
use std::sync::{Arc, Once};
use std::thread;

use serde::de::DeserializeOwned;
use serde::{Deserialize, Serialize};

use crate::codec;
use crate::{DiagnosticsJson, Error, Keep, Parameters, RxJson};

/// A stack overflow in the library kills the process, so the checks and the repairs take a larger stack than the default.
const STACK_SIZE: usize = 64 << 20;

/// A token to cancel checks and repairs from another thread, whose clones cancel the same ones.
#[derive(Clone, Debug)]
pub struct CancellationToken(Arc<Token>);

#[derive(Debug)]
struct Token(u64);

impl CancellationToken {
    pub fn new() -> Self {
        initialize();
        // SAFETY: The runtime is initialized.
        Self(Arc::new(Token(unsafe { recheck_sys::recheck_token_new() })))
    }

    /// Cancels the running checks and repairs with this token, and the ones that start later.
    pub fn cancel(&self) {
        // SAFETY: The runtime is initialized, and the token is freed only on dropping.
        unsafe { recheck_sys::recheck_token_cancel(self.0.0) }
    }
}

impl Default for CancellationToken {
    fn default() -> Self {
        Self::new()
    }
}

impl Drop for Token {
    fn drop(&mut self) {
        // SAFETY: The runtime is initialized, and nothing has this token any longer.
        unsafe { recheck_sys::recheck_token_free(self.0) }
    }
}

type Logger<'a> = Box<dyn FnMut(&str) + Send + 'a>;

/// A builder of checks with a cancellation token or a logger.
///
/// ```
/// # use recheck::{CancellationToken, CheckBuilder, Parameters};
/// let params = Parameters::default();
/// let token = CancellationToken::new();
/// let json = CheckBuilder::new(&params)
///     .token(&token)
///     .logger(|message| eprintln!("{message}"))
///     .check("^(a|a)*$", "")?;
/// # Ok::<(), recheck::Error>(())
/// ```
pub struct CheckBuilder<'a>(Caller<'a>);

impl<'a> CheckBuilder<'a> {
    pub fn new(params: &'a Parameters) -> Self {
        Self(Caller::new(params))
    }

    /// Sets the token to cancel the checks.
    ///
    /// The diagnostics of a cancelled check are [`Diagnostics::Unknown`](crate::Diagnostics::Unknown) with [`ErrorKind::Cancel`](crate::ErrorKind::Cancel).
    pub fn token(mut self, token: &CancellationToken) -> Self {
        self.0.token = Some(token.clone());
        self
    }

    /// Sets the logger, which takes the execution traces of the checks on another thread.
    ///
    /// A panic of the logger goes on after the check finishes.
    pub fn logger(mut self, logger: impl FnMut(&str) + Send + 'a) -> Self {
        self.0.logger = Some(Box::new(logger));
        self
    }

    /// Checks the pattern as [`check`](crate::check) does.
    pub fn check(&mut self, source: &str, flags: &str) -> Result<DiagnosticsJson, Error> {
        self.0.call(recheck_sys::recheck_check, source, flags, None)
    }
}

/// A builder of repairs with what they keep, a cancellation token or a logger.
///
/// ```
/// # use recheck::{Keep, Parameters, RepairBuilder};
/// let params = Parameters::default();
/// let json = RepairBuilder::new(&params)
///     .keep(Keep::MatchRange)
///     .repair("^(a+)+$", "")?;
/// # Ok::<(), recheck::Error>(())
/// ```
pub struct RepairBuilder<'a> {
    caller: Caller<'a>,
    keep: Keep,
}

impl<'a> RepairBuilder<'a> {
    pub fn new(params: &'a Parameters) -> Self {
        Self {
            caller: Caller::new(params),
            keep: Keep::All,
        }
    }

    /// Sets what the repairs keep, which is [`Keep::All`] by default.
    pub fn keep(mut self, keep: Keep) -> Self {
        self.keep = keep;
        self
    }

    /// Sets the token to cancel the repairs.
    ///
    /// The result of a cancelled repair is [`Rx::Unknown`](crate::Rx::Unknown) with [`ErrorKind::Cancel`](crate::ErrorKind::Cancel).
    pub fn token(mut self, token: &CancellationToken) -> Self {
        self.caller.token = Some(token.clone());
        self
    }

    /// Sets the logger, which takes the execution traces of the repairs on another thread.
    ///
    /// A panic of the logger goes on after the repair finishes.
    pub fn logger(mut self, logger: impl FnMut(&str) + Send + 'a) -> Self {
        self.caller.logger = Some(Box::new(logger));
        self
    }

    /// Repairs the pattern as [`repair`](crate::repair) does, keeping what [`keep`](Self::keep) sets.
    pub fn repair(&mut self, source: &str, flags: &str) -> Result<RxJson, Error> {
        let keep = Some(&self.keep);
        self.caller
            .call(recheck_sys::recheck_repair, source, flags, keep)
    }
}

type Function = unsafe extern "C" fn(
    *const c_char,
    u64,
    Option<recheck_sys::recheck_logger>,
    *mut c_void,
) -> *mut c_char;

/// What the builders share to call the library.
struct Caller<'a> {
    params: &'a Parameters,
    token: Option<CancellationToken>,
    logger: Option<Logger<'a>>,
}

impl<'a> Caller<'a> {
    fn new(params: &'a Parameters) -> Self {
        Self {
            params,
            token: None,
            logger: None,
        }
    }

    /// Calls `recheck_check` or `recheck_repair` on a thread with the larger stack.
    fn call<T: DeserializeOwned + Send>(
        &mut self,
        function: Function,
        source: &str,
        flags: &str,
        keep: Option<&Keep>,
    ) -> Result<T, Error> {
        let request = Request {
            source,
            flags,
            params: self.params,
            keep,
        };
        let request = serde_json::to_string(&request).expect("the request is always valid JSON");
        let request = CString::new(request).expect("JSON has no NUL");
        let token = self.token.as_ref().map_or(0, |token| token.0.0);
        let logger = self.logger.as_mut();

        thread::scope(|scope| {
            thread::Builder::new()
                .name("recheck".to_owned())
                .stack_size(STACK_SIZE)
                .spawn_scoped(scope, || call(function, &request, token, logger))
                .map_err(Error::Thread)?
                .join()
                .unwrap_or_else(|panic| resume_unwind(panic))
        })
    }
}

#[derive(Serialize)]
struct Request<'a> {
    source: &'a str,
    flags: &'a str,
    params: &'a Parameters,
    keep: Option<&'a Keep>,
}

#[derive(Deserialize)]
#[serde(rename_all = "lowercase")]
enum Response<T> {
    Result(T),
    Error {
        #[serde(deserialize_with = "codec::deserialize_string")]
        message: String,
    },
}

/// The data of [`log`], where a panic must not go through the frames of the library.
struct LogData<'a, 'b> {
    logger: &'b mut Logger<'a>,
    panic: Option<Box<dyn Any + Send>>,
}

pub(crate) fn format_diagnostics(json: &CStr, color: bool) -> Result<String, Error> {
    initialize();
    // SAFETY: The runtime is initialized.
    unsafe {
        read(recheck_sys::recheck_diagnostics_format(
            json.as_ptr(),
            color.into(),
        ))
    }
}

pub(crate) fn format_rx(json: &CStr) -> Result<String, Error> {
    initialize();
    // SAFETY: The runtime is initialized.
    unsafe { read(recheck_sys::recheck_rx_format(json.as_ptr())) }
}

/// Reads the response, and frees it.
///
/// # Safety
///
/// The response must be null or what the library returned, and must not be freed yet.
unsafe fn read<T: DeserializeOwned>(response: *mut c_char) -> Result<T, Error> {
    if response.is_null() {
        return Err(Error::OutOfMemory);
    }
    // SAFETY: The response is a string in C until it is freed.
    let result = unsafe {
        let result = serde_json::from_slice(CStr::from_ptr(response).to_bytes());
        recheck_sys::recheck_free(response);
        result
    };
    match result.map_err(Error::Json)? {
        Response::Result(result) => Ok(result),
        Response::Error { message } => Err(Error::Library(message)),
    }
}

fn call<T: DeserializeOwned>(
    function: Function,
    request: &CStr,
    token: u64,
    logger: Option<&mut Logger>,
) -> Result<T, Error> {
    initialize();
    let mut data = logger.map(|logger| LogData {
        logger,
        panic: None,
    });
    let (logger, pointer) = match &mut data {
        Some(data) => (
            Some(log as recheck_sys::recheck_logger),
            ptr::from_mut(data).cast(),
        ),
        None => (None, ptr::null_mut()),
    };
    // SAFETY: The runtime is initialized, and the data is of the logger.
    let result = unsafe { read(function(request.as_ptr(), token, logger, pointer)) };
    if let Some(panic) = data.and_then(|data| data.panic) {
        resume_unwind(panic);
    }
    result
}

unsafe extern "C" fn log(message: *const c_char, length: usize, data: *mut c_void) {
    // SAFETY: `call` gives the data, and the library calls this function only during the check or the repair on the same thread.
    let (message, data) = unsafe {
        (
            slice::from_raw_parts(message.cast(), length),
            &mut *data.cast::<LogData>(),
        )
    };
    if data.panic.is_none() {
        let message = String::from_utf8_lossy(message);
        data.panic = catch_unwind(AssertUnwindSafe(|| (data.logger)(&message))).err();
    }
}

fn initialize() {
    static INITIALIZED: Once = Once::new();
    INITIALIZED.call_once(|| {
        // SAFETY: It is called once before the other functions.
        let status = unsafe { recheck_sys::ScalaNativeInit() };
        assert_eq!(status, 0, "the runtime of recheck is not initialized");
    });
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn read_without_memory() {
        // SAFETY: The response is null.
        let result = unsafe { read::<String>(ptr::null_mut()) };
        assert!(matches!(result, Err(Error::OutOfMemory)));
    }
}
