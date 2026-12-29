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
use crate::{DiagnosticsJson, Error, Parameters};

/// A stack overflow in the library kills the process, so the checks take a larger stack than the default.
const STACK_SIZE: usize = 64 << 20;

/// A token to cancel checks from another thread, whose clones cancel the same checks.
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

    /// Cancels the running checks with this token, and the ones that start later.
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
pub struct CheckBuilder<'a> {
    params: &'a Parameters,
    token: Option<CancellationToken>,
    logger: Option<Logger<'a>>,
}

impl<'a> CheckBuilder<'a> {
    pub fn new(params: &'a Parameters) -> Self {
        Self {
            params,
            token: None,
            logger: None,
        }
    }

    /// Sets the token to cancel the checks.
    ///
    /// The diagnostics of a cancelled check are [`Diagnostics::Unknown`](crate::Diagnostics::Unknown) with [`ErrorKind::Cancel`](crate::ErrorKind::Cancel).
    pub fn token(mut self, token: &CancellationToken) -> Self {
        self.token = Some(token.clone());
        self
    }

    /// Sets the logger, which takes the execution traces of the checks on another thread.
    ///
    /// A panic of the logger goes on after the check finishes.
    pub fn logger(mut self, logger: impl FnMut(&str) + Send + 'a) -> Self {
        self.logger = Some(Box::new(logger));
        self
    }

    /// Checks the pattern as [`check`](crate::check) does.
    pub fn check(&mut self, source: &str, flags: &str) -> Result<DiagnosticsJson, Error> {
        let request = Request {
            source,
            flags,
            params: self.params,
        };
        let request = serde_json::to_string(&request).expect("the request is always valid JSON");
        let request = CString::new(request).expect("JSON has no NUL");
        let token = self.token.as_ref().map_or(0, |token| token.0.0);
        let logger = self.logger.as_mut();

        thread::scope(|scope| {
            thread::Builder::new()
                .name("recheck".to_owned())
                .stack_size(STACK_SIZE)
                .spawn_scoped(scope, || call(&request, token, logger))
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

pub(crate) fn format(json: &CStr, color: bool) -> Result<String, Error> {
    initialize();
    // SAFETY: The runtime is initialized.
    unsafe {
        read(recheck_sys::recheck_diagnostics_format(
            json.as_ptr(),
            color.into(),
        ))
    }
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

fn call(request: &CStr, token: u64, logger: Option<&mut Logger>) -> Result<DiagnosticsJson, Error> {
    initialize();
    let mut data = logger.map(|logger| LogData {
        logger,
        panic: None,
    });
    let (function, pointer) = match &mut data {
        Some(data) => (
            Some(log as recheck_sys::recheck_logger),
            ptr::from_mut(data).cast(),
        ),
        None => (None, ptr::null_mut()),
    };
    // SAFETY: The runtime is initialized, and the data is of the logger.
    let result = unsafe {
        read(recheck_sys::recheck_check(
            request.as_ptr(),
            token,
            function,
            pointer,
        ))
    };
    if let Some(panic) = data.and_then(|data| data.panic) {
        resume_unwind(panic);
    }
    result
}

unsafe extern "C" fn log(message: *const c_char, length: usize, data: *mut c_void) {
    // SAFETY: `call` gives the data, and the library calls this function only during the check on the same thread.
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
