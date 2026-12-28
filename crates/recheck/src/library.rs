//! The safe calls of the C interface.

use std::ffi::{CStr, CString};
use std::sync::{Arc, Once};
use std::thread;

use serde::{Deserialize, Serialize};

use crate::codec;
use crate::{Diagnostics, Error, Parameters};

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

#[derive(Serialize)]
struct Request<'a> {
    source: &'a str,
    flags: &'a str,
    params: &'a Parameters,
}

#[derive(Deserialize)]
#[serde(rename_all = "lowercase")]
enum Response {
    Result(Box<Diagnostics>),
    Error {
        #[serde(deserialize_with = "codec::deserialize_string")]
        message: String,
    },
}

pub(crate) fn check(
    source: &str,
    flags: &str,
    params: &Parameters,
    token: Option<&CancellationToken>,
) -> Result<Diagnostics, Error> {
    let request = Request {
        source,
        flags,
        params,
    };
    let request = serde_json::to_string(&request).expect("the request is always valid JSON");
    let request = CString::new(request).expect("JSON has no NUL");
    let token = token.map_or(0, |token| token.0.0);

    let response = thread::scope(|scope| {
        thread::Builder::new()
            .name("recheck".to_owned())
            .stack_size(STACK_SIZE)
            .spawn_scoped(scope, || call(&request, token))
            .map_err(Error::Thread)?
            .join()
            .unwrap_or_else(|panic| std::panic::resume_unwind(panic))
    })?;

    match serde_json::from_slice(&response).map_err(Error::Response)? {
        Response::Result(mut diagnostics) => {
            diagnostics.convert_hotspots(source);
            Ok(*diagnostics)
        }
        Response::Error { message } => Err(Error::Library(message)),
    }
}

fn call(request: &CStr, token: u64) -> Result<Vec<u8>, Error> {
    initialize();
    // SAFETY: The runtime is initialized, and the response is a string in C until it is freed.
    unsafe {
        let response = recheck_sys::recheck_check(request.as_ptr(), token);
        if response.is_null() {
            return Err(Error::OutOfMemory);
        }
        let result = CStr::from_ptr(response).to_bytes().to_owned();
        recheck_sys::recheck_free(response);
        Ok(result)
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
