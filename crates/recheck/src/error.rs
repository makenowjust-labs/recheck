use std::fmt;
use std::io;

/// A failure of the library itself, unlike the errors on a pattern, which [`Diagnostics::Unknown`](crate::Diagnostics::Unknown) has.
#[derive(Debug)]
#[non_exhaustive]
pub enum Error {
    /// The thread of the check does not start.
    Thread(io::Error),
    /// The library has no memory for the response.
    OutOfMemory,
    /// The library rejects the request (e.g. a parameter is out of range), or fails unexpectedly.
    Library(String),
    /// The response is not the expected one.
    Response(serde_json::Error),
}

impl fmt::Display for Error {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Thread(error) => write!(f, "the thread of the check does not start: {error}"),
            Self::OutOfMemory => write!(f, "no memory for the response"),
            Self::Library(message) => write!(f, "{message}"),
            Self::Response(error) => write!(f, "unexpected response: {error}"),
        }
    }
}

impl std::error::Error for Error {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::Thread(error) => Some(error),
            Self::Response(error) => Some(error),
            Self::OutOfMemory | Self::Library(_) => None,
        }
    }
}
