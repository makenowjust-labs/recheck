use std::fmt;
use std::io;

/// A failure of the library itself, unlike the errors on a pattern, which [`Diagnostics::Unknown`](crate::Diagnostics::Unknown) and [`Rx::Unknown`](crate::Rx::Unknown) have.
#[derive(Debug)]
#[non_exhaustive]
pub enum Error {
    /// The thread of the check or the repair does not start.
    Thread(io::Error),
    /// The library has no memory for the response.
    OutOfMemory,
    /// The library rejects the input (e.g. a parameter is out of range), or fails unexpectedly.
    Library(String),
    /// The JSON is invalid, or not of the type to read.
    Json(serde_json::Error),
}

impl fmt::Display for Error {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Thread(error) => write!(f, "the thread of recheck does not start: {error}"),
            Self::OutOfMemory => write!(f, "no memory for the response"),
            Self::Library(message) => write!(f, "{message}"),
            Self::Json(error) => write!(f, "unexpected JSON: {error}"),
        }
    }
}

impl std::error::Error for Error {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::Thread(error) => Some(error),
            Self::Json(error) => Some(error),
            Self::OutOfMemory | Self::Library(_) => None,
        }
    }
}

#[cfg(test)]
mod tests {
    use std::error::Error as _;

    use super::*;

    #[test]
    fn message_and_source() {
        let json = serde_json::from_str::<()>("{").unwrap_err();
        let json_message = json.to_string();
        for (error, message, source) in [
            (
                Error::Thread(io::Error::other("foo")),
                "the thread of recheck does not start: foo",
                Some("foo"),
            ),
            (Error::OutOfMemory, "no memory for the response", None),
            (Error::Library("foo".to_owned()), "foo", None),
            (
                Error::Json(json),
                &format!("unexpected JSON: {json_message}"),
                Some(json_message.as_str()),
            ),
        ] {
            assert_eq!(error.to_string(), message);
            assert_eq!(
                error.source().map(|source| source.to_string()).as_deref(),
                source
            );
        }
    }
}
