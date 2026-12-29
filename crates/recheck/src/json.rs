use std::ffi::CString;
use std::fmt;
use std::str::FromStr;

use serde::{Deserialize, Serialize};
use serde_json::value::RawValue;

use crate::library;
use crate::{Diagnostics, Error};

/// [`Diagnostics`] in JSON, which is the same as the output of the CLI with `--json`.
///
/// ```
/// # use recheck::{DiagnosticsJson, Parameters, Status, check};
/// let json = check("^(a|a)*$", "", &Parameters::default())?;
/// assert_eq!(json.status()?, Status::Vulnerable);
/// println!("{}", json.format(false)?);
/// let diagnostics = json.parse()?;
///
/// let saved = json.to_string();
/// let json: DiagnosticsJson = saved.parse()?;
/// # Ok::<(), recheck::Error>(())
/// ```
#[derive(Clone, Debug, Serialize, Deserialize)]
#[serde(transparent)]
pub struct DiagnosticsJson(Box<RawValue>);

impl DiagnosticsJson {
    pub fn as_str(&self) -> &str {
        self.0.get()
    }

    /// Returns the status without parsing the other fields.
    pub fn status(&self) -> Result<Status, Error> {
        #[derive(Deserialize)]
        struct Fields {
            status: Status,
        }

        let fields: Fields = serde_json::from_str(self.as_str()).map_err(Error::Json)?;
        Ok(fields.status)
    }

    pub fn parse(&self) -> Result<Diagnostics, Error> {
        serde_json::from_str(self.as_str()).map_err(Error::Json)
    }

    /// Returns the text that the CLI shows, which highlights the hotspots by escape sequences if `color` is `true`.
    pub fn format(&self, color: bool) -> Result<String, Error> {
        let json = CString::new(self.as_str()).expect("JSON has no NUL");
        library::format(&json, color)
    }
}

impl fmt::Display for DiagnosticsJson {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.as_str())
    }
}

/// It rejects only a string that is not JSON, and the methods of [`DiagnosticsJson`] reject JSON that is not of diagnostics.
impl FromStr for DiagnosticsJson {
    type Err = Error;

    fn from_str(json: &str) -> Result<Self, Error> {
        serde_json::from_str(json).map_err(Error::Json)
    }
}

/// The variant of [`Diagnostics`].
#[derive(Clone, Copy, Debug, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "lowercase")]
pub enum Status {
    Safe,
    Vulnerable,
    Unknown,
}
