use std::ffi::CString;
use std::fmt;
use std::str::FromStr;

use serde::de::DeserializeOwned;
use serde::{Deserialize, Serialize};
use serde_json::value::RawValue;

use crate::library;
use crate::{Diagnostics, Error, Rx};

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
        status_of(&self.0)
    }

    pub fn parse(&self) -> Result<Diagnostics, Error> {
        serde_json::from_str(self.as_str()).map_err(Error::Json)
    }

    /// Returns the text that the CLI shows, which highlights the hotspots by escape sequences if `color` is `true`, and lists their spots otherwise.
    pub fn format(&self, color: bool) -> Result<String, Error> {
        let json = CString::new(self.as_str()).expect("JSON has no NUL");
        library::format_diagnostics(&json, color)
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

/// [`Rx`] in JSON, which is the same as the output of `recheck repair --json`.
///
/// ```
/// # use recheck::{RepairParameters, RxJson, RxStatus, repair};
/// let json = repair("^(a+)+$", "", &RepairParameters::default())?;
/// assert_eq!(json.status()?, RxStatus::Repaired);
/// println!("{}", json.format(false)?);
/// let rx = json.parse()?;
///
/// let saved = json.to_string();
/// let json: RxJson = saved.parse()?;
/// # Ok::<(), recheck::Error>(())
/// ```
#[derive(Clone, Debug, Serialize, Deserialize)]
#[serde(transparent)]
pub struct RxJson(Box<RawValue>);

impl RxJson {
    pub fn as_str(&self) -> &str {
        self.0.get()
    }

    /// Returns the status without parsing the other fields.
    pub fn status(&self) -> Result<RxStatus, Error> {
        status_of(&self.0)
    }

    pub fn parse(&self) -> Result<Rx, Error> {
        serde_json::from_str(self.as_str()).map_err(Error::Json)
    }

    /// Returns the text that the CLI shows, which highlights the diff by escape sequences if `color` is `true`, and lists its changes otherwise.
    pub fn format(&self, color: bool) -> Result<String, Error> {
        let json = CString::new(self.as_str()).expect("JSON has no NUL");
        library::format_rx(&json, color)
    }
}

impl fmt::Display for RxJson {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.as_str())
    }
}

/// It rejects only a string that is not JSON, and the methods of [`RxJson`] reject JSON that is not of [`Rx`].
impl FromStr for RxJson {
    type Err = Error;

    fn from_str(json: &str) -> Result<Self, Error> {
        serde_json::from_str(json).map_err(Error::Json)
    }
}

/// The variant of [`Rx`].
#[derive(Clone, Copy, Debug, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "lowercase")]
pub enum RxStatus {
    Safe,
    Repaired,
    Unknown,
}

fn status_of<T: DeserializeOwned>(json: &RawValue) -> Result<T, Error> {
    #[derive(Deserialize)]
    struct Fields<T> {
        status: T,
    }

    let fields: Fields<T> = serde_json::from_str(json.get()).map_err(Error::Json)?;
    Ok(fields.status)
}
