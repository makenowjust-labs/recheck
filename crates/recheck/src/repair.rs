use std::ops::Range;

use serde::{Deserialize, Serialize};

use crate::{
    AttackString, Dialect, ErrorKind, Parameters, SafeComplexity, UnitMode, Usage,
    VulnerableComplexity,
};
use crate::{codec, validation};

/// The parameters of [`repair`](crate::repair).
///
/// ```
/// # use recheck::{Keep, RepairParameters, repair};
/// let params = RepairParameters {
///     keep: Keep::MatchRange,
///     ..Default::default()
/// };
/// let json = repair("^(a+)+$", "", &params)?;
/// # Ok::<(), recheck::Error>(())
/// ```
#[derive(Clone, Debug, Default, PartialEq)]
pub struct RepairParameters {
    /// The parameters of the analysis.
    pub parameters: Parameters,
    /// What the repair keeps of the matches.
    pub keep: Keep,
}

/// What a repair keeps of the matches, besides whether the pattern matches.
///
/// The captures that a back-reference or a conditional refers to are kept always.
#[derive(Clone, Debug, Default, PartialEq, Eq, Serialize)]
#[serde(rename_all = "kebab-case")]
pub enum Keep {
    /// The range of the match and every capture.
    #[default]
    All,
    /// The range of the match and the named captures.
    Named,
    /// The range of the match.
    MatchRange,
    /// Only whether the pattern matches.
    Match,
    /// The range of the match and these captures.
    #[serde(untagged)]
    Captures(Vec<CaptureRef>),
}

/// A reference to a capture by its number or its name.
#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
#[serde(untagged)]
pub enum CaptureRef {
    Number(usize),
    Name(String),
}

impl From<usize> for CaptureRef {
    fn from(number: usize) -> Self {
        Self::Number(number)
    }
}

impl From<&str> for CaptureRef {
    fn from(name: &str) -> Self {
        Self::Name(name.to_owned())
    }
}

/// What a repair reports about a pattern: a better pattern for it, and how their matches compare.
#[derive(Clone, Debug, PartialEq, Deserialize)]
#[serde(try_from = "UncheckedRx")]
pub enum Rx {
    /// The checking finds the pattern safe, so it needs no repair.
    Safe(SafeRx),
    /// The repair found a better pattern, which is safe unless its complexity tells otherwise.
    Repaired(RepairedRx),
    /// The repair found no better pattern, or could not finish because of an error.
    Unknown(UnknownRx),
}

/// [`Rx`] in JSON whose changes may be out of the source, and whose captures may be out of the input.
#[derive(Deserialize)]
#[serde(tag = "status", rename_all = "lowercase")]
enum UncheckedRx {
    Safe(SafeRx),
    Repaired(RepairedRx),
    Unknown(UnknownRx),
}

impl TryFrom<UncheckedRx> for Rx {
    type Error = String;

    fn try_from(rx: UncheckedRx) -> Result<Self, String> {
        let rx = match rx {
            UncheckedRx::Safe(rx) => Self::Safe(rx),
            UncheckedRx::Repaired(rx) => Self::Repaired(rx),
            UncheckedRx::Unknown(rx) => Self::Unknown(rx),
        };
        validation::validate_rx(&rx)?;
        Ok(rx)
    }
}

#[derive(Clone, Debug, PartialEq, Deserialize)]
#[non_exhaustive]
pub struct SafeRx {
    #[serde(deserialize_with = "codec::deserialize_string")]
    pub source: String,
    #[serde(deserialize_with = "codec::deserialize_string")]
    pub flags: String,
    pub dialect: Dialect,
}

#[derive(Clone, Debug, PartialEq, Deserialize)]
#[serde(rename_all = "camelCase")]
#[non_exhaustive]
pub struct RepairedRx {
    #[serde(deserialize_with = "codec::deserialize_string")]
    pub source: String,
    #[serde(deserialize_with = "codec::deserialize_string")]
    pub flags: String,
    pub dialect: Dialect,
    pub unit_mode: UnitMode,
    pub usage: Usage,
    /// The source of the repaired pattern, whose flags are the same.
    pub repaired: RepairedSource,
    /// The edits that make the repaired source from the original one in turn.
    pub edits: Vec<Edit>,
    /// The complexity of the repaired pattern.
    pub complexity: Complexity,
    pub comparison: Comparison,
    /// Whether the time ran out before the repair finished, which may have found a better pattern.
    pub is_timeout: bool,
}

#[derive(Clone, Debug, PartialEq, Deserialize)]
#[non_exhaustive]
pub struct UnknownRx {
    #[serde(deserialize_with = "codec::deserialize_string")]
    pub source: String,
    #[serde(deserialize_with = "codec::deserialize_string")]
    pub flags: String,
    pub dialect: Dialect,
    /// The error, or `None` if the repair found no better pattern.
    pub error: Option<ErrorKind>,
}

/// An edit of a source, which makes all of its changes at once.
#[derive(Clone, Debug, PartialEq, Eq, Deserialize)]
#[non_exhaustive]
pub struct Edit {
    /// The changes in the order of their positions, which do not overlap.
    pub changes: Vec<Change>,
}

/// A replacement of a part of the source before the edit by the text.
#[derive(Clone, Debug, PartialEq, Eq, Deserialize)]
#[non_exhaustive]
pub struct Change {
    start: usize,
    end: usize,
    pub text: RepairedSource,
}

impl Change {
    /// Returns the range of the part in the source before the edit, counted in UTF-16 code units.
    pub fn utf16_range(&self) -> Range<usize> {
        self.start..self.end
    }
}

/// The source of a repaired pattern, or a part of it.
#[derive(Clone, Debug, PartialEq, Eq, Deserialize)]
#[serde(untagged)]
pub enum RepairedSource {
    Text(String),
    /// The UTF-16 code units of a source that is not text, which has a lone surrogate.
    ///
    /// Only JSON that another library makes from such a source has it.
    Units(Vec<u16>),
}

impl RepairedSource {
    /// Returns the source, or `None` if it is not text.
    pub fn as_str(&self) -> Option<&str> {
        match self {
            Self::Text(text) => Some(text),
            Self::Units(_) => None,
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Deserialize)]
#[serde(untagged)]
pub enum Complexity {
    Safe(SafeComplexity),
    Vulnerable(VulnerableComplexity),
}

/// How the matches of the repaired pattern compare with the original ones.
#[derive(Clone, Debug, PartialEq, Eq, Deserialize)]
#[non_exhaustive]
pub struct Comparison {
    /// The result, which tells nothing of the captures that are requested but not kept.
    #[serde(flatten)]
    pub kind: ComparisonKind,
    /// The numbers of the captures that [`Keep`] asks for in the original pattern, where `0` is the match.
    pub requested: Vec<usize>,
    /// The numbers of the requested captures that the repair keeps.
    pub kept: Vec<usize>,
}

/// Whether the original and repaired patterns match the same on every input, with the same kept captures.
#[derive(Clone, Debug, PartialEq, Eq, Deserialize)]
#[serde(tag = "kind", rename_all = "lowercase")]
pub enum ComparisonKind {
    Same,
    Different(Counterexample),
    /// The comparison does not support the patterns, or does not finish.
    Unknown,
}

/// The range of each kept capture in the order of [`Comparison::kept`], or `None` for an unset one, counted in the units of the unit mode.
pub type Match = Vec<Option<Range<usize>>>;

/// An input on which the patterns differ, and their matches on it, which are the first ones that differ when the usage repeats the search.
///
/// It is the shortest one unless a kept capture may keep its value over backtracking (e.g. in Java), or is in an iteration that may be empty in Ruby.
#[derive(Clone, Debug, PartialEq, Eq, Deserialize)]
#[non_exhaustive]
pub struct Counterexample {
    pub input: AttackString,
    /// The match of the original pattern, or `None` if it does not match.
    #[serde(deserialize_with = "codec::deserialize_match")]
    pub original: Option<Match>,
    /// The match of the repaired pattern, or `None` if it does not match.
    #[serde(deserialize_with = "codec::deserialize_match")]
    pub repaired: Option<Match>,
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn keep() {
        for (keep, json) in [
            (Keep::All, r#""all""#),
            (Keep::Named, r#""named""#),
            (Keep::MatchRange, r#""match-range""#),
            (Keep::Match, r#""match""#),
            (
                Keep::Captures(vec![1.into(), "year".into()]),
                r#"[1,"year"]"#,
            ),
        ] {
            assert_eq!(serde_json::to_string(&keep).unwrap(), json);
        }
    }

    #[test]
    fn counterexample() {
        let comparison: Comparison = serde_json::from_str(
            r#"{
                "kind": "different", "requested": [0, 1, 2], "kept": [0, 1],
                "input": [97, 55296], "original": [[0, 2], null], "repaired": null
            }"#,
        )
        .unwrap();
        assert_eq!(
            comparison,
            Comparison {
                kind: ComparisonKind::Different(Counterexample {
                    input: AttackString::Units(vec![97, 55296]),
                    original: Some(vec![Some(0..2), None]),
                    repaired: None,
                }),
                requested: vec![0, 1, 2],
                kept: vec![0, 1],
            }
        );
    }
}
