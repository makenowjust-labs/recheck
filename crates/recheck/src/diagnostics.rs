use std::ops::Range;
use std::time::Duration;

use serde::Deserialize;

use crate::Dialect;
use crate::{codec, validation};

/// What a check reports about a pattern: the evidence for judging its ReDoS risk, not a final verdict.
#[derive(Clone, Debug, PartialEq, Deserialize)]
#[serde(try_from = "UncheckedDiagnostics")]
#[allow(clippy::large_enum_variant)]
pub enum Diagnostics {
    /// The checking found no attack string within its limits.
    Safe(SafeDiagnostics),
    /// The checking found an attack string.
    Vulnerable(VulnerableDiagnostics),
    /// The checking could not finish because of an error, so it gives no evidence either way.
    Unknown(UnknownDiagnostics),
}

/// [`Diagnostics`] in JSON whose attack strings may not be of the unit mode, and whose hotspots may be out of the source.
#[derive(Deserialize)]
#[serde(tag = "status", rename_all = "lowercase")]
#[allow(clippy::large_enum_variant)]
enum UncheckedDiagnostics {
    Safe(SafeDiagnostics),
    Vulnerable(VulnerableDiagnostics),
    Unknown(UnknownDiagnostics),
}

impl TryFrom<UncheckedDiagnostics> for Diagnostics {
    type Error = String;

    fn try_from(diagnostics: UncheckedDiagnostics) -> Result<Self, String> {
        let diagnostics = match diagnostics {
            UncheckedDiagnostics::Safe(diagnostics) => Self::Safe(diagnostics),
            UncheckedDiagnostics::Vulnerable(diagnostics) => Self::Vulnerable(diagnostics),
            UncheckedDiagnostics::Unknown(diagnostics) => Self::Unknown(diagnostics),
        };
        validation::validate_diagnostics(&diagnostics)?;
        Ok(diagnostics)
    }
}

#[derive(Clone, Debug, PartialEq, Deserialize)]
#[serde(rename_all = "camelCase")]
#[non_exhaustive]
pub struct SafeDiagnostics {
    #[serde(deserialize_with = "codec::deserialize_string")]
    pub source: String,
    #[serde(deserialize_with = "codec::deserialize_string")]
    pub flags: String,
    pub dialect: Dialect,
    pub unit_mode: UnitMode,
    pub usage: Usage,
    pub complexity: SafeComplexity,
    pub upper_bound: Option<UpperBound>,
    pub refuted_attacks: Vec<RefutedAttack>,
    pub warnings: Vec<Warning>,
    pub checker: UsedChecker,
}

#[derive(Clone, Debug, PartialEq, Deserialize)]
#[serde(rename_all = "camelCase")]
#[non_exhaustive]
pub struct VulnerableDiagnostics {
    #[serde(deserialize_with = "codec::deserialize_string")]
    pub source: String,
    #[serde(deserialize_with = "codec::deserialize_string")]
    pub flags: String,
    pub dialect: Dialect,
    pub unit_mode: UnitMode,
    pub usage: Usage,
    pub complexity: VulnerableComplexity,
    pub attack: AttackPattern,
    pub hotspot: Vec<Hotspot>,
    /// The run of the attack string on the real regex engine, or `None` if it is not run.
    pub runtime_attack: Option<RuntimeAttack>,
    pub upper_bound: Option<UpperBound>,
    pub refuted_attacks: Vec<RefutedAttack>,
    pub warnings: Vec<Warning>,
    pub checker: UsedChecker,
}

#[derive(Clone, Debug, PartialEq, Deserialize)]
#[serde(rename_all = "camelCase")]
#[non_exhaustive]
pub struct UnknownDiagnostics {
    #[serde(deserialize_with = "codec::deserialize_string")]
    pub source: String,
    #[serde(deserialize_with = "codec::deserialize_string")]
    pub flags: String,
    pub dialect: Dialect,
    /// The unit mode of the pattern, or `None` if the error happened on parsing the pattern.
    pub unit_mode: Option<UnitMode>,
    /// The usage that the pattern is checked for, or `None` if the error happened on parsing the pattern.
    pub usage: Option<Usage>,
    pub error: ErrorKind,
    pub upper_bound: Option<UpperBound>,
    pub refuted_attacks: Vec<RefutedAttack>,
    pub warnings: Vec<Warning>,
    pub checker: Option<UsedChecker>,
}

/// What the checking could not do as the parameters tell, though it finished.
#[derive(Clone, Debug, PartialEq, Eq, Deserialize)]
#[serde(tag = "kind", rename_all = "kebab-case")]
#[non_exhaustive]
pub enum Warning {
    /// The runtime attack is not run, since it does not support the pattern.
    RuntimeAttackUnsupported { message: String },
    /// An attack is left out, since its string is longer than
    /// [`max_runtime_attack_string_size`](crate::Parameters::max_runtime_attack_string_size).
    AttackStringTooLong { message: String },
}

/// The unit of the attack strings.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "kebab-case")]
#[non_exhaustive]
pub enum UnitMode {
    /// UTF-16 code units.
    Utf16,
    /// Code points read from UTF-16, where a lone surrogate is a code point.
    Utf16CodePoint,
    /// Code points, where the surrogates are ordinary code points in any order.
    CodePoint,
    /// Unicode scalar values.
    ScalarValue,
    /// Bytes.
    Byte,
}

/// How a program uses the pattern, which the pattern is checked for.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "kebab-case")]
#[non_exhaustive]
pub enum Usage {
    Match,
    PrefixMatch,
    FullMatch,
    MatchLoop,
    ContiguousMatchLoop,
}

/// The checker that gave the diagnostics.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "lowercase")]
pub enum UsedChecker {
    Automaton,
    Fuzz,
}

#[derive(Clone, Debug, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "camelCase")]
#[non_exhaustive]
pub struct SafeComplexity {
    #[serde(rename = "type")]
    pub kind: SafeComplexityKind,
    pub summary: String,
    pub is_fuzz: bool,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "lowercase")]
pub enum SafeComplexityKind {
    Constant,
    Linear,
    /// The fuzz checker found no attack string.
    Safe,
}

#[derive(Clone, Debug, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "camelCase")]
#[non_exhaustive]
pub struct VulnerableComplexity {
    #[serde(flatten)]
    pub kind: VulnerableComplexityKind,
    pub summary: String,
    pub is_fuzz: bool,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Deserialize)]
#[serde(tag = "type", rename_all = "lowercase")]
pub enum VulnerableComplexityKind {
    Polynomial { degree: i32 },
    Exponential,
}

/// The upper bound of the matching time complexity that the fuzz checker finds before fuzzing.
#[derive(Clone, Debug, PartialEq, Eq, Deserialize)]
#[non_exhaustive]
pub struct UpperBound {
    pub complexity: UpperBoundComplexity,
    /// The hotspot of the worst attack string of the bound, which is empty if the bound is linear.
    pub hotspot: Vec<Hotspot>,
}

#[derive(Clone, Debug, PartialEq, Eq, Deserialize)]
#[non_exhaustive]
pub struct UpperBoundComplexity {
    #[serde(flatten)]
    pub kind: UpperBoundComplexityKind,
    pub summary: String,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Deserialize)]
#[serde(tag = "type", rename_all = "lowercase")]
pub enum UpperBoundComplexityKind {
    Linear,
    Polynomial { degree: i32 },
    Exponential,
}

/// A part of the pattern that the matching goes through on the attack string.
#[derive(Clone, Debug, PartialEq, Eq, Deserialize)]
#[non_exhaustive]
pub struct Hotspot {
    start: usize,
    end: usize,
    pub temperature: Temperature,
}

impl Hotspot {
    /// Returns the range in the source, counted in UTF-16 code units.
    pub fn utf16_range(&self) -> Range<usize> {
        self.start..self.end
    }

    /// Returns the range in the source, counted in bytes, or `None` if it is empty or out of the source.
    ///
    /// The range has the whole character even if the hotspot has only one half of its surrogate pair.
    pub fn byte_range(&self, source: &str) -> Option<Range<usize>> {
        let mut units = source
            .char_indices()
            .flat_map(|(i, c)| std::iter::repeat_n(i..i + c.len_utf8(), c.len_utf16()));
        let first = units.nth(self.start)?;
        let end = match self.end.checked_sub(self.start + 1)? {
            0 => first.end,
            rest => units.nth(rest - 1)?.end,
        };
        Some(first.start..end)
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "lowercase")]
pub enum Temperature {
    /// The part is in a loop that the matching repeats, which causes the explosion.
    Hot,
    /// The part is between two such loops.
    Warm,
    /// The matching only goes through the part.
    Cold,
}

/// The attack string `prefix + pump.repeat(base + bias) + ... + suffix`.
#[derive(Clone, Debug, PartialEq, Eq, Deserialize)]
#[non_exhaustive]
pub struct AttackPattern {
    pub pumps: Vec<Pump>,
    pub suffix: AttackString,
    pub base: i32,
    /// The whole attack string.
    pub string: AttackString,
    /// An expression evaluating to the attack string in the host language of the dialect.
    pub pattern: String,
}

#[derive(Clone, Debug, PartialEq, Eq, Deserialize)]
#[non_exhaustive]
pub struct Pump {
    pub prefix: AttackString,
    pub pump: AttackString,
    pub bias: i32,
}

/// A part of an attack string, or the input of a [`Counterexample`](crate::Counterexample).
#[derive(Clone, Debug, PartialEq, Eq, Deserialize)]
#[serde(untagged)]
pub enum AttackString {
    Text(String),
    /// The units of the unit mode that are not text, which have a surrogate or a byte above `0x7F`.
    Units(Vec<u32>),
}

/// An attack that the runtime-attack verification refuted before the result.
#[derive(Clone, Debug, PartialEq, Deserialize)]
#[serde(rename_all = "camelCase")]
#[non_exhaustive]
pub struct RefutedAttack {
    pub complexity: VulnerableComplexity,
    pub attack: AttackPattern,
    pub hotspot: Vec<Hotspot>,
    pub runtime_attack: RuntimeAttack,
}

/// A run of the attack string on the real regex engine of the dialect.
#[derive(Clone, Debug, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "camelCase")]
#[non_exhaustive]
pub struct RuntimeAttack {
    /// The runtime name and version.
    pub runtime: String,
    /// The timeout of the matching, or `None` if it is infinite.
    #[serde(deserialize_with = "codec::deserialize_optional_duration")]
    pub timeout: Option<Duration>,
    pub result: RuntimeAttackResult,
    /// Whether the engine confirms the attack, or else refutes it.
    pub is_confirmed: bool,
}

/// The result of matching the attack string on the real regex engine.
#[derive(Clone, Debug, PartialEq, Eq, Deserialize)]
#[serde(tag = "kind", rename_all = "kebab-case")]
#[non_exhaustive]
pub enum RuntimeAttackResult {
    /// The matching finished in the time, so the attack is not effective.
    Finish {
        #[serde(deserialize_with = "codec::deserialize_duration")]
        time: Duration,
    },
    /// The matching did not finish in time.
    Timeout,
    /// The engine stopped on its limit of the matching steps, so the attack is effective.
    EngineLimit { message: String },
    /// The engine gave up with an error on the stack depth or the memory, so the attack is not considered effective.
    EngineError { message: String },
}

/// The error that the checking or the repair could not finish because of.
#[derive(Clone, Debug, PartialEq, Eq, Deserialize)]
#[serde(tag = "kind", rename_all = "kebab-case")]
#[non_exhaustive]
pub enum ErrorKind {
    Timeout,
    Cancel,
    /// The pattern is not supported.
    Unsupported {
        #[serde(deserialize_with = "codec::deserialize_string")]
        message: String,
    },
    /// The pattern is invalid.
    Invalid {
        #[serde(deserialize_with = "codec::deserialize_string")]
        message: String,
    },
    /// A number or a name of [`Keep::Captures`](crate::Keep::Captures) refers to no capture.
    InvalidKeep {
        #[serde(deserialize_with = "codec::deserialize_string")]
        message: String,
    },
    /// The runtime-attack verification refuted [`max_refuted_attacks`](crate::Parameters::max_refuted_attacks) attacks.
    RuntimeAttacksRefuted,
    Unexpected {
        #[serde(deserialize_with = "codec::deserialize_string")]
        message: String,
    },
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn runtime_attack() {
        let attack: RuntimeAttack = serde_json::from_str(
            r#"{"runtime": "Node.js", "timeout": null, "result": {"kind": "finish", "time": 12}, "isConfirmed": false}"#,
        )
        .unwrap();
        assert_eq!(attack.timeout, None);
        assert_eq!(
            attack.result,
            RuntimeAttackResult::Finish {
                time: Duration::from_millis(12)
            }
        );
        let attack: RuntimeAttack = serde_json::from_str(
            r#"{"runtime": "PHP", "timeout": 1000, "result": {"kind": "engine-limit", "message": "limit"}, "isConfirmed": true}"#,
        )
        .unwrap();
        assert_eq!(attack.timeout, Some(Duration::from_secs(1)));
        assert_eq!(
            attack.result,
            RuntimeAttackResult::EngineLimit {
                message: "limit".to_owned()
            }
        );
    }

    #[test]
    fn message_with_lone_surrogate() {
        let error: ErrorKind =
            serde_json::from_str(r#"{"kind": "invalid", "message": [97, 55296]}"#).unwrap();
        assert_eq!(
            error,
            ErrorKind::Invalid {
                message: "a\u{fffd}".to_owned()
            }
        );
    }
}
