use std::ops::Range;
use std::time::Duration;

use serde::Deserialize;

use crate::Dialect;
use crate::codec;

/// What a check reports about a pattern: the evidence for judging its ReDoS risk, not a final verdict.
#[derive(Clone, Debug, PartialEq, Deserialize)]
#[serde(try_from = "Utf16Diagnostics")]
#[allow(clippy::large_enum_variant)]
pub enum Diagnostics {
    /// The checking found no attack string within its limits.
    Safe(SafeDiagnostics),
    /// The checking found an attack string.
    Vulnerable(VulnerableDiagnostics),
    /// The checking could not finish because of an error, so it gives no evidence either way.
    Unknown(UnknownDiagnostics),
}

/// Diagnostics in JSON, whose hotspots have the ranges of the UTF-16 code units.
#[derive(Deserialize)]
#[serde(tag = "status", rename_all = "lowercase")]
#[allow(clippy::large_enum_variant)]
enum Utf16Diagnostics {
    Safe(SafeDiagnostics),
    Vulnerable(VulnerableDiagnostics),
    Unknown(UnknownDiagnostics),
}

impl TryFrom<Utf16Diagnostics> for Diagnostics {
    type Error = String;

    fn try_from(mut diagnostics: Utf16Diagnostics) -> Result<Self, String> {
        let (source, hotspot, upper_bound, refuted_attacks) = match &mut diagnostics {
            Utf16Diagnostics::Safe(d) => {
                (&d.source, None, &mut d.upper_bound, &mut d.refuted_attacks)
            }
            Utf16Diagnostics::Vulnerable(d) => (
                &d.source,
                Some(&mut d.hotspot),
                &mut d.upper_bound,
                &mut d.refuted_attacks,
            ),
            Utf16Diagnostics::Unknown(d) => {
                (&d.source, None, &mut d.upper_bound, &mut d.refuted_attacks)
            }
        };
        let spots = hotspot
            .into_iter()
            .chain(upper_bound.iter_mut().map(|bound| &mut bound.hotspot))
            .chain(refuted_attacks.iter_mut().map(|attack| &mut attack.hotspot))
            .flatten();

        // The characters of the UTF-16 code units, where a range within a surrogate pair takes the whole character.
        let chars: Vec<Range<usize>> = source
            .char_indices()
            .flat_map(|(i, c)| std::iter::repeat_n(i..i + c.len_utf8(), c.len_utf16()))
            .collect();
        for spot in spots {
            let range = &spot.range;
            let units = chars
                .get(range.clone())
                .ok_or_else(|| format!("the hotspot {range:?} is out of the source"))?;
            let start = chars.get(range.start).map_or(source.len(), |c| c.start);
            spot.range = start..units.last().map_or(start, |c| c.end);
        }

        Ok(match diagnostics {
            Utf16Diagnostics::Safe(d) => Self::Safe(d),
            Utf16Diagnostics::Vulnerable(d) => Self::Vulnerable(d),
            Utf16Diagnostics::Unknown(d) => Self::Unknown(d),
        })
    }
}

#[derive(Clone, Debug, PartialEq, Deserialize)]
#[serde(rename_all = "camelCase")]
#[non_exhaustive]
pub struct SafeDiagnostics {
    #[serde(deserialize_with = "codec::deserialize_string")]
    pub source: String,
    pub flags: String,
    pub dialect: Dialect,
    pub unit_mode: UnitMode,
    pub usage: Usage,
    pub complexity: SafeComplexity,
    pub upper_bound: Option<UpperBound>,
    pub refuted_attacks: Vec<RefutedAttack>,
    pub checker: UsedChecker,
}

#[derive(Clone, Debug, PartialEq, Deserialize)]
#[serde(rename_all = "camelCase")]
#[non_exhaustive]
pub struct VulnerableDiagnostics {
    #[serde(deserialize_with = "codec::deserialize_string")]
    pub source: String,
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
    pub checker: UsedChecker,
}

#[derive(Clone, Debug, PartialEq, Deserialize)]
#[serde(rename_all = "camelCase")]
#[non_exhaustive]
pub struct UnknownDiagnostics {
    #[serde(deserialize_with = "codec::deserialize_string")]
    pub source: String,
    pub flags: String,
    pub dialect: Dialect,
    /// The unit mode of the pattern, or `None` if the error happened on parsing the pattern.
    pub unit_mode: Option<UnitMode>,
    /// The usage that the pattern is checked for, or `None` if the error happened on parsing the pattern.
    pub usage: Option<Usage>,
    pub error: ErrorKind,
    pub upper_bound: Option<UpperBound>,
    pub refuted_attacks: Vec<RefutedAttack>,
    pub checker: Option<UsedChecker>,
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
#[serde(from = "Spot")]
#[non_exhaustive]
pub struct Hotspot {
    /// The range of the bytes in the source.
    pub range: Range<usize>,
    pub temperature: Temperature,
}

/// A hotspot in JSON, whose range is of the UTF-16 code units.
#[derive(Deserialize)]
struct Spot {
    start: usize,
    end: usize,
    temperature: Temperature,
}

impl From<Spot> for Hotspot {
    fn from(
        Spot {
            start,
            end,
            temperature,
        }: Spot,
    ) -> Self {
        Self {
            range: start..end,
            temperature,
        }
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

/// A part of an attack string.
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

/// The error that the checking could not finish because of.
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
