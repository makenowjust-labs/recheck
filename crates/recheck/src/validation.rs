//! The checks of the values that depend on others in JSON, which the library also does on formatting.

use crate::{
    AttackPattern, AttackString, ComparisonKind, Diagnostics, Edit, Hotspot, RefutedAttack,
    RepairedSource, Rx, UnitMode, UpperBound,
};

type Result<T = ()> = std::result::Result<T, String>;

pub(crate) fn validate_diagnostics(diagnostics: &Diagnostics) -> Result {
    match diagnostics {
        Diagnostics::Safe(d) => {
            validate_upper_bound(&d.upper_bound, &d.source)?;
            validate_refuted_attacks(&d.refuted_attacks, &d.source, d.unit_mode)
        }
        Diagnostics::Vulnerable(d) => {
            validate_attack(&d.attack, d.unit_mode)?;
            validate_hotspots(&d.hotspot, &d.source)?;
            validate_upper_bound(&d.upper_bound, &d.source)?;
            validate_refuted_attacks(&d.refuted_attacks, &d.source, d.unit_mode)
        }
        Diagnostics::Unknown(d) => {
            validate_upper_bound(&d.upper_bound, &d.source)?;
            // There are no refuted attacks without the unit mode.
            d.unit_mode.map_or(Ok(()), |unit_mode| {
                validate_refuted_attacks(&d.refuted_attacks, &d.source, unit_mode)
            })
        }
    }
}

pub(crate) fn validate_rx(rx: &Rx) -> Result {
    let Rx::Repaired(rx) = rx else { return Ok(()) };
    validate_edits(&rx.edits, &rx.source)?;
    let ComparisonKind::Different(counterexample) = &rx.comparison.kind else {
        return Ok(());
    };
    let length = units(&counterexample.input, rx.unit_mode)?.len();
    let matches = [&counterexample.original, &counterexample.repaired];
    for captures in matches.into_iter().flatten() {
        if captures.len() != rx.comparison.kept.len() {
            return Err(format!(
                "captures other than the kept ones: {} for {}",
                captures.len(),
                rx.comparison.kept.len()
            ));
        }
        for range in captures.iter().flatten() {
            if range.start > range.end || range.end > length {
                return Err(format!(
                    "capture out of the input: {}-{}",
                    range.start, range.end
                ));
            }
        }
    }
    Ok(())
}

/// Checks that the changes of each edit are in the source before it, in the order.
fn validate_edits(edits: &[Edit], source: &str) -> Result {
    let mut length = source.encode_utf16().count();
    for edit in edits {
        let (mut position, mut edited) = (0, 0);
        for change in &edit.changes {
            let range = change.utf16_range();
            if range.start < position || range.start > range.end || range.end > length {
                return Err(format!(
                    "change out of the source or not in the order: {}-{}",
                    range.start, range.end
                ));
            }
            edited += range.start - position + utf16_length(&change.text);
            position = range.end;
        }
        length = edited + length - position;
    }
    Ok(())
}

fn utf16_length(source: &RepairedSource) -> usize {
    match source {
        RepairedSource::Text(text) => text.encode_utf16().count(),
        RepairedSource::Units(units) => units.len(),
    }
}

fn validate_upper_bound(upper_bound: &Option<UpperBound>, source: &str) -> Result {
    upper_bound
        .as_ref()
        .map_or(Ok(()), |bound| validate_hotspots(&bound.hotspot, source))
}

fn validate_refuted_attacks(
    attacks: &[RefutedAttack],
    source: &str,
    unit_mode: UnitMode,
) -> Result {
    attacks.iter().try_for_each(|refuted| {
        validate_attack(&refuted.attack, unit_mode)?;
        validate_hotspots(&refuted.hotspot, source)
    })
}

fn validate_hotspots(hotspots: &[Hotspot], source: &str) -> Result {
    let length = source.encode_utf16().count();
    let mut ranges = Vec::new();
    for range in hotspots.iter().map(Hotspot::utf16_range) {
        if range.start > range.end || range.end > length {
            return Err(format!(
                "hotspot out of the source: {}-{}",
                range.start, range.end
            ));
        }
        ranges.push((range.start, range.end));
    }
    ranges.sort_unstable();
    ranges.dedup();
    if ranges.windows(2).any(|pair| pair[0].1 > pair[1].0) {
        return Err("overlapping hotspots".to_owned());
    }
    Ok(())
}

/// Checks that the attack string is one of the unit mode for any repeat count.
fn validate_attack(attack: &AttackPattern, unit_mode: UnitMode) -> Result {
    let mut parts = Vec::new();
    for pump in &attack.pumps {
        parts.push((units(&pump.prefix, unit_mode)?, false));
        parts.push((units(&pump.pump, unit_mode)?, true));
    }
    parts.push((units(&attack.suffix, unit_mode)?, false));

    if unit_mode != UnitMode::Utf16CodePoint {
        return Ok(());
    }
    // Whether the unit before the next part may be a high surrogate.
    let mut after_high = false;
    for (part, is_pump) in &parts {
        let (Some(&first), Some(&last)) = (part.first(), part.last()) else {
            continue;
        };
        let may_follow_high = after_high || *is_pump && is_high_surrogate(last);
        if may_follow_high && is_low_surrogate(first) {
            return Err("a high surrogate followed by a low surrogate in the attack".to_owned());
        }
        after_high = is_high_surrogate(last) || *is_pump && after_high;
    }
    Ok(())
}

/// Returns the units of the unit mode, or an error if they are not a string of the mode.
fn units(string: &AttackString, unit_mode: UnitMode) -> Result<Vec<u32>> {
    let units: Vec<u32> = match string {
        AttackString::Text(text) if unit_mode == UnitMode::Utf16 => {
            text.encode_utf16().map(u32::from).collect()
        }
        AttackString::Text(text) => text.chars().map(u32::from).collect(),
        AttackString::Units(units) => units.clone(),
    };
    let contains = |unit: u32| match unit_mode {
        UnitMode::Utf16 => unit <= 0xffff,
        UnitMode::Utf16CodePoint | UnitMode::CodePoint => unit <= 0x10ffff,
        UnitMode::ScalarValue => char::from_u32(unit).is_some(),
        UnitMode::Byte => unit <= 0xff,
    };
    if let Some(unit) = units.iter().find(|&&unit| !contains(unit)) {
        return Err(format!("invalid unit in {unit_mode:?}: {unit:X}"));
    }
    // They are one code point in this mode.
    let has_pair = units
        .windows(2)
        .any(|pair| is_high_surrogate(pair[0]) && is_low_surrogate(pair[1]));
    if unit_mode == UnitMode::Utf16CodePoint && has_pair {
        return Err(format!(
            "invalid units in {unit_mode:?}: a high surrogate followed by a low surrogate"
        ));
    }
    Ok(units)
}

fn is_high_surrogate(unit: u32) -> bool {
    (0xd800..=0xdbff).contains(&unit)
}

fn is_low_surrogate(unit: u32) -> bool {
    (0xdc00..=0xdfff).contains(&unit)
}

#[cfg(test)]
mod tests {
    use crate::{Diagnostics, Rx};

    fn is_valid_rx(unit_mode: &str, input: &str, original: &str) -> bool {
        let comparison = format!(
            r#"{{"kind": "different", "requested": [0], "kept": [0], "input": {input}, "original": {original}, "repaired": null}}"#
        );
        parses_rx(unit_mode, "[]", &comparison)
    }

    fn parses_rx(unit_mode: &str, edits: &str, comparison: &str) -> bool {
        let json = format!(
            r#"{{
                "source": "😀a", "flags": "", "dialect": {{"name": "javascript"}}, "status": "repaired",
                "unitMode": "{unit_mode}", "usage": "match", "repaired": "a", "edits": {edits},
                "complexity": {{"type": "linear", "summary": "linear", "isFuzz": false}},
                "isTimeout": false, "comparison": {comparison}
            }}"#
        );
        serde_json::from_str::<Rx>(&json).is_ok()
    }

    fn is_valid_diagnostics(unit_mode: &str, pump: &str, suffix: &str, hotspot: &str) -> bool {
        let attack = attack(pump, suffix);
        let json = format!(
            r#"{{
                "source": "😀a", "flags": "", "dialect": {{"name": "javascript"}}, "status": "vulnerable",
                "unitMode": "{unit_mode}", "usage": "match", {attack}, "hotspot": {hotspot},
                "runtimeAttack": null, "upperBound": null, "refutedAttacks": [], "warnings": [],
                "checker": "automaton"
            }}"#
        );
        serde_json::from_str::<Diagnostics>(&json).is_ok()
    }

    fn attack(pump: &str, suffix: &str) -> String {
        format!(
            r#""complexity": {{"type": "exponential", "summary": "exponential", "isFuzz": false}},
            "attack": {{
                "pumps": [{{"prefix": "", "pump": {pump}, "bias": 0}}],
                "suffix": {suffix}, "base": 1, "string": "", "pattern": ""
            }}"#
        )
    }

    #[test]
    fn changes_in_source() {
        let change = |start: usize, end: usize, text: &str| {
            format!(r#"{{"start": {start}, "end": {end}, "text": {text}}}"#)
        };
        for (edits, expected) in [
            (
                vec![vec![change(0, 2, r#""""#), change(2, 3, r#""""#)]],
                true,
            ),
            (vec![vec![change(3, 3, r#""""#)]], true),
            (vec![vec![change(3, 4, r#""""#)]], false),
            (vec![vec![change(2, 1, r#""""#)]], false),
            (
                vec![vec![change(2, 3, r#""""#), change(0, 1, r#""""#)]],
                false,
            ),
            // The positions of an edit are in the source after the edits before it.
            (
                vec![
                    vec![change(0, 1, r#""😀""#), change(1, 2, "[97, 55296]")],
                    vec![change(4, 5, r#""""#)],
                ],
                true,
            ),
            (
                vec![vec![change(0, 2, r#""""#)], vec![change(1, 2, r#""""#)]],
                false,
            ),
        ] {
            let edits: Vec<_> = edits
                .iter()
                .map(|changes| format!(r#"{{"changes": [{}]}}"#, changes.join(",")))
                .collect();
            let edits = format!("[{}]", edits.join(","));
            assert_eq!(
                parses_rx(
                    "utf16",
                    &edits,
                    r#"{"kind": "same", "requested": [0], "kept": [0]}"#
                ),
                expected,
                "{edits}"
            );
        }
    }

    #[test]
    fn capture_in_input() {
        for (unit_mode, input, length) in [
            ("utf16", r#""😀""#, 2),
            ("utf16-code-point", r#""😀""#, 1),
            ("code-point", "[55296, 56320]", 2),
            ("scalar-value", r#""😀""#, 1),
            ("byte", "[240, 159]", 2),
        ] {
            assert!(is_valid_rx(unit_mode, input, &format!("[[0, {length}]]")));
            let out = format!("[[0, {}]]", length + 1);
            assert!(!is_valid_rx(unit_mode, input, &out), "{unit_mode}");
        }
    }

    #[test]
    fn captures_of_kept() {
        for (original, expected) in [
            ("null", true),
            ("[null]", true),
            ("[]", false),
            ("[[0, 1], null]", false),
        ] {
            assert_eq!(
                is_valid_rx("utf16", r#""a""#, original),
                expected,
                "{original}"
            );
        }
    }

    #[test]
    fn reversed_capture() {
        assert!(!is_valid_rx("utf16", r#""ab""#, "[[2, 1]]"));
    }

    #[test]
    fn unit_out_of_mode() {
        for (unit_mode, unit) in [
            ("utf16", 0x10000),
            ("utf16-code-point", 0x110000),
            ("code-point", 0x110000),
            ("scalar-value", 0xd800),
            ("byte", 0x100),
        ] {
            assert!(
                !is_valid_rx(unit_mode, &format!("[{unit}]"), "null"),
                "{unit_mode}"
            );
        }
        assert!(!is_valid_rx("byte", r#""あ""#, "null"));
    }

    #[test]
    fn surrogate_pair_in_input() {
        for (unit_mode, expected) in [
            ("utf16", true),
            ("utf16-code-point", false),
            ("code-point", true),
        ] {
            assert_eq!(
                is_valid_rx(unit_mode, "[55296, 56320]", "null"),
                expected,
                "{unit_mode}"
            );
        }
        assert!(is_valid_rx("utf16-code-point", "[56320, 55296]", "null"));
    }

    #[test]
    fn hotspot() {
        let spot = |start: usize, end: usize| {
            format!(r#"{{"start": {start}, "end": {end}, "temperature": "hot"}}"#)
        };
        for (spots, expected) in [
            (vec![spot(0, 2), spot(2, 3)], true),
            (vec![spot(2, 3), spot(0, 2), spot(2, 3)], true),
            (vec![spot(2, 4)], false),
            (vec![spot(2, 1)], false),
            (vec![spot(0, 2), spot(1, 3)], false),
        ] {
            let hotspot = format!("[{}]", spots.join(","));
            assert_eq!(
                is_valid_diagnostics("utf16", r#""a""#, r#""b""#, &hotspot),
                expected,
                "{hotspot}"
            );
        }
    }

    #[test]
    fn refuted_attack() {
        for (pump, end, expected) in [
            (r#""a""#, 1, true),
            ("[65536]", 1, false),
            (r#""a""#, 2, false),
        ] {
            let attack = attack(pump, r#""b""#);
            let json = format!(
                r#"{{
                    "source": "a", "flags": "", "dialect": {{"name": "javascript"}}, "status": "unknown",
                    "unitMode": "utf16", "usage": "match", "error": {{"kind": "runtime-attacks-refuted"}},
                    "upperBound": null, "warnings": [], "checker": "automaton",
                    "refutedAttacks": [{{
                        {attack}, "hotspot": [{{"start": 0, "end": {end}, "temperature": "hot"}}],
                        "runtimeAttack": {{
                            "runtime": "node", "timeout": null, "result": {{"kind": "timeout"}}, "isConfirmed": false
                        }}
                    }}]
                }}"#
            );
            let diagnostics = serde_json::from_str::<Diagnostics>(&json);
            assert_eq!(diagnostics.is_ok(), expected, "{diagnostics:?}");
        }
    }

    #[test]
    fn split_surrogate_pair() {
        for (pump, suffix, expected) in [
            ("[55296]", "[97]", true),
            ("[55296]", "[56320]", false),
            ("[55296, 56320]", "[97]", false),
            ("[56320, 55296]", "[97]", false),
        ] {
            assert_eq!(
                is_valid_diagnostics("utf16-code-point", pump, suffix, "[]"),
                expected,
                "{pump} {suffix}"
            );
            assert!(is_valid_diagnostics("code-point", pump, suffix, "[]"));
        }
    }
}
