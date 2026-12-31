use std::time::Duration;

use recheck::*;

fn repaired(json: RxJson) -> RepairedRx {
    match json.parse().unwrap() {
        Rx::Repaired(rx) => rx,
        rx => panic!("{rx:?}"),
    }
}

fn unknown(json: RxJson) -> UnknownRx {
    match json.parse().unwrap() {
        Rx::Unknown(rx) => rx,
        rx => panic!("{rx:?}"),
    }
}

#[test]
fn safe() {
    let json = repair("^あ$", "i", &RepairParameters::default()).unwrap();
    let Rx::Safe(rx) = json.parse().unwrap() else {
        panic!("{json}")
    };
    assert_eq!(rx.source, "^あ$");
    assert_eq!(rx.flags, "i");
    assert_eq!(rx.dialect, Dialect::JavaScript);
}

#[test]
fn same() {
    let rx = repaired(repair("^(a+)+$", "", &RepairParameters::default()).unwrap());
    assert_eq!(rx.source, "^(a+)+$");
    assert_eq!(rx.unit_mode, UnitMode::Utf16);
    assert_eq!(rx.usage, Usage::Match);
    assert_eq!(rx.repaired.as_str(), Some("^(a+)$"));
    let [edit] = &rx.edits[..] else {
        panic!("{:?}", rx.edits)
    };
    let [change] = &edit.changes[..] else {
        panic!("{edit:?}")
    };
    assert_eq!(&rx.source[change.utf16_range()], "+");
    assert_eq!(change.text.as_str(), Some(""));
    let Complexity::Safe(complexity) = rx.complexity else {
        panic!("{:?}", rx.complexity)
    };
    assert_eq!(complexity.kind, SafeComplexityKind::Linear);
    assert_eq!(rx.comparison.requested, [0, 1]);
    assert_eq!(rx.comparison.kept, [0, 1]);
    assert_eq!(rx.comparison.kind, ComparisonKind::Same);
    assert!(!rx.is_timeout);
}

#[test]
fn different() {
    let source = r"^\{\s*([^;]+?)\s*\}$";
    let rx = repaired(repair(source, "", &RepairParameters::default()).unwrap());
    let ComparisonKind::Different(counterexample) = rx.comparison.kind else {
        panic!("{:?}", rx.comparison)
    };
    assert_eq!(counterexample.input, AttackString::Text("{\t}".to_owned()));
    assert_eq!(counterexample.original, Some(vec![Some(0..3), Some(1..2)]));
    assert_eq!(counterexample.repaired, None);
}

#[test]
fn keep() {
    let params = RepairParameters {
        keep: Keep::MatchRange,
        ..Default::default()
    };
    let rx = repaired(repair("^(a+)+$", "", &params).unwrap());
    assert_eq!(rx.repaired.as_str(), Some("^(a)+$"));
    assert_eq!(rx.comparison.kept, [0]);
}

#[test]
fn keep_captures() {
    let source = "^(a+)+(b)(?<c>c)$";
    for (captures, kept) in [(vec![2.into()], [0, 2]), (vec!["c".into()], [0, 3])] {
        let params = RepairParameters {
            keep: Keep::Captures(captures),
            ..Default::default()
        };
        assert_eq!(
            repaired(repair(source, "", &params).unwrap())
                .comparison
                .kept,
            kept
        );
    }
}

#[test]
fn invalid_keep() {
    let params = RepairParameters {
        keep: Keep::Captures(vec![2.into()]),
        ..Default::default()
    };
    let rx = unknown(repair("^(a+)+$", "", &params).unwrap());
    assert!(matches!(rx.error, Some(ErrorKind::InvalidKeep { .. })));
}

#[test]
fn keep_less() {
    let rx = repaired(repair("<!--(.*?)-->", "", &RepairParameters::default()).unwrap());
    assert_eq!(rx.comparison.requested, [0, 1]);
    assert_eq!(rx.comparison.kept, [1]);
}

#[test]
fn split_surrogate_pair() {
    let source = r"^😀*\ude00*\ude00*$";
    let json = repair(source, "", &RepairParameters::default()).unwrap();
    let expected = r"^😀*(?!\uDE00)\ude00*\ude00*$";
    let text = json.format(false).unwrap();
    assert!(text.contains(&format!("Repaired  : /{expected}/")));
    assert_eq!(repaired(json).repaired.as_str(), Some(expected));
}

#[test]
fn units_of_repaired_source() {
    let json = repair("^(?:a+)+$", "u", &RepairParameters::default()).unwrap();
    let mut units: serde_json::Value = serde_json::from_str(json.as_str()).unwrap();
    units["repaired"] = serde_json::json!([94, 55296, 43, 36]);
    units["edits"] = serde_json::json!([
        {"changes": [{"start": 1, "end": 5, "text": [55296]}, {"start": 6, "end": 8, "text": ""}]}
    ]);
    let json: RxJson = units.to_string().parse().unwrap();
    let text = json.format(false).unwrap();
    assert!(text.contains(r"Repaired  : /^\uD800+$/u"));
    let rx = repaired(json);
    assert_eq!(rx.repaired.as_str(), None);
    assert_eq!(rx.repaired, RepairedSource::Units(vec![94, 55296, 43, 36]));
    let text = &rx.edits[0].changes[0].text;
    assert_eq!(text, &RepairedSource::Units(vec![55296]));
}

#[test]
fn json() {
    let json = repair("^(a+)+$", "", &RepairParameters::default()).unwrap();
    let saved: RxJson = json.to_string().parse().unwrap();
    assert_eq!(saved.as_str(), json.as_str());
    assert_eq!(saved.parse().unwrap(), json.parse().unwrap());
}

#[test]
fn status() {
    let params = RepairParameters::default();
    for (source, status) in [
        ("^a$", RxStatus::Safe),
        ("^(a+)+$", RxStatus::Repaired),
        ("(", RxStatus::Unknown),
    ] {
        let json = repair(source, "", &params).unwrap();
        assert_eq!(json.status().unwrap(), status, "{json}");
    }
}

#[test]
fn invalid_json() {
    assert!(matches!("{".parse::<RxJson>(), Err(Error::Json(_))));
    let json: RxJson = "{}".parse().unwrap();
    assert!(matches!(json.status(), Err(Error::Json(_))));
    assert!(matches!(json.parse(), Err(Error::Json(_))));
    assert!(matches!(json.format(false), Err(Error::Library(_))));
}

#[test]
fn capture_out_of_input() {
    let json = repair(r"^\{\s*([^;]+?)\s*\}$", "", &RepairParameters::default()).unwrap();
    let json: RxJson = json.as_str().replace("[0,3]", "[0,4]").parse().unwrap();
    assert!(matches!(json.parse(), Err(Error::Json(_))));
    assert!(matches!(json.format(false), Err(Error::Library(_))));
}

#[test]
fn change_out_of_source() {
    let json = repair("^(a+)+$", "", &RepairParameters::default()).unwrap();
    let json = json.as_str().replace(r#""end":6"#, r#""end":8"#);
    let json: RxJson = json.parse().unwrap();
    assert!(matches!(json.parse(), Err(Error::Json(_))));
    assert!(matches!(json.format(false), Err(Error::Library(_))));
}

#[test]
fn large_capture_number() {
    let params = RepairParameters {
        keep: Keep::Captures(vec![usize::MAX.into()]),
        ..Default::default()
    };
    let rx = unknown(repair("^(a+)+$", "", &params).unwrap());
    assert!(matches!(rx.error, Some(ErrorKind::InvalidKeep { .. })));
}

#[test]
fn format() {
    let json = repair(r"^\{\s*([^;]+?)\s*\}$", "", &RepairParameters::default()).unwrap();
    let text = json.format(false).unwrap();
    assert!(text.contains(r"Input     : /^\{\s*([^;]+?)\s*\}$/"));
    assert!(text.contains(r"different on '{\t}'"));
    assert!(text.contains(r"Capture 1: '\t' at 1–2 -> no match"));
    assert!(text.contains("Diff      :\n"));
    assert!(!text.contains('\x1b'));
    assert!(json.format(true).unwrap().contains('\x1b'));
}

#[test]
fn timeout() {
    let params = RepairParameters {
        parameters: Parameters {
            repair_timeout: Some(Duration::ZERO),
            ..Default::default()
        },
        ..Default::default()
    };
    let rx = unknown(repair("^(a+)+$", "", &params).unwrap());
    assert_eq!(rx.error, Some(ErrorKind::Timeout));
}

#[test]
fn cancel_in_logger() {
    let params = RepairParameters::default();
    let token = CancellationToken::new();
    let json = RepairBuilder::new(&params)
        .token(&token)
        .logger(|_| token.cancel())
        .repair("^(a+)+$", "")
        .unwrap();
    assert_eq!(unknown(json).error, Some(ErrorKind::Cancel));
}
