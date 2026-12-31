use std::collections::BTreeMap;
use std::panic::catch_unwind;
use std::sync::mpsc;
use std::thread;
use std::time::Duration;

use recheck::*;

fn vulnerable(source: &str, flags: &str, params: &Parameters) -> VulnerableDiagnostics {
    match check(source, flags, params).unwrap().parse().unwrap() {
        Diagnostics::Vulnerable(diagnostics) => diagnostics,
        diagnostics => panic!("{diagnostics:?}"),
    }
}

fn unknown(source: &str, flags: &str, params: &Parameters) -> UnknownDiagnostics {
    match check(source, flags, params).unwrap().parse().unwrap() {
        Diagnostics::Unknown(diagnostics) => diagnostics,
        diagnostics => panic!("{diagnostics:?}"),
    }
}

#[test]
fn safe() {
    let json = check("^あ$", "i", &Parameters::default()).unwrap();
    let Diagnostics::Safe(diagnostics) = json.parse().unwrap() else {
        panic!("{json}")
    };
    assert_eq!(diagnostics.source, "^あ$");
    assert_eq!(diagnostics.flags, "i");
    assert_eq!(diagnostics.dialect, Dialect::JavaScript);
    assert_eq!(diagnostics.usage, Usage::Match);
    assert_eq!(diagnostics.checker, UsedChecker::Automaton);
}

#[test]
fn exponential() {
    let diagnostics = vulnerable("^(a|a)*$", "", &Parameters::default());
    assert_eq!(
        diagnostics.complexity.kind,
        VulnerableComplexityKind::Exponential
    );
    assert!(matches!(diagnostics.attack.string, AttackString::Text(_)));
    assert_eq!(diagnostics.runtime_attack, None);
}

#[test]
fn polynomial() {
    for checker in [Checker::Automaton, Checker::Fuzz] {
        let params = Parameters {
            checker,
            ..Default::default()
        };
        let diagnostics = vulnerable("^a*a*$", "", &params);
        assert_eq!(
            diagnostics.complexity.kind,
            VulnerableComplexityKind::Polynomial { degree: 2 }
        );
        assert_eq!(diagnostics.complexity.is_fuzz, checker == Checker::Fuzz);
    }
}

#[test]
fn upper_bound() {
    let params = Parameters {
        checker: Checker::Fuzz,
        ..Default::default()
    };
    let bound = vulnerable("^😀*a*a*$", "u", &params).upper_bound.unwrap();
    assert_eq!(
        bound.complexity.kind,
        UpperBoundComplexityKind::Polynomial { degree: 2 }
    );
}

#[test]
fn warnings() {
    let params = Parameters {
        max_runtime_attack_string_size: 3,
        ..Default::default()
    };
    let json = check("^abcdef(?:a|a)*$", "", &params).unwrap();
    let Diagnostics::Safe(diagnostics) = json.parse().unwrap() else {
        panic!("{json}")
    };
    assert!(matches!(
        diagnostics.warnings[..],
        [Warning::AttackStringTooLong { .. }]
    ));
}

#[test]
fn hotspot() {
    let source = "^あ😀(?:a|a)*$";
    let hotspot = vulnerable(source, "u", &Parameters::default()).hotspot;
    let ranges: Vec<_> = hotspot.iter().map(|spot| spot.utf16_range()).collect();
    assert_eq!(ranges, [1..4, 7..8, 9..10]);
    let parts: Vec<_> = hotspot
        .iter()
        .map(|spot| (&source[spot.byte_range(source).unwrap()], spot.temperature))
        .collect();
    assert_eq!(
        parts,
        [
            ("あ😀", Temperature::Cold),
            ("a", Temperature::Hot),
            ("a", Temperature::Hot)
        ]
    );
    for source in ["^", "^あ"] {
        assert_eq!(hotspot[0].byte_range(source), None);
    }
}

#[test]
fn hotspot_within_surrogate_pair() {
    let source = "^😀*\\ude00*$";
    let json = check(source, "", &Parameters::default()).unwrap();
    let Diagnostics::Vulnerable(diagnostics) = json.parse().unwrap() else {
        panic!("{json}")
    };
    let ranges: Vec<_> = diagnostics
        .hotspot
        .iter()
        .map(|spot| (spot.utf16_range(), spot.byte_range(source).unwrap()))
        .collect();
    assert_eq!(ranges, [(1..2, 1..5), (2..3, 1..5), (4..10, 6..12)]);
    let text = json.format(true).unwrap();
    assert!(
        text.contains("\x1b[44m\\uD83D\x1b[0m\x1b[41m\\uDE00\x1b[0m*"),
        "{text}"
    );
}

#[test]
fn json() {
    let source = "^あ😀(?:a|a)*$";
    let json = check(source, "u", &Parameters::default()).unwrap();
    let saved: DiagnosticsJson = json.to_string().parse().unwrap();
    assert_eq!(saved.as_str(), json.as_str());
    assert_eq!(saved.parse().unwrap(), json.parse().unwrap());

    let text = saved.format(false).unwrap();
    assert!(text.contains(&format!("Input         : /{source}/u")));
    assert!(
        text.contains("Hotspot       :\n  1–4: cold `あ😀`\n  7–8: hot `a`\n  9–10: hot `a`\n")
    );
    assert!(!text.contains('\x1b'));
    assert!(saved.format(true).unwrap().contains('\x1b'));
}

#[test]
fn status() {
    let params = Parameters::default();
    for (source, status) in [
        ("^a$", Status::Safe),
        ("^(a|a)*$", Status::Vulnerable),
        ("(", Status::Unknown),
    ] {
        let json = check(source, "", &params).unwrap();
        assert_eq!(json.status().unwrap(), status, "{json}");
    }
}

#[test]
fn invalid_json() {
    assert!(matches!(
        "{".parse::<DiagnosticsJson>(),
        Err(Error::Json(_))
    ));
    let json: DiagnosticsJson = "{}".parse().unwrap();
    assert!(matches!(json.status(), Err(Error::Json(_))));
    assert!(matches!(json.parse(), Err(Error::Json(_))));
    assert!(matches!(json.format(false), Err(Error::Library(_))));
}

#[test]
fn format_with_hotspot_out_of_source() {
    let json = check("^(a|a)*$", "", &Parameters::default()).unwrap();
    let json = json
        .as_str()
        .replace(r#""source":"^(a|a)*$""#, r#""source":"a""#);
    let json: DiagnosticsJson = json.parse().unwrap();
    for color in [false, true] {
        assert!(matches!(json.format(color), Err(Error::Library(_))));
    }
}

#[test]
fn units_of_attack_string() {
    let dialect = DialectSettings::Python(PythonSettings {
        r#type: PythonType::Bytes,
        ..Default::default()
    });
    let params = Parameters {
        dialect,
        ..Default::default()
    };
    let diagnostics = vulnerable(r"^(\xff|\xff)*$", "", &params);
    assert_eq!(
        diagnostics.dialect,
        Dialect::Python {
            r#type: PythonType::Bytes
        }
    );
    assert_eq!(diagnostics.unit_mode, UnitMode::Byte);
    assert!(matches!(diagnostics.attack.string, AttackString::Units(_)));
}

#[test]
fn every_dialect() {
    let dialects = [
        DialectSettings::JavaScript(Default::default()),
        DialectSettings::Java(Default::default()),
        DialectSettings::DotNet(Default::default()),
        DialectSettings::Pcre(Default::default()),
        DialectSettings::Python(Default::default()),
        DialectSettings::PythonRegex(Default::default()),
        DialectSettings::Ruby(Default::default()),
        DialectSettings::Perl(Default::default()),
        DialectSettings::Icu(Default::default()),
        DialectSettings::BoostRegex(Default::default()),
    ];
    for dialect in dialects {
        let params = Parameters {
            dialect,
            ..Default::default()
        };
        let json = check("^ab$", "", &params).unwrap();
        assert!(
            matches!(json.parse().unwrap(), Diagnostics::Safe(_)),
            "{json}"
        );
    }
}

#[test]
fn invalid() {
    let diagnostics = unknown("(", "", &Parameters::default());
    assert!(matches!(diagnostics.error, ErrorKind::Invalid { .. }));
    assert_eq!(diagnostics.unit_mode, None);
    assert_eq!(diagnostics.checker, None);
}

#[test]
fn timeout() {
    let params = Parameters {
        timeout: Some(Duration::ZERO),
        ..Default::default()
    };
    assert_eq!(unknown("^(a|a)*$", "", &params).error, ErrorKind::Timeout);
}

#[test]
fn infinite_timeout() {
    let params = Parameters {
        timeout: None,
        ..Default::default()
    };
    vulnerable("^(a|a)*$", "", &params);
}

#[test]
fn cancel() {
    let params = Parameters {
        timeout: None,
        ..Default::default()
    };
    let source = "(?:a|b)*".repeat(500);
    let token = CancellationToken::default();
    let json = thread::scope(|scope| {
        let running = scope.spawn(|| CheckBuilder::new(&params).token(&token).check(&source, ""));
        thread::sleep(Duration::from_millis(100));
        token.cancel();
        running.join().unwrap().unwrap()
    });
    let Diagnostics::Unknown(diagnostics) = json.parse().unwrap() else {
        panic!("{json}")
    };
    assert_eq!(diagnostics.error, ErrorKind::Cancel);
}

#[test]
fn logger() {
    let params = Parameters::default();
    let mut messages = vec![];
    let mut builder =
        CheckBuilder::new(&params).logger(|message| messages.push(message.to_owned()));
    builder.check("^あ\0$", "").unwrap();
    builder.check("^b$", "").unwrap();
    drop(builder);
    for pattern in ["/^あ\0$/", "/^b$/"] {
        assert!(messages.iter().any(|message| message.contains(pattern)));
    }
}

#[test]
fn cancel_in_logger() {
    let params = Parameters::default();
    let token = CancellationToken::new();
    let json = CheckBuilder::new(&params)
        .token(&token)
        .logger(|_| token.cancel())
        .check("^(a|a)*$", "")
        .unwrap();
    let Diagnostics::Unknown(diagnostics) = json.parse().unwrap() else {
        panic!("{json}")
    };
    assert_eq!(diagnostics.error, ErrorKind::Cancel);
}

#[test]
fn panic_in_logger() {
    let params = Parameters::default();
    let panic = catch_unwind(|| {
        CheckBuilder::new(&params)
            .logger(|_| panic!("in the logger"))
            .check("^(a|a)*$", "")
    })
    .unwrap_err();
    assert_eq!(panic.downcast_ref(), Some(&"in the logger"));
}

#[test]
fn slow_logger_does_not_block_other_checks() {
    let params = Parameters::default();
    let (started, wait) = mpsc::channel();
    let (finish, finished) = mpsc::channel();
    thread::scope(|scope| {
        scope.spawn(|| {
            let mut is_first = true;
            CheckBuilder::new(&params)
                .logger(move |_| {
                    if std::mem::take(&mut is_first) {
                        started.send(()).unwrap();
                        finished.recv().unwrap();
                    }
                })
                .check("^(a|a)*$", "")
                .unwrap();
        });
        wait.recv().unwrap();
        // The checks are enough for some garbage collections.
        for _ in 0..200 {
            vulnerable("^(a|a)*$", "", &params);
        }
        finish.send(()).unwrap();
    });
}

#[test]
fn rejected_request() {
    let params = Parameters {
        timeout: Some(Duration::MAX),
        ..Default::default()
    };
    assert!(matches!(check("a", "", &params), Err(Error::Library(_))));
}

#[test]
fn runtime_attack_command() {
    let params = Parameters {
        runtime_attack: true,
        runtime_attack_command: BTreeMap::from([("javascript".to_owned(), "exit 1".to_owned())]),
        ..Default::default()
    };
    let error = unknown("^(a|a)*$", "", &params).error;
    assert!(matches!(error, ErrorKind::Unexpected { .. }), "{error:?}");
}

#[test]
fn deep_recursion() {
    let source = "(?=x)".repeat(10000) + "x*";
    let params = Parameters {
        checker: Checker::Automaton,
        max_pattern_size: 1_000_000,
        timeout: Some(Duration::from_secs(30)),
        ..Default::default()
    };
    let json = check(&source, "", &params).unwrap();
    assert_eq!(json.status().unwrap(), Status::Safe);
}
