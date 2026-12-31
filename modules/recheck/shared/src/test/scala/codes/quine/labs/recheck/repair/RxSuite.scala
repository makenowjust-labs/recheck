package codes.quine.labs.recheck
package repair

import codes.quine.labs.recheck.diagnostics.AttackComplexity
import codes.quine.labs.recheck.diagnostics.AttackPatternStyle
import codes.quine.labs.recheck.diagnostics.Diagnostics.Dialect
import codes.quine.labs.recheck.diagnostics.Diagnostics.ErrorKind
import codes.quine.labs.resyntax.charset.UString
import codes.quine.labs.resyntax.charset.UnitMode
import codes.quine.labs.resyntax.dialect.UsageKind

class RxSuite extends munit.FunSuite:

  test("Rx.Safe#toString"):
    assertEquals(
      Rx.Safe("^a+$", "", Dialect.JavaScript).toString,
      """|Input  : /^a+$/
         |Dialect: javascript
         |Status : safe""".stripMargin
    )

  test("Rx.Repaired#toString"):
    val repaired = Rx.Repaired(
      "^(a+)+$",
      "",
      Dialect.JavaScript,
      UnitMode.UTF16,
      UsageKind.Match,
      "^(a+)$",
      AttackComplexity.Linear,
      Seq(0, 1),
      Seq(0, 1),
      Rx.Comparison.Same,
      isTimeout = false
    )
    assertEquals(
      repaired.toString,
      """|Input     : /^(a+)+$/
         |Dialect   : javascript
         |Usage     : match
         |Status    : repaired
         |Repaired  : /^(a+)$/
         |Complexity: linear
         |Comparison: same (match + captures)
         |  Matches or not: same
         |  Match         : same
         |  Capture 1     : same""".stripMargin
    )
    assert(repaired.copy(isTimeout = true).toString.contains("Status    : repaired (timeout)\n"))
    val surrogates = repaired.copy(source = "^(?:\ud800+)+$", flags = "u", repaired = "^\ud800+$").toString
    assert(surrogates.startsWith("Input     : /^(?:\\uD800+)+$/u\n"))
    assert(surrogates.contains("Repaired  : /^\\uD800+$/u\n"))

  test("Rx.Unknown#toString"):
    assertEquals(
      Rx.Unknown("^(a|aa)+$", "", Dialect.JavaScript, None).toString,
      """|Input  : /^(a|aa)+$/
         |Dialect: javascript
         |Status : unknown
         |Error  : no repair found""".stripMargin
    )
    assert(Rx.Unknown("(", "", Dialect.JavaScript, Some(ErrorKind.Timeout)).toString.endsWith("Error  : timeout"))

  test("Rx#toString: a line starting with `|`"):
    val source = "^(a+)+$\n|b"
    val repaired = Rx.Repaired(
      source,
      "",
      Dialect.JavaScript,
      UnitMode.UTF16,
      UsageKind.Match,
      "^(a)+$\n|b",
      AttackComplexity.Linear,
      Seq(0),
      Seq(0),
      Rx.Comparison.Same,
      isTimeout = false
    )
    assert(clue(repaired.toString).startsWith("Input     : /^(a+)+$\n|b/\n"))
    assert(clue(repaired.toString).contains("Repaired  : /^(a)+$\n|b/\n"))
    assert(clue(Rx.Safe(source, "", Dialect.JavaScript).toString).startsWith("Input  : /^(a+)+$\n|b/\n"))
    val unknown = Rx.Unknown(source, "", Dialect.JavaScript, Some(ErrorKind.Unexpected("a\n|b")))
    assert(clue(unknown.toString).startsWith("Input  : /^(a+)+$\n|b/\n"))
    assert(clue(unknown.toString).endsWith("Error  : unexpected (a\n|b)"))

  test("Rx.Comparison#toString"):
    val style = AttackPatternStyle.JavaScript(unicode = false)
    assertEquals(
      Rx.Comparison.Same.toString(UsageKind.Match, Seq(0, 1, 12), Seq(1, 12), style),
      """|same (captures only)
         |  Matches or not: same
         |  Match         : not kept
         |  Capture 1     : same
         |  Capture 12    : same""".stripMargin
    )
    assertEquals(
      Rx.Comparison.Same.toString(UsageKind.Match, Seq(0), Seq(0), style),
      """|same (match)
         |  Matches or not: same
         |  Match         : same""".stripMargin
    )
    assertEquals(
      Rx.Comparison.Same.toString(UsageKind.Match, Seq(0, 1, 2), Seq(0, 2), style),
      """|same (match + captures)
         |  Matches or not: same
         |  Match         : same
         |  Capture 1     : not kept
         |  Capture 2     : same""".stripMargin
    )
    assertEquals(
      Rx.Comparison.Same.toString(UsageKind.Match, Seq.empty, Seq.empty, style),
      """|same (matches or not only)
         |  Matches or not: same
         |  Match         : not kept""".stripMargin
    )
    assertEquals(
      Rx.Comparison.Unknown.toString(UsageKind.Match, Seq(0, 1), Seq(0, 1), style),
      """|unknown (same on the examples)
         |  Matches or not: same
         |  Match         : same
         |  Capture 1     : same""".stripMargin
    )

  test("Rx.Comparison#toString: different"):
    val style = AttackPatternStyle.JavaScript(unicode = false)
    val input = UString.from("a\n\\".map(_.toInt))
    val captures =
      Rx.Counterexample(input, Some(Seq(Some((0, 3)), None)), Some(Seq(Some((1, 2)), Some((0, 0)))))
    assertEquals(
      Rx.Comparison.Different(captures).toString(UsageKind.Match, Seq(0, 1, 2), Seq(0, 2), style),
      """|different on 'a\n\\'
         |  Match    : 'a\n\\' at 0–3 -> '\n' at 1–2
         |  Capture 1: not kept
         |  Capture 2: unset -> '' at 0–0""".stripMargin
    )
    val withoutMatch = Rx.Counterexample(input, Some(Seq(Some((0, 1)))), None)
    assertEquals(
      Rx.Comparison.Different(withoutMatch).toString(UsageKind.Match, Seq(0, 2), Seq(2), style),
      """|different on 'a\n\\'
         |  Matches or not: match -> no match
         |  Match         : not kept
         |  Capture 2     : 'a' at 0–1 -> no match""".stripMargin
    )
    val onlyMatches = Rx.Counterexample(input, None, Some(Seq.empty))
    assertEquals(
      Rx.Comparison.Different(onlyMatches).toString(UsageKind.Match, Seq(0), Seq.empty, style),
      """|different on 'a\n\\'
         |  Matches or not: no match -> match
         |  Match         : not kept""".stripMargin
    )

  test("Rx.Comparison#toString: different in a repeated search"):
    val style = AttackPatternStyle.JavaScript(unicode = false)
    val input = UString.from("aa".map(_.toInt))
    val second = Rx.Counterexample(input, Some(Seq(Some((1, 2)))), None)
    for usage <- Seq(UsageKind.MatchLoop, UsageKind.ContiguousMatchLoop) do
      assertEquals(
        Rx.Comparison.Different(second).toString(usage, Seq(0), Seq(0), style),
        """|different on 'aa'
           |  Match: 'a' at 1–2 -> no more matches""".stripMargin
      )
      assertEquals(
        Rx.Comparison.Different(second).toString(usage, Seq(0, 1), Seq(1), style),
        """|different on 'aa'
           |  Matches or not: match -> no more matches
           |  Match         : not kept
           |  Capture 1     : 'a' at 1–2 -> no more matches""".stripMargin
      )
      assertEquals(
        Rx.Comparison
          .Different(Rx.Counterexample(input, Some(Seq.empty), None))
          .toString(usage, Seq(0), Seq.empty, style),
        """|different on 'aa'
           |  Matches or not: match -> no match
           |  Match         : not kept""".stripMargin
      )

  test("Rx.Comparison#toString: a surrogate pair"):
    val pair = Rx.Comparison.Different(Rx.Counterexample(UString(0xd83d, 0xde00), Some(Seq(Some((0, 1)))), None))
    assertEquals(
      pair.toString(UsageKind.Match, Seq(0), Seq(0), AttackPatternStyle.JavaScript(unicode = false)),
      """|different on '😀'
         |  Match: '\uD83D' at 0–1 -> no match""".stripMargin
    )
    // They are two code points in Python, unlike U+1F600.
    assertEquals(
      pair.toString(UsageKind.Match, Seq(0), Seq(0), AttackPatternStyle.Python(bytes = false)),
      """|different on '\ud83d\ude00'
         |  Match: '\ud83d' at 0–1 -> no match""".stripMargin
    )

  test("Rx.Comparison#toString: bytes"):
    val bytes = Rx.Comparison.Different(Rx.Counterexample(UString(0xe3, 0x81), Some(Seq(Some((0, 1)))), None))
    assertEquals(
      bytes.toString(UsageKind.Match, Seq(0), Seq(0), AttackPatternStyle.Python(bytes = true)),
      """|different on b'\xe3\x81'
         |  Match: b'\xe3' at 0–1 -> no match""".stripMargin
    )
