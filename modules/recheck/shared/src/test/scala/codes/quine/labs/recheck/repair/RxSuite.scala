package codes.quine.labs.recheck
package repair

import scala.io.AnsiColor.*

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

  test("Rx.Repaired#format"):
    val repaired = Rx.Repaired(
      "^(a+)+$",
      "",
      Dialect.JavaScript,
      UnitMode.UTF16,
      UsageKind.Match,
      "^(a+)$",
      Seq(Rx.Edit(Seq(Rx.Change(5, 6, "")))),
      AttackComplexity.Linear,
      Rx.Comparison(Rx.ComparisonKind.Same, Seq(0, 1), Seq(0, 1)),
      isTimeout = false
    )
    assertEquals(
      repaired.format(color = false),
      """|Input     : /^(a+)+$/
         |Dialect   : javascript
         |Usage     : match
         |Status    : repaired
         |Repaired  : /^(a+)$/
         |Diff      :
         |  5–6: remove `+`
         |Complexity: linear
         |Comparison: same (match + captures)
         |  Matches or not: same
         |  Match         : same
         |  Capture 1     : same""".stripMargin
    )
    assert(repaired.copy(isTimeout = true).toString.contains("Status    : repaired (timeout)\n"))
    val surrogates = repaired.copy(
      source = "^(?:\ud800+)+$",
      flags = "u",
      repaired = "^\ud800+$",
      edits = Seq(Rx.Edit(Seq(Rx.Change(1, 4, ""), Rx.Change(6, 8, ""))))
    )
    for color <- Seq(false, true) do
      assert(surrogates.format(color).startsWith("Input     : /^(?:\\uD800+)+$/u\n"))
      assert(surrogates.format(color).contains("Repaired  : /^\\uD800+$/u\n"))
    assert(surrogates.toString.contains(s"\nDiff      : /^$RED_B(?:$RESET\\uD800+$RED_B)+$RESET$$/u\n"))

  test("Rx.Repaired#toString: the diff"):
    val repaired = Rx.Repaired(
      "x.*y(a|a)*",
      "g",
      Dialect.JavaScript,
      UnitMode.UTF16,
      UsageKind.MatchLoop,
      "x(?:(?!y).)*y(a)*",
      Seq(
        Rx.Edit(Seq(Rx.Change(6, 8, ""), Rx.Change(10, 10, "+"))),
        // It also removes what the first one adds.
        Rx.Edit(Seq(Rx.Change(1, 1, "(?:(?!y)"), Rx.Change(2, 2, ")"), Rx.Change(8, 9, "")))
      ),
      AttackComplexity.Linear,
      Rx.Comparison(Rx.ComparisonKind.Same, Seq(0), Seq(0)),
      isTimeout = false
    )
    val diff = s"x$GREEN_B(?:(?!y)$RESET.$GREEN_B)$RESET*y(a$RED_B|a$RESET)*"
    assertEquals(
      repaired.toString,
      s"""|Input     : /x.*y(a|a)*/g
          |Dialect   : javascript
          |Usage     : match-loop
          |Status    : repaired
          |Repaired  : /x(?:(?!y).)*y(a)*/g
          |Diff      : /$diff/g
          |Complexity: linear
          |Comparison: same (match)
          |  Matches or not: same
          |  Match         : same""".stripMargin
    )
    val replaced = repaired.copy(
      source = "a[^b]c",
      repaired = "a[^bd]?",
      edits = Seq(Rx.Edit(Seq(Rx.Change(4, 6, "d]?"))))
    )
    assert(clue(replaced.toString).contains(s"\nDiff      : /a[^b$RED_B]c$RESET${GREEN_B}d]?$RESET/g\n"))
    assert(clue(replaced.format(color = false)).contains("\nDiff      :\n  4–6: replace `]c` with `d]?`\n"))
    // The positions are in the original source for the changes of every edit.
    assert(
      clue(repaired.format(color = false)).contains(
        """|Diff      :
           |  1: add `(?:(?!y)`
           |  2: add `)`
           |  6–8: remove `|a`
           |""".stripMargin
      )
    )
    val surrogate = repaired.copy(
      source = "😀*",
      repaired = "\ud83d*",
      edits = Seq(Rx.Edit(Seq(Rx.Change(1, 2, ""))))
    )
    assert(clue(surrogate.format(color = false)).contains("\n  1–2: remove `\\uDE00`\n"))

  test("Rx.Edit#apply"):
    val edit = Rx.Edit(Seq(Rx.Change(0, 1, "xy"), Rx.Change(2, 2, "z"), Rx.Change(3, 5, "")))
    assertEquals(edit("abcde"), "xybzc")
    assertEquals(Rx.Edit(Seq.empty)("abc"), "abc")

  test("Rx.Edit.compose"):
    def compose(source: String, edits: Seq[(Int, Int, String)]*): Seq[(Int, Int, String)] =
      val composed = Rx.Edit.compose(source, edits.map(changes => Rx.Edit(changes.map(Rx.Change(_, _, _)))))
      composed.changes.map(change => (change.start, change.end, change.text))

    assertEquals(compose("abc"), Seq.empty)
    assertEquals(compose("abc", Seq((0, 1, "x")), Seq((2, 3, ""))), Seq((0, 1, "x"), (2, 3, "")))
    // The second edit removes a part of what the first one adds, and what is after it.
    assertEquals(compose("abc", Seq((1, 1, "xyz")), Seq((2, 5, ""))), Seq((1, 2, "x")))
    // The second edit removes all that the first one adds.
    assertEquals(compose("abc", Seq((1, 1, "x")), Seq((1, 2, ""))), Seq.empty)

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
      Seq(Rx.Edit(Seq(Rx.Change(3, 4, "")))),
      AttackComplexity.Linear,
      Rx.Comparison(Rx.ComparisonKind.Same, Seq(0), Seq(0)),
      isTimeout = false
    )
    assert(clue(repaired.toString).startsWith("Input     : /^(a+)+$\n|b/\n"))
    assert(clue(repaired.toString).contains("Repaired  : /^(a)+$\n|b/\n"))
    assert(clue(repaired.toString).contains(s"Diff      : /^(a$RED_B+$RESET)+$$\n|b/\n"))
    assert(clue(Rx.Safe(source, "", Dialect.JavaScript).toString).startsWith("Input  : /^(a+)+$\n|b/\n"))
    val unknown = Rx.Unknown(source, "", Dialect.JavaScript, Some(ErrorKind.Unexpected("a\n|b")))
    assert(clue(unknown.toString).startsWith("Input  : /^(a+)+$\n|b/\n"))
    assert(clue(unknown.toString).endsWith("Error  : unexpected (a\n|b)"))

  test("Rx.Comparison#toString"):
    val style = AttackPatternStyle.JavaScript(unicode = false)
    assertEquals(
      Rx.Comparison(Rx.ComparisonKind.Same, Seq(0, 1, 12), Seq(1, 12)).toString(UsageKind.Match, style),
      """|same (captures only)
         |  Matches or not: same
         |  Match         : not kept
         |  Capture 1     : same
         |  Capture 12    : same""".stripMargin
    )
    assertEquals(
      Rx.Comparison(Rx.ComparisonKind.Same, Seq(0), Seq(0)).toString(UsageKind.Match, style),
      """|same (match)
         |  Matches or not: same
         |  Match         : same""".stripMargin
    )
    assertEquals(
      Rx.Comparison(Rx.ComparisonKind.Same, Seq(0, 1, 2), Seq(0, 2)).toString(UsageKind.Match, style),
      """|same (match + some captures)
         |  Matches or not: same
         |  Match         : same
         |  Capture 1     : not kept
         |  Capture 2     : same""".stripMargin
    )
    assertEquals(
      Rx.Comparison(Rx.ComparisonKind.Same, Seq(0, 1, 2), Seq(1)).toString(UsageKind.Match, style),
      """|same (some captures only)
         |  Matches or not: same
         |  Match         : not kept
         |  Capture 1     : same
         |  Capture 2     : not kept""".stripMargin
    )
    assertEquals(
      Rx.Comparison(Rx.ComparisonKind.Same, Seq.empty, Seq.empty).toString(UsageKind.Match, style),
      """|same (matches or not only)
         |  Matches or not: same
         |  Match         : not kept""".stripMargin
    )
    assertEquals(
      Rx.Comparison(Rx.ComparisonKind.Unknown, Seq(0, 1), Seq(0, 1)).toString(UsageKind.Match, style),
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
      Rx.Comparison(Rx.ComparisonKind.Different(captures), Seq(0, 1, 2), Seq(0, 2)).toString(UsageKind.Match, style),
      """|different on 'a\n\\'
         |  Match    : 'a\n\\' at 0–3 -> '\n' at 1–2
         |  Capture 1: not kept
         |  Capture 2: unset -> '' at 0–0""".stripMargin
    )
    val withoutMatch = Rx.Counterexample(input, Some(Seq(Some((0, 1)))), None)
    assertEquals(
      Rx.Comparison(Rx.ComparisonKind.Different(withoutMatch), Seq(0, 2), Seq(2)).toString(UsageKind.Match, style),
      """|different on 'a\n\\'
         |  Matches or not: match -> no match
         |  Match         : not kept
         |  Capture 2     : 'a' at 0–1 -> no match""".stripMargin
    )
    val onlyMatches = Rx.Counterexample(input, None, Some(Seq.empty))
    assertEquals(
      Rx.Comparison(Rx.ComparisonKind.Different(onlyMatches), Seq(0), Seq.empty).toString(UsageKind.Match, style),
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
        Rx.Comparison(Rx.ComparisonKind.Different(second), Seq(0), Seq(0)).toString(usage, style),
        """|different on 'aa'
           |  Match: 'a' at 1–2 -> no more matches""".stripMargin
      )
      assertEquals(
        Rx.Comparison(Rx.ComparisonKind.Different(second), Seq(0, 1), Seq(1)).toString(usage, style),
        """|different on 'aa'
           |  Matches or not: match -> no more matches
           |  Match         : not kept
           |  Capture 1     : 'a' at 1–2 -> no more matches""".stripMargin
      )
      assertEquals(
        Rx.Comparison(Rx.ComparisonKind.Different(Rx.Counterexample(input, Some(Seq.empty), None)), Seq(0), Seq.empty)
          .toString(usage, style),
        """|different on 'aa'
           |  Matches or not: match -> no match
           |  Match         : not kept""".stripMargin
      )

  test("Rx.Comparison#toString: a surrogate pair"):
    val pair =
      Rx.Comparison(
        Rx.ComparisonKind.Different(Rx.Counterexample(UString(0xd83d, 0xde00), Some(Seq(Some((0, 1)))), None)),
        Seq(0),
        Seq(0)
      )
    assertEquals(
      pair.toString(UsageKind.Match, AttackPatternStyle.JavaScript(unicode = false)),
      """|different on '😀'
         |  Match: '\uD83D' at 0–1 -> no match""".stripMargin
    )
    // They are two code points in Python, unlike U+1F600.
    assertEquals(
      pair.toString(UsageKind.Match, AttackPatternStyle.Python(bytes = false)),
      """|different on '\ud83d\ude00'
         |  Match: '\ud83d' at 0–1 -> no match""".stripMargin
    )

  test("Rx.Comparison#toString: bytes"):
    val bytes =
      Rx.Comparison(
        Rx.ComparisonKind.Different(Rx.Counterexample(UString(0xe3, 0x81), Some(Seq(Some((0, 1)))), None)),
        Seq(0),
        Seq(0)
      )
    assertEquals(
      bytes.toString(UsageKind.Match, AttackPatternStyle.Python(bytes = true)),
      """|different on b'\xe3\x81'
         |  Match: b'\xe3' at 0–1 -> no match""".stripMargin
    )
