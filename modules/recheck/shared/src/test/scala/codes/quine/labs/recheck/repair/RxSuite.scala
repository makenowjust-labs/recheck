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
      Rx.Comparison.Equivalent,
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
         |Kept      : match, 1
         |Comparison: equivalent""".stripMargin
    )
    assert(repaired.copy(kept = Seq.empty).toString.contains("Kept      : (none)"))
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
      Rx.Comparison.Equivalent,
      isTimeout = false
    )
    assert(clue(repaired.toString).startsWith("Input     : /^(a+)+$\n|b/\n"))
    assert(clue(repaired.toString).contains("Repaired  : /^(a)+$\n|b/\n"))
    assert(clue(Rx.Safe(source, "", Dialect.JavaScript).toString).startsWith("Input  : /^(a+)+$\n|b/\n"))
    val unknown = Rx.Unknown(source, "", Dialect.JavaScript, Some(ErrorKind.Unexpected("a\n|b")))
    assert(clue(unknown.toString).startsWith("Input  : /^(a+)+$\n|b/\n"))
    assert(clue(unknown.toString).endsWith("Error  : unexpected (a\n|b)"))

  test("Rx.Comparison#toString"):
    val counterexample = Rx.Counterexample(UString.from("ab".map(_.toInt)), Some(Seq(Some((0, 1)))), None)
    val style = AttackPatternStyle.JavaScript(unicode = false)
    assertEquals(Rx.Comparison.Equivalent.toString(style), "equivalent")
    assertEquals(
      Rx.Comparison.Different(counterexample).toString(style),
      "different on 'ab' (original: ['a' at 0–1], repaired: no match)"
    )
    assertEquals(Rx.Comparison.Unknown.toString(style), "unknown")

  test("Rx.Counterexample#toString"):
    val counterexample = Rx.Counterexample(
      UString.from("a\n\\".map(_.toInt)),
      Some(Seq(Some((0, 3)), None)),
      Some(Seq(Some((1, 2)), Some((0, 0))))
    )
    assertEquals(
      counterexample.toString(AttackPatternStyle.JavaScript(unicode = false)),
      "'a\\n\\\\' (original: ['a\\n\\\\' at 0–3, unset], repaired: ['\\n' at 1–2, '' at 0–0])"
    )

  test("Rx.Counterexample#toString: a surrogate pair"):
    val pair = Rx.Counterexample(UString(0xd83d, 0xde00), Some(Seq(Some((0, 1)))), None)
    assertEquals(
      pair.toString(AttackPatternStyle.JavaScript(unicode = false)),
      "'😀' (original: ['\\uD83D' at 0–1], repaired: no match)"
    )
    // They are two code points in Python, unlike U+1F600.
    assertEquals(
      pair.toString(AttackPatternStyle.Python(bytes = false)),
      "'\\ud83d\\ude00' (original: ['\\ud83d' at 0–1], repaired: no match)"
    )

  test("Rx.Counterexample#toString: bytes"):
    val bytes = Rx.Counterexample(UString(0xe3, 0x81), Some(Seq(Some((0, 1)))), None)
    assertEquals(
      bytes.toString(AttackPatternStyle.Python(bytes = true)),
      "b'\\xe3\\x81' (original: [b'\\xe3' at 0–1], repaired: no match)"
    )
