package codes.quine.labs.recheck
package diagnostics

import scala.concurrent.duration.Duration
import scala.concurrent.duration.MILLISECONDS
import scala.concurrent.duration.SECONDS
import scala.io.AnsiColor.BLUE_B
import scala.io.AnsiColor.RESET

import codes.quine.labs.recheck.exception.CancelException
import codes.quine.labs.recheck.exception.InvalidKeepException
import codes.quine.labs.recheck.exception.InvalidRegExpException
import codes.quine.labs.recheck.exception.RuntimeAttacksRefutedException
import codes.quine.labs.recheck.exception.TimeoutException
import codes.quine.labs.recheck.exception.UnexpectedException
import codes.quine.labs.recheck.exception.UnsupportedException
import codes.quine.labs.resyntax.charset.UnitMode
import codes.quine.labs.resyntax.dialect.Dialect
import codes.quine.labs.resyntax.dialect.PerlSource
import codes.quine.labs.resyntax.dialect.UsageKind

class DiagnosticsSuite extends munit.FunSuite:

  val refutedAttack: RefutedAttack = RefutedAttack(
    AttackComplexity.Polynomial(2, false),
    AttackPattern(Seq((UnitMode.UTF16.decode(""), UnitMode.UTF16.decode("a"), 0)), UnitMode.UTF16.decode("!"), 2),
    Hotspot.empty,
    RuntimeAttack("ruby 4.0.7", Duration(1, SECONDS), RuntimeAttackResult.Finish(Duration(3, MILLISECONDS)))
  )

  val upperBound: UpperBound =
    UpperBound(AttackComplexity.Exponential(false), Hotspot(Seq(Hotspot.Spot(1, 2, Hotspot.Hot))))

  test("Diagnostics#toString"):
    assertEquals(
      Diagnostics
        .Safe(
          "",
          "",
          Diagnostics.Dialect.JavaScript,
          UnitMode.UTF16,
          UsageKind.Match,
          AttackComplexity.Constant,
          Seq.empty,
          Diagnostics.Checker.Automaton
        )
        .toString,
      s"""|Input     : //
          |Dialect   : javascript
          |Usage     : match
          |Status    : safe
          |Complexity: constant
          |Checker   : automaton""".stripMargin
    )
    assertEquals(
      Diagnostics
        .Vulnerable(
          "abbc",
          "",
          Diagnostics.Dialect.JavaScript,
          UnitMode.UTF16,
          UsageKind.Match,
          AttackComplexity.Exponential(false),
          AttackPattern(
            Seq((UnitMode.UTF16.decode("a"), UnitMode.UTF16.decode("b"), 0)),
            UnitMode.UTF16.decode("c"),
            2
          ),
          Hotspot.empty,
          None,
          Seq.empty,
          Diagnostics.Checker.Automaton
        )
        .toString,
      s"""|Input         : /abbc/
          |Dialect       : javascript
          |Usage         : match
          |Status        : vulnerable
          |Complexity    : exponential
          |Attack string : 'a' + 'b'.repeat(2) + 'c'
          |Hotspot       : /abbc/
          |Checker       : automaton""".stripMargin
    )
    assertEquals(
      Diagnostics
        .Vulnerable(
          "a*a*$",
          "",
          Diagnostics.Dialect.Ruby(Dialect.Ruby.Encoding.UTF8),
          UnitMode.ScalarValue,
          UsageKind.Match,
          AttackComplexity.Polynomial(2, false),
          AttackPattern(
            Seq((UnitMode.UTF16.decode(""), UnitMode.UTF16.decode("a"), 0)),
            UnitMode.UTF16.decode("!"),
            2
          ),
          Hotspot.empty,
          Some(RuntimeAttack("ruby 4.0.7", Duration(1, SECONDS), RuntimeAttackResult.Timeout)),
          Seq(refutedAttack, refutedAttack),
          Diagnostics.Checker.Automaton
        )
        .toString,
      s"""|Input         : /a*a*$$/
          |Dialect       : ruby (encoding: UTF-8)
          |Usage         : match
          |Status        : vulnerable
          |Complexity    : 2nd degree polynomial
          |Attack string : "a" * 2 + "!"
          |Hotspot       : /a*a*$$/
          |Runtime attack: confirmed (timed out on ruby 4.0.7, timeout: 1000 ms)
          |Checker       : automaton
          |
          |Refuted attacks:
          |- Complexity    : 2nd degree polynomial
          |  Attack string : "a" * 2 + "!"
          |  Runtime attack: refuted (finished in 3 ms on ruby 4.0.7, timeout: 1000 ms)
          |- Complexity    : 2nd degree polynomial
          |  Attack string : "a" * 2 + "!"
          |  Runtime attack: refuted (finished in 3 ms on ruby 4.0.7, timeout: 1000 ms)""".stripMargin
    )
    assertEquals(
      Diagnostics
        .Safe(
          "a*a*$",
          "",
          Diagnostics.Dialect.Ruby(Dialect.Ruby.Encoding.UTF8),
          UnitMode.ScalarValue,
          UsageKind.Match,
          AttackComplexity.Linear,
          Seq(refutedAttack),
          Diagnostics.Checker.Fuzz
        )
        .toString,
      s"""|Input     : /a*a*$$/
          |Dialect   : ruby (encoding: UTF-8)
          |Usage     : match
          |Status    : safe
          |Complexity: linear
          |Checker   : fuzz
          |
          |Refuted attacks:
          |- Complexity    : 2nd degree polynomial
          |  Attack string : "a" * 2 + "!"
          |  Runtime attack: refuted (finished in 3 ms on ruby 4.0.7, timeout: 1000 ms)""".stripMargin
    )
    assertEquals(
      Diagnostics
        .Unknown(
          "",
          "",
          Diagnostics.Dialect.JavaScript,
          Some(UnitMode.UTF16),
          Some(UsageKind.Match),
          Diagnostics.ErrorKind.Timeout,
          Seq.empty,
          Some(Diagnostics.Checker.Automaton)
        )
        .toString,
      s"""|Input  : //
          |Dialect: javascript
          |Usage  : match
          |Status : unknown
          |Error  : timeout
          |Checker: automaton""".stripMargin
    )
    assertEquals(
      Diagnostics
        .Unknown(
          "",
          "",
          Diagnostics.Dialect.Perl(utf8 = false, PerlSource.String),
          Some(UnitMode.Byte),
          Some(UsageKind.MatchLoop),
          Diagnostics.ErrorKind.Timeout,
          Seq.empty,
          None
        )
        .toString,
      s"""|Input  : //
          |Dialect: perl (utf8: false, source: string)
          |Usage  : match-loop
          |Status : unknown
          |Error  : timeout
          |Checker: (none)""".stripMargin
    )
    assertEquals(
      Diagnostics
        .Unknown(
          "",
          "",
          Diagnostics.Dialect.Python(Dialect.Python.Type.Str),
          None,
          None,
          Diagnostics.ErrorKind.Cancel,
          Seq.empty,
          None
        )
        .toString,
      s"""|Input  : //
          |Dialect: python (type: str)
          |Usage  : (none)
          |Status : unknown
          |Error  : cancel
          |Checker: (none)""".stripMargin
    )
    assertEquals(
      Diagnostics
        .Unknown(
          "",
          "",
          Diagnostics.Dialect.PythonRegex(Dialect.Python.Type.Bytes),
          None,
          None,
          Diagnostics.ErrorKind.Cancel,
          Seq.empty,
          None
        )
        .toString,
      s"""|Input  : //
          |Dialect: python-regex (type: bytes)
          |Usage  : (none)
          |Status : unknown
          |Error  : cancel
          |Checker: (none)""".stripMargin
    )
    for (dialect, shown) <- Seq(
        Diagnostics.Dialect.Java -> "java",
        Diagnostics.Dialect.DotNet -> "dotnet",
        Diagnostics.Dialect.PCRE -> "pcre",
        Diagnostics.Dialect.ICU -> "icu",
        Diagnostics.Dialect.BoostRegex(Dialect.BoostRegex.Type.U32Regex) -> "boost-regex (type: u32regex)"
      )
    do
      assertEquals(
        Diagnostics.Unknown("", "", dialect, None, None, Diagnostics.ErrorKind.Cancel, Seq.empty, None).toString,
        s"""|Input  : //
            |Dialect: $shown
            |Usage  : (none)
            |Status : unknown
            |Error  : cancel
            |Checker: (none)""".stripMargin
      )
    assertEquals(
      Diagnostics
        .Unknown(
          "a*a*$",
          "",
          Diagnostics.Dialect.Ruby(Dialect.Ruby.Encoding.UTF8),
          Some(UnitMode.ScalarValue),
          Some(UsageKind.Match),
          Diagnostics.ErrorKind.RuntimeAttacksRefuted,
          Seq(refutedAttack),
          Some(Diagnostics.Checker.Fuzz)
        )
        .toString,
      s"""|Input  : /a*a*$$/
          |Dialect: ruby (encoding: UTF-8)
          |Usage  : match
          |Status : unknown
          |Error  : runtime attacks refuted
          |Checker: fuzz
          |
          |Refuted attacks:
          |- Complexity    : 2nd degree polynomial
          |  Attack string : "a" * 2 + "!"
          |  Runtime attack: refuted (finished in 3 ms on ruby 4.0.7, timeout: 1000 ms)""".stripMargin
    )
    // The upper bound comes before the refuted attacks, with its hotspot if it is not linear.
    assertEquals(
      Diagnostics
        .Safe(
          "(a|aa)+",
          "",
          Diagnostics.Dialect.JavaScript,
          UnitMode.UTF16,
          UsageKind.Match,
          AttackComplexity.Safe(true),
          Seq(refutedAttack),
          Diagnostics.Checker.Fuzz,
          Some(upperBound)
        )
        .toString,
      s"""|Input     : /(a|aa)+/
          |Dialect   : javascript
          |Usage     : match
          |Status    : safe
          |Complexity: safe (fuzz)
          |Checker   : fuzz
          |
          |Upper bound:
          |- Complexity: exponential
          |  Hotspot   : /${upperBound.hotspot.highlight("(a|aa)+")}/
          |
          |Refuted attacks:
          |- Complexity    : 2nd degree polynomial
          |  Attack string : 'a'.repeat(2) + '!'
          |  Runtime attack: refuted (finished in 3 ms on ruby 4.0.7, timeout: 1000 ms)""".stripMargin
    )
    assertEquals(
      Diagnostics
        .Unknown(
          "a+",
          "",
          Diagnostics.Dialect.JavaScript,
          Some(UnitMode.UTF16),
          Some(UsageKind.Match),
          Diagnostics.ErrorKind.Timeout,
          Seq.empty,
          Some(Diagnostics.Checker.Fuzz),
          Some(UpperBound(AttackComplexity.Linear, Hotspot.empty))
        )
        .toString,
      s"""|Input  : /a+/
          |Dialect: javascript
          |Usage  : match
          |Status : unknown
          |Error  : timeout
          |Checker: fuzz
          |
          |Upper bound:
          |- Complexity: linear""".stripMargin
    )

  test("Diagnostics#format: warnings"):
    val warnings = Seq(Warning.RuntimeAttackUnsupported("foo"), Warning.AttackStringTooLong("bar"))
    val section =
      """|
         |
         |Warnings:
         |- runtime attack unsupported (foo)
         |- attack string too long (bar)""".stripMargin
    val dialect = Diagnostics.Dialect.JavaScript
    val vulnerable = Diagnostics.Vulnerable(
      "a*a*$",
      "",
      dialect,
      UnitMode.UTF16,
      UsageKind.Match,
      refutedAttack.complexity,
      refutedAttack.attack,
      Hotspot.empty,
      None,
      Seq(refutedAttack),
      Diagnostics.Checker.Automaton
    )
    val safe = Diagnostics.Safe(
      "a*a*$",
      "",
      dialect,
      UnitMode.UTF16,
      UsageKind.Match,
      AttackComplexity.Safe(true),
      Seq(refutedAttack),
      Diagnostics.Checker.Fuzz
    )
    val unknown = Diagnostics.Unknown("a", "", dialect, None, None, Diagnostics.ErrorKind.Timeout, Seq.empty, None)
    for (without, d) <- Seq[(Diagnostics, Diagnostics)](
        vulnerable -> vulnerable.copy(warnings = warnings),
        safe -> safe.copy(warnings = warnings),
        unknown -> unknown.copy(warnings = warnings)
      )
    do assertEquals(d.format(color = false), without.format(color = false) + section)

  test("Diagnostics#format: without the color"):
    assertEquals(
      Diagnostics
        .Vulnerable(
          "(a|aa)+$",
          "i",
          Diagnostics.Dialect.JavaScript,
          UnitMode.UTF16,
          UsageKind.Match,
          AttackComplexity.Exponential(true),
          refutedAttack.attack,
          upperBound.hotspot,
          None,
          Seq.empty,
          Diagnostics.Checker.Fuzz,
          Some(upperBound)
        )
        .format(color = false),
      s"""|Input         : /(a|aa)+$$/i
          |Dialect       : javascript
          |Usage         : match
          |Status        : vulnerable
          |Complexity    : exponential (fuzz)
          |Attack string : 'a'.repeat(2) + '!'
          |Hotspot       :
          |  1–2: hot `a`
          |Checker       : fuzz
          |
          |Upper bound:
          |- Complexity: exponential
          |  Hotspot   :
          |    1–2: hot `a`""".stripMargin
    )
    assertEquals(
      Diagnostics
        .Vulnerable(
          "a*a*$",
          "",
          Diagnostics.Dialect.JavaScript,
          UnitMode.UTF16,
          UsageKind.Match,
          refutedAttack.complexity,
          refutedAttack.attack,
          Hotspot.empty,
          None,
          Seq.empty,
          Diagnostics.Checker.Automaton
        )
        .format(color = false),
      s"""|Input         : /a*a*$$/
          |Dialect       : javascript
          |Usage         : match
          |Status        : vulnerable
          |Complexity    : 2nd degree polynomial
          |Attack string : 'a'.repeat(2) + '!'
          |Hotspot       : (none)
          |Checker       : automaton""".stripMargin
    )

  test("Diagnostics#format: a line starting with `|`"):
    val source = "^a$\n|b"
    val message = "a\n|b"
    val refuted = refutedAttack.copy(runtimeAttack =
      refutedAttack.runtimeAttack.copy(result = RuntimeAttackResult.EngineError(message))
    )
    val safe = Diagnostics.Safe(
      source,
      "",
      Diagnostics.Dialect.JavaScript,
      UnitMode.UTF16,
      UsageKind.Match,
      AttackComplexity.Linear,
      Seq(refuted),
      Diagnostics.Checker.Automaton
    )
    val unknown = Diagnostics.Unknown(
      source,
      "",
      Diagnostics.Dialect.JavaScript,
      None,
      None,
      Diagnostics.ErrorKind.Unexpected(message),
      Seq.empty,
      None
    )
    assert(clue(safe.format(color = false)).startsWith("Input     : /^a$\n|b/\n"))
    assert(clue(safe.format(color = false)).contains(s"engine error: $message"))
    assert(clue(unknown.format(color = false)).startsWith("Input  : /^a$\n|b/\n"))
    assert(clue(unknown.format(color = false)).contains(s"Error  : unexpected ($message)\nChecker: (none)"))

  test("Diagnostics#format: lone surrogates"):
    val vulnerable = Diagnostics
      .Vulnerable(
        "^\ud800(a|a)*\\\ude00$",
        "",
        Diagnostics.Dialect.JavaScript,
        UnitMode.UTF16,
        UsageKind.Match,
        AttackComplexity.Exponential(false),
        refutedAttack.attack,
        Hotspot(Seq(Hotspot.Spot(1, 2, Hotspot.Cold))),
        None,
        Seq.empty,
        Diagnostics.Checker.Automaton
      )
    for color <- Seq(false, true) do
      assert(clue(vulnerable.format(color)).startsWith("Input         : /^\\uD800(a|a)*\\uDE00$/\n"))
    assert(clue(vulnerable.format(color = false)).contains("Hotspot       :\n  1–2: cold `\\uD800`\n"))
    assert(clue(vulnerable.toString).contains(s"Hotspot       : /^$BLUE_B\\uD800$RESET(a|a)*\\uDE00$$/\n"))

  test("Diagnostics.Dialect.from"):
    import Diagnostics.Dialect.*
    for (dialect, expected) <- Seq(
        Dialect.JavaScript(Dialect.JavaScript.Usage.MatchLoop) -> JavaScript,
        Dialect.Java() -> Java,
        Dialect.DotNet() -> DotNet,
        Dialect.PCRE() -> PCRE,
        Dialect.Python(Dialect.Python.Type.Bytes) -> Python(Dialect.Python.Type.Bytes),
        Dialect.PythonRegex() -> PythonRegex(Dialect.Python.Type.Str),
        Dialect.Ruby(Dialect.Ruby.Encoding.ASCII8Bit) -> Ruby(Dialect.Ruby.Encoding.ASCII8Bit),
        Dialect.Perl(utf8 = false, PerlSource.String) -> Perl(utf8 = false, PerlSource.String),
        Dialect.ICU() -> ICU,
        Dialect.BoostRegex(Dialect.BoostRegex.Type.U32Regex) -> BoostRegex(Dialect.BoostRegex.Type.U32Regex)
      )
    do
      assertEquals(from(dialect), expected)
      assertEquals(expected.name, dialect.name)

  test("Diagnostics.Unknown: refuted attacks require the unit mode"):
    intercept[IllegalArgumentException]:
      Diagnostics.Unknown(
        "",
        "",
        Diagnostics.Dialect.JavaScript,
        None,
        None,
        Diagnostics.ErrorKind.Timeout,
        Seq(refutedAttack),
        None
      )

  test("Diagnostics.Checker#toString"):
    assertEquals(Seq(Diagnostics.Checker.Automaton, Diagnostics.Checker.Fuzz).map(_.toString), Seq("automaton", "fuzz"))

  test("Diagnostics.ErrorKind.from"):
    import Diagnostics.ErrorKind
    assertEquals(ErrorKind.from(new TimeoutException("foo")), ErrorKind.Timeout)
    assertEquals(ErrorKind.from(new CancelException("foo")), ErrorKind.Cancel)
    assertEquals(ErrorKind.from(new UnsupportedException("foo")), ErrorKind.Unsupported("foo"))
    assertEquals(ErrorKind.from(new InvalidRegExpException("foo")), ErrorKind.InvalidRegExp("foo"))
    assertEquals(ErrorKind.from(new InvalidKeepException("foo")), ErrorKind.InvalidKeep("foo"))
    assertEquals(ErrorKind.from(new RuntimeAttacksRefutedException), ErrorKind.RuntimeAttacksRefuted)
    assertEquals(ErrorKind.from(new UnexpectedException("foo")), ErrorKind.Unexpected("foo"))

  test("Diagnostics.ErrorKind#toString"):
    assertEquals(Diagnostics.ErrorKind.Timeout.toString, "timeout")
    assertEquals(Diagnostics.ErrorKind.Cancel.toString, "cancel")
    assertEquals(Diagnostics.ErrorKind.Unsupported("foo").toString, "unsupported (foo)")
    assertEquals(Diagnostics.ErrorKind.InvalidRegExp("foo").toString, "invalid RegExp (foo)")
    assertEquals(Diagnostics.ErrorKind.InvalidKeep("foo").toString, "invalid keep (foo)")
    assertEquals(Diagnostics.ErrorKind.RuntimeAttacksRefuted.toString, "runtime attacks refuted")
    assertEquals(Diagnostics.ErrorKind.Unexpected("foo").toString, "unexpected (foo)")
