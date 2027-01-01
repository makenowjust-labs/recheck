package codes.quine.labs.recheck.codec

import scala.concurrent.duration.Duration
import scala.concurrent.duration.MILLISECONDS

import io.circe.Decoder
import io.circe.DecodingFailure
import io.circe.Json
import io.circe.syntax.*

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.diagnostics.AttackComplexity
import codes.quine.labs.recheck.diagnostics.AttackPattern
import codes.quine.labs.recheck.diagnostics.Diagnostics
import codes.quine.labs.recheck.diagnostics.Diagnostics.ErrorKind
import codes.quine.labs.recheck.diagnostics.Hotspot
import codes.quine.labs.recheck.diagnostics.RefutedAttack
import codes.quine.labs.recheck.diagnostics.RuntimeAttack
import codes.quine.labs.recheck.diagnostics.RuntimeAttackResult
import codes.quine.labs.recheck.diagnostics.UpperBound
import codes.quine.labs.recheck.diagnostics.Warning
import codes.quine.labs.recheck.parameters.AccelerationMode
import codes.quine.labs.recheck.parameters.AlphabetRepresentative
import codes.quine.labs.recheck.parameters.AttackStringCharacteristics
import codes.quine.labs.recheck.parameters.Checker
import codes.quine.labs.recheck.parameters.Parameters
import codes.quine.labs.recheck.repair.Keep
import codes.quine.labs.recheck.repair.Rx
import codes.quine.labs.resyntax.charset.UString
import codes.quine.labs.resyntax.charset.UnitMode
import codes.quine.labs.resyntax.dialect.Dialect
import codes.quine.labs.resyntax.dialect.PerlSource
import codes.quine.labs.resyntax.dialect.UsageKind

class CodecSuite extends munit.FunSuite:

  val refutedAttack: RefutedAttack = RefutedAttack(
    AttackComplexity.Polynomial(2, false),
    AttackPattern(Seq((UnitMode.UTF16.decode(""), UnitMode.UTF16.decode("a"), 0)), UnitMode.UTF16.decode("!"), 2),
    Hotspot(Seq(Hotspot.Spot(0, 2, Hotspot.Hot))),
    RuntimeAttack("python 3.15.0", Duration(1000, MILLISECONDS), RuntimeAttackResult.Finish(Duration(3, MILLISECONDS)))
  )

  test("codec.encodeDiagnostics"):
    assertEquals(
      encodeDiagnostics(
        Diagnostics
          .Safe(
            "a",
            "",
            Diagnostics.Dialect.JavaScript,
            UnitMode.UTF16,
            UsageKind.Match,
            AttackComplexity.Linear,
            Seq.empty,
            Diagnostics.Checker.Fuzz
          )
      ),
      Json.obj(
        "source" := "a",
        "flags" := "",
        "dialect" := Json.obj("name" := "javascript"),
        "unitMode" := "utf16",
        "usage" := "match",
        "status" := "safe",
        "complexity" := AttackComplexity.Linear.asInstanceOf[AttackComplexity],
        "upperBound" := Json.Null,
        "refutedAttacks" := Json.arr(),
        "warnings" := Json.arr(),
        "checker" := Diagnostics.Checker.Fuzz
      )
    )
    val upperBound = UpperBound(AttackComplexity.Polynomial(2, false), Hotspot(Seq(Hotspot.Spot(0, 1, Hotspot.Hot))))
    assertEquals(
      encodeDiagnostics(
        Diagnostics.Safe(
          "a*a*!",
          "",
          Diagnostics.Dialect.JavaScript,
          UnitMode.UTF16,
          UsageKind.Match,
          AttackComplexity.Safe(true),
          Seq.empty,
          Diagnostics.Checker.Fuzz,
          Some(upperBound)
        )
      ).hcursor.downField("upperBound").focus,
      Some(
        Json.obj(
          "complexity" := Json.obj(
            "type" := "polynomial",
            "degree" := 2,
            "summary" := "2nd degree polynomial",
            "isFuzz" := false
          ),
          "hotspot" := Json.arr(Json.obj("start" := 0, "end" := 1, "temperature" := "hot"))
        )
      )
    )
    assertEquals(
      encodeDiagnostics(
        Diagnostics.Safe(
          "a*a*!",
          "",
          Diagnostics.Dialect.Python(Dialect.Python.Type.Str),
          UnitMode.CodePoint,
          UsageKind.Match,
          AttackComplexity.Safe(true),
          Seq(refutedAttack),
          Diagnostics.Checker.Fuzz
        )
      ).hcursor.downField("refutedAttacks").focus,
      Some(
        Json.arr(
          encodeRefutedAttack(Diagnostics.Dialect.Python(Dialect.Python.Type.Str), UnitMode.CodePoint)(refutedAttack)
        )
      )
    )
    assertEquals(
      encodeDiagnostics(
        Diagnostics.Vulnerable(
          "(a|a)*$",
          "",
          Diagnostics.Dialect.JavaScript,
          UnitMode.UTF16,
          UsageKind.Match,
          AttackComplexity.Exponential(false),
          AttackPattern(
            Seq((UnitMode.UTF16.decode(""), UnitMode.UTF16.decode("a"), 0)),
            UnitMode.UTF16.decode("\u0000"),
            17
          ),
          Hotspot(Seq(Hotspot.Spot(1, 2, Hotspot.Hot), Hotspot.Spot(3, 4, Hotspot.Hot))),
          None,
          Seq.empty,
          Diagnostics.Checker.Automaton
        )
      ),
      Json.obj(
        "source" := "(a|a)*$",
        "flags" := "",
        "dialect" := Json.obj("name" := "javascript"),
        "unitMode" := "utf16",
        "usage" := "match",
        "status" := "vulnerable",
        "complexity" := AttackComplexity.Exponential(false).asInstanceOf[AttackComplexity],
        "attack" -> encodeAttackPattern(Diagnostics.Dialect.JavaScript, UnitMode.UTF16)(
          AttackPattern(
            Seq((UnitMode.UTF16.decode(""), UnitMode.UTF16.decode("a"), 0)),
            UnitMode.UTF16.decode("\u0000"),
            17
          )
        ),
        "hotspot" := Hotspot(Seq(Hotspot.Spot(1, 2, Hotspot.Hot), Hotspot.Spot(3, 4, Hotspot.Hot))),
        "runtimeAttack" := Json.Null,
        "upperBound" := Json.Null,
        "refutedAttacks" := Json.arr(),
        "warnings" := Json.arr(),
        "checker" := Diagnostics.Checker.Automaton
      )
    )
    val runtimeAttack = RuntimeAttack("python 3.15.0", Duration(1000, MILLISECONDS), RuntimeAttackResult.Timeout)
    assertEquals(
      encodeDiagnostics(
        Diagnostics.Vulnerable(
          "(a|a)*$",
          "",
          Diagnostics.Dialect.JavaScript,
          UnitMode.UTF16,
          UsageKind.Match,
          AttackComplexity.Exponential(false),
          AttackPattern(Seq.empty, UnitMode.UTF16.decode(""), 0),
          Hotspot(Seq.empty),
          Some(runtimeAttack),
          Seq.empty,
          Diagnostics.Checker.Automaton
        )
      ).hcursor.downField("runtimeAttack").focus,
      Some(encodeRuntimeAttack(runtimeAttack))
    )
    assertEquals(
      encodeDiagnostics(
        Diagnostics
          .Unknown(
            "",
            "#",
            Diagnostics.Dialect.JavaScript,
            None,
            None,
            ErrorKind.InvalidRegExp("unknown flag"),
            Seq.empty,
            None
          )
      ),
      Json.obj(
        "source" := "",
        "flags" := "#",
        "dialect" := Json.obj("name" := "javascript"),
        "unitMode" := Json.Null,
        "usage" := Json.Null,
        "status" := "unknown",
        "error" := ErrorKind.InvalidRegExp("unknown flag").asInstanceOf[ErrorKind],
        "upperBound" := Json.Null,
        "refutedAttacks" := Json.arr(),
        "warnings" := Json.arr(),
        "checker" := None
      )
    )
    assertEquals(
      encodeDiagnostics(
        Diagnostics.Unknown(
          "a*a*!",
          "",
          Diagnostics.Dialect.JavaScript,
          Some(UnitMode.UTF16),
          Some(UsageKind.Match),
          ErrorKind.RuntimeAttacksRefuted,
          Seq(refutedAttack),
          Some(Diagnostics.Checker.Fuzz),
          Some(upperBound),
          Seq(Warning.AttackStringTooLong("foo"))
        )
      ),
      Json.obj(
        "source" := "a*a*!",
        "flags" := "",
        "dialect" := Json.obj("name" := "javascript"),
        "unitMode" := "utf16",
        "usage" := "match",
        "status" := "unknown",
        "error" := Json.obj("kind" := "runtime-attacks-refuted"),
        "upperBound" := encodeUpperBound(upperBound),
        "refutedAttacks" := Json.arr(
          encodeRefutedAttack(Diagnostics.Dialect.JavaScript, UnitMode.UTF16)(refutedAttack)
        ),
        "warnings" := Json.arr(Json.obj("kind" := "attack-string-too-long", "message" := "foo")),
        "checker" := "fuzz"
      )
    )
    for d <- Seq(
        Diagnostics.Safe(
          "\ud800",
          "",
          Diagnostics.Dialect.JavaScript,
          UnitMode.UTF16,
          UsageKind.Match,
          AttackComplexity.Linear,
          Seq.empty,
          Diagnostics.Checker.Fuzz
        ),
        Diagnostics.Vulnerable(
          "\ud800",
          "",
          Diagnostics.Dialect.JavaScript,
          UnitMode.UTF16,
          UsageKind.Match,
          AttackComplexity.Exponential(false),
          AttackPattern(Seq.empty, UString.empty, 0),
          Hotspot(Seq.empty),
          None,
          Seq.empty,
          Diagnostics.Checker.Automaton
        ),
        Diagnostics.Unknown("\ud800", "", Diagnostics.Dialect.JavaScript, None, None, ErrorKind.Cancel, Seq.empty, None)
      )
    do assertEquals(encodeDiagnostics(d).hcursor.get[Json]("source"), Right(Json.arr(Json.fromInt(0xd800))))

  test("codec.decodeDiagnostics"):
    val python = Diagnostics.Dialect.Python(Dialect.Python.Type.Str)
    val upperBound = UpperBound(AttackComplexity.Polynomial(2, false), Hotspot(Seq(Hotspot.Spot(0, 1, Hotspot.Warm))))
    for d <- Seq(
        Diagnostics.Safe(
          "a*a*!",
          "i",
          python,
          UnitMode.CodePoint,
          UsageKind.Match,
          AttackComplexity.Safe(true),
          Seq(refutedAttack),
          Diagnostics.Checker.Fuzz,
          Some(upperBound),
          Seq(Warning.AttackStringTooLong("foo"))
        ),
        Diagnostics.Vulnerable(
          "\ud800(a|a)*$",
          "",
          python,
          UnitMode.CodePoint,
          UsageKind.FullMatch,
          AttackComplexity.Exponential(false),
          refutedAttack.attack,
          Hotspot(Seq(Hotspot.Spot(2, 3, Hotspot.Hot), Hotspot.Spot(4, 5, Hotspot.Cold))),
          Some(RuntimeAttack("python 3.15.0", Duration.Inf, RuntimeAttackResult.Timeout)),
          Seq(refutedAttack),
          Diagnostics.Checker.Automaton,
          Some(UpperBound(AttackComplexity.Linear, Hotspot.empty)),
          Seq(Warning.RuntimeAttackUnsupported("foo"), Warning.AttackStringTooLong("bar"))
        ),
        Diagnostics.Unknown(
          "a*a*!",
          "",
          python,
          Some(UnitMode.CodePoint),
          Some(UsageKind.Match),
          ErrorKind.RuntimeAttacksRefuted,
          Seq(refutedAttack),
          Some(Diagnostics.Checker.Fuzz),
          Some(upperBound),
          Seq(Warning.RuntimeAttackUnsupported("foo"))
        ),
        Diagnostics.Unknown("(", "", python, None, None, ErrorKind.InvalidRegExp("foo"), Seq.empty, None)
      )
    do
      val decoded = decodeDiagnostics.decodeJson(encodeDiagnostics(d))
      assertEquals(decoded, Right(d))
      for color <- Seq(false, true) do assertEquals(decoded.map(_.format(color)), Right(d.format(color)))
    assertEquals(
      decodeDiagnostics.decodeJson(Json.obj("status" := "foo")).left.map(_.message),
      Left("Unknown status: foo")
    )

  test("codec.encodeDiagnostics: flags with a lone surrogate"):
    val error = ErrorKind.InvalidRegExp("foo")
    val diagnostics =
      Diagnostics.Unknown("a", "\ud800", Diagnostics.Dialect.JavaScript, None, None, error, Seq.empty, None)
    val json = encodeDiagnostics(diagnostics)
    assertEquals(json.hcursor.get[Json]("flags"), Right(Json.arr(Json.fromInt(0xd800))))
    assertEquals(decodeDiagnostics.decodeJson(json), Right(diagnostics))

  test("codec.encodeWarning"):
    assertEquals(
      encodeWarning(Warning.RuntimeAttackUnsupported("foo")),
      Json.obj("kind" := "runtime-attack-unsupported", "message" := "foo")
    )
    assertEquals(
      encodeWarning(Warning.AttackStringTooLong("foo")),
      Json.obj("kind" := "attack-string-too-long", "message" := "foo")
    )

  test("codec.decodeWarning"):
    for warning <- Seq(Warning.RuntimeAttackUnsupported("foo"), Warning.AttackStringTooLong("foo"))
    do assertEquals(decodeWarning.decodeJson(encodeWarning(warning)), Right(warning))
    assertEquals(decodeWarning.decodeJson(Json.obj("kind" := "foo")).left.map(_.message), Left("Unknown warning: foo"))

  test("codec.encodeRefutedAttack"):
    assertEquals(
      encodeRefutedAttack(Diagnostics.Dialect.Python(Dialect.Python.Type.Str), UnitMode.CodePoint)(refutedAttack),
      Json.obj(
        "complexity" := Json.obj(
          "type" := "polynomial",
          "degree" := 2,
          "summary" := "2nd degree polynomial",
          "isFuzz" := false
        ),
        "attack" := Json.obj(
          "pumps" := Json.arr(Json.obj("prefix" := "", "pump" := "a", "bias" := 0)),
          "suffix" := "!",
          "base" := 2,
          "string" := "aa!",
          "pattern" := "'a' * 2 + '!'"
        ),
        "hotspot" := Json.arr(Json.obj("start" := 0, "end" := 2, "temperature" := "hot")),
        "runtimeAttack" := Json.obj(
          "runtime" := "python 3.15.0",
          "timeout" := 1000,
          "result" := Json.obj("kind" := "finish", "time" := 3),
          "isConfirmed" := false
        )
      )
    )

  test("codec.encodeUnitMode"):
    assertEquals(encodeUnitMode(UnitMode.UTF16), "utf16".asJson)
    assertEquals(encodeUnitMode(UnitMode.UTF16CodePoint), "utf16-code-point".asJson)
    assertEquals(encodeUnitMode(UnitMode.CodePoint), "code-point".asJson)
    assertEquals(encodeUnitMode(UnitMode.ScalarValue), "scalar-value".asJson)
    assertEquals(encodeUnitMode(UnitMode.Byte), "byte".asJson)

  test("codec.decodeUnitMode"):
    for unitMode <- UnitMode.values do
      assertEquals(decodeUnitMode.decodeJson(encodeUnitMode(unitMode)), Right(unitMode))
    assertEquals(decodeUnitMode.decodeJson("ucs2".asJson).left.map(_.message), Left("Unknown unit mode: ucs2"))

  test("codec.encodeChecker"):
    assertEquals(encodeChecker(Diagnostics.Checker.Fuzz), "fuzz".asJson)
    assertEquals(encodeChecker(Diagnostics.Checker.Automaton), "automaton".asJson)

  test("codec.decodeDiagnosticsChecker"):
    for checker <- Diagnostics.Checker.values do
      assertEquals(decodeDiagnosticsChecker.decodeJson(encodeChecker(checker)), Right(checker))
    assertEquals(decodeDiagnosticsChecker.decodeJson("auto".asJson).left.map(_.message), Left("Unknown checker: auto"))

  test("codec.encodeAttackComplexity"):
    assertEquals(
      encodeAttackComplexity(AttackComplexity.Constant),
      Json.obj("type" := "constant", "summary" := "constant", "isFuzz" := false)
    )
    assertEquals(
      encodeAttackComplexity(AttackComplexity.Linear),
      Json.obj("type" := "linear", "summary" := "linear", "isFuzz" := false)
    )
    assertEquals(
      encodeAttackComplexity(AttackComplexity.Safe(true)),
      Json.obj("type" := "safe", "summary" := "safe (fuzz)", "isFuzz" := true)
    )
    assertEquals(
      encodeAttackComplexity(AttackComplexity.Polynomial(2, false)),
      Json.obj("type" := "polynomial", "degree" := 2, "summary" := "2nd degree polynomial", "isFuzz" := false)
    )
    assertEquals(
      encodeAttackComplexity(AttackComplexity.Exponential(false)),
      Json.obj("type" := "exponential", "summary" := "exponential", "isFuzz" := false)
    )

  test("codec.decodeAttackComplexity"):
    val safe = Seq(AttackComplexity.Constant, AttackComplexity.Linear, AttackComplexity.Safe(true))
    val vulnerable = Seq(AttackComplexity.Polynomial(2, true), AttackComplexity.Exponential(false))
    for complexity <- safe ++ vulnerable do
      assertEquals(decodeAttackComplexity.decodeJson(encodeAttackComplexity(complexity)), Right(complexity))
    for complexity <- safe do assert(decodeVulnerableComplexity.decodeJson(encodeAttackComplexity(complexity)).isLeft)
    for complexity <- vulnerable do assert(decodeSafeComplexity.decodeJson(encodeAttackComplexity(complexity)).isLeft)
    assertEquals(
      decodeAttackComplexity.decodeJson(Json.obj("type" := "foo")).left.map(_.message),
      Left("Unknown complexity: foo")
    )

  test("codec.encodeAttackPattern"):
    val attack = AttackPattern(
      Seq((UnitMode.UTF16.decode("a"), UnitMode.UTF16.decode("b"), 2)),
      UnitMode.UTF16.decode("c"),
      0
    )
    assertEquals(
      encodeAttackPattern(Diagnostics.Dialect.JavaScript, UnitMode.UTF16)(attack),
      Json.obj(
        "pumps" := Json.arr(Json.obj("prefix" := "a", "pump" := "b", "bias" := 2)),
        "suffix" := "c",
        "base" := 0,
        "string" := "abbc",
        "pattern" := "'a' + 'b'.repeat(2) + 'c'"
      )
    )
    assertEquals(
      encodeAttackPattern(Diagnostics.Dialect.Python(Dialect.Python.Type.Str), UnitMode.CodePoint)(attack).hcursor
        .get[String]("pattern"),
      Right("'a' + 'b' * 2 + 'c'")
    )
    // The units of the mode are written in the string of UTF-16.
    val astral = AttackPattern(Seq.empty, UString(0x1f600), 0)
    assertEquals(
      encodeAttackPattern(Diagnostics.Dialect.JavaScript, UnitMode.UTF16CodePoint)(astral).hcursor
        .get[String]("string"),
      Right("😀")
    )
    val utf16 = AttackPattern(Seq.empty, UString(0xd83d, 0xde00), 0)
    assertEquals(
      encodeAttackPattern(Diagnostics.Dialect.JavaScript, UnitMode.UTF16)(utf16).hcursor.get[String]("string"),
      Right("😀")
    )

  test("codec.encodeHotspot"):
    assertEquals(
      encodeHotspot(Hotspot(Seq(Hotspot.Spot(1, 2, Hotspot.Hot)))),
      Json.arr(Json.obj("start" := 1, "end" := 2, "temperature" := "hot"))
    )

  test("codec.decodeHotspot"):
    def decode(start: Int, end: Int, temperature: String): Either[String, Hotspot] =
      decodeHotspot("ab")
        .decodeJson(Json.arr(Json.obj("start" := start, "end" := end, "temperature" := temperature)))
        .left
        .map(_.message)

    assertEquals(decode(0, 2, "hot"), Right(Hotspot(Seq(Hotspot.Spot(0, 2, Hotspot.Hot)))))
    assertEquals(decode(1, 2, "foo"), Left("Unknown temperature: foo"))
    for (start, end) <- Seq((-1, 1), (2, 1), (1, 3)) do
      assertEquals(decode(start, end, "hot"), Left(s"Hotspot out of the source: $start-$end"))
    val overlapping = Hotspot(Seq(Hotspot.Spot(0, 3, Hotspot.Cold), Hotspot.Spot(1, 2, Hotspot.Hot)))
    assertEquals(
      decodeHotspot("abcd").decodeJson(encodeHotspot(overlapping)).left.map(_.message),
      Left("Overlapping hotspots")
    )

  test("codec.encodeRuntimeAttack"):
    assertEquals(
      encodeRuntimeAttack(RuntimeAttack("node v26.11.1", Duration(1000, MILLISECONDS), RuntimeAttackResult.Timeout)),
      Json.obj(
        "runtime" := "node v26.11.1",
        "timeout" := 1000,
        "result" := Json.obj("kind" := "timeout"),
        "isConfirmed" := true
      )
    )
    assertEquals(
      encodeRuntimeAttack(
        RuntimeAttack("ruby 4.0.7", Duration.Inf, RuntimeAttackResult.Finish(Duration(3, MILLISECONDS)))
      ),
      Json.obj(
        "runtime" := "ruby 4.0.7",
        "timeout" := Json.Null,
        "result" := Json.obj("kind" := "finish", "time" := 3),
        "isConfirmed" := false
      )
    )
    assertEquals(
      encodeRuntimeAttackResult(RuntimeAttackResult.EngineLimit("Backtrack limit exhausted")),
      Json.obj("kind" := "engine-limit", "message" := "Backtrack limit exhausted")
    )
    assertEquals(
      encodeRuntimeAttackResult(RuntimeAttackResult.EngineError("StackOverflowError")),
      Json.obj("kind" := "engine-error", "message" := "StackOverflowError")
    )

  test("codec.decodeRuntimeAttackResult"):
    for result <- Seq(
        RuntimeAttackResult.Finish(Duration(3, MILLISECONDS)),
        RuntimeAttackResult.Timeout,
        RuntimeAttackResult.EngineLimit("foo"),
        RuntimeAttackResult.EngineError("foo")
      )
    do assertEquals(decodeRuntimeAttackResult.decodeJson(encodeRuntimeAttackResult(result)), Right(result))
    assertEquals(
      decodeRuntimeAttackResult.decodeJson(Json.obj("kind" := "foo")).left.map(_.message),
      Left("Unknown result of a runtime attack: foo")
    )

  test("codec.encodeRx"):
    val js: Diagnostics.Dialect = Diagnostics.Dialect.JavaScript
    val linear = AttackComplexity.Linear
    assertEquals(
      encodeRx(Rx.Safe("a", "", js)),
      Json.obj("source" := "a", "flags" := "", "dialect" := js, "status" := "safe")
    )
    assertEquals(
      encodeRx(Rx.Unknown("(", "", js, Some(ErrorKind.InvalidRegExp("foo")))),
      Json.obj(
        "source" := "(",
        "flags" := "",
        "dialect" := js,
        "status" := "unknown",
        "error" := Json.obj("kind" := "invalid", "message" := "foo")
      )
    )
    assertEquals(encodeRx(Rx.Unknown("a", "", js, None)).hcursor.downField("error").focus, Some(Json.Null))
    def repaired(kind: Rx.ComparisonKind): Json =
      encodeRx(
        Rx.Repaired(
          "^(a+)+$",
          "g",
          js,
          UnitMode.UTF16,
          UsageKind.MatchLoop,
          "^(a+)$",
          Seq(Rx.Edit(Seq(Rx.Change(5, 6, "")))),
          linear,
          Rx.Comparison(kind, Seq(0, 1, 2), Seq(0, 1)),
          isTimeout = true
        )
      )
    assertEquals(
      repaired(Rx.ComparisonKind.Same),
      Json.obj(
        "source" := "^(a+)+$",
        "flags" := "g",
        "dialect" := js,
        "unitMode" := "utf16",
        "usage" := "match-loop",
        "status" := "repaired",
        "repaired" := "^(a+)$",
        "edits" := Seq(Json.obj("changes" := Seq(Json.obj("start" := 5, "end" := 6, "text" := "")))),
        "complexity" := (AttackComplexity.Linear: AttackComplexity),
        "comparison" := Json.obj("kind" := "same", "requested" := Seq(0, 1, 2), "kept" := Seq(0, 1)),
        "isTimeout" := true
      )
    )
    val counterexample = Rx.Counterexample(UString(0x61, 0x62), Some(Seq(Some((0, 2)), None)), None)
    assertEquals(
      repaired(Rx.ComparisonKind.Different(counterexample)).hcursor.downField("comparison").focus,
      Some(
        Json.obj(
          "kind" := "different",
          "requested" := Seq(0, 1, 2),
          "kept" := Seq(0, 1),
          "input" := "ab",
          "original" := Json.arr(Json.arr(0.asJson, 2.asJson), Json.Null),
          "repaired" := Json.Null
        )
      )
    )
    assertEquals(
      repaired(Rx.ComparisonKind.Unknown).hcursor.downField("comparison").focus,
      Some(Json.obj("kind" := "unknown", "requested" := Seq(0, 1, 2), "kept" := Seq(0, 1)))
    )
    val s = "\ud800"
    val same = Rx.Comparison(Rx.ComparisonKind.Same, Nil, Nil)
    val lone = Rx.Repaired(s, "", js, UnitMode.UTF16, UsageKind.Match, s, Nil, linear, same, false)
    assertEquals(encodeRx(lone).hcursor.get[Json]("repaired"), Right(Json.arr(Json.fromInt(0xd800))))
    val change = encodeEdit(Rx.Edit(Seq(Rx.Change(0, 1, s)))).hcursor.downField("changes").downArray
    assertEquals(change.get[Json]("text"), Right(Json.arr(Json.fromInt(0xd800))))
    for rx <- Seq(Rx.Safe(s, "", js), lone, Rx.Unknown(s, "", js, None))
    do assertEquals(encodeRx(rx).hcursor.get[Json]("source"), Right(Json.arr(Json.fromInt(0xd800))))

  test("codec.decodeRx"):
    val python = Diagnostics.Dialect.Python(Dialect.Python.Type.Bytes)
    val counterexample =
      Rx.Counterexample(UString(0x61, 0xff), Some(Seq(Some((0, 2)), None)), Some(Seq(Some((2, 2)), Some((1, 2)))))
    val kinds = Seq(
      Rx.ComparisonKind.Same,
      Rx.ComparisonKind.Different(counterexample),
      Rx.ComparisonKind.Different(counterexample.copy(repaired = None)),
      Rx.ComparisonKind.Unknown
    )
    val complexities = Seq(AttackComplexity.Linear, AttackComplexity.Polynomial(2, true))
    val repaired =
      for
        kind <- kinds
        complexity <- complexities
        isTimeout <- Seq(false, true)
      yield Rx.Repaired(
        "(a+)+$",
        "i",
        python,
        UnitMode.Byte,
        UsageKind.FullMatch,
        "\ud800",
        Seq(Rx.Edit(Seq(Rx.Change(0, 1, "\ud800"), Rx.Change(2, 6, ""))), Rx.Edit(Seq(Rx.Change(1, 2, "")))),
        complexity,
        Rx.Comparison(kind, Seq(0, 1, 2), Seq(0, 1)),
        isTimeout
      )
    val unknown = Seq(None, Some(ErrorKind.InvalidKeep("foo"))).map(Rx.Unknown("a", "", python, _))
    for rx <- Rx.Safe("\ud800", "i", python) +: (repaired ++ unknown) do
      assertEquals(decodeRx.decodeJson(encodeRx(rx)), Right(rx))
    assertEquals(
      decodeRx.decodeJson(Json.obj("status" := "foo")).left.map(_.message),
      Left("Unknown status: foo")
    )

  test("codec.encodeRx: flags with a lone surrogate"):
    val rx = Rx.Unknown("a", "\ud800", Diagnostics.Dialect.JavaScript, Some(ErrorKind.InvalidRegExp("foo")))
    val json = encodeRx(rx)
    assertEquals(json.hcursor.get[Json]("flags"), Right(Json.arr(Json.fromInt(0xd800))))
    assertEquals(decodeRx.decodeJson(json), Right(rx))

  test("codec.decodeEdits"):
    def decode(edits: Seq[(Int, Int, String)]*): Either[String, Seq[Rx.Edit]] =
      val json = edits.map(changes => encodeEdit(Rx.Edit(changes.map(Rx.Change(_, _, _))))).asJson
      decodeEdits("abc", "ac").decodeJson(json).left.map(_.message)

    assertEquals(decode(Seq((1, 2, ""))), Right(Seq(Rx.Edit(Seq(Rx.Change(1, 2, ""))))))
    // The positions of an edit are in the source after the edits before it.
    assert(clue(decode(Seq((3, 3, "d")), Seq((1, 2, ""), (3, 4, "")))).isRight)
    val invalid = Seq(
      Seq(Seq((-1, 1, ""))),
      Seq(Seq((2, 1, ""))),
      Seq(Seq((1, 4, ""))),
      Seq(Seq((1, 2, ""), (0, 1, ""))),
      Seq(Seq((0, 2, ""), (1, 3, ""))),
      Seq(Seq((1, 2, "")), Seq((2, 3, "")))
    )
    for edits <- invalid do
      assertEquals(decode(edits*), Left("Changes out of the source or not in the order"), clue(edits))
    for edits <- Seq(Seq.empty, Seq(Seq((0, 1, "")))) do
      assertEquals(decode(edits*), Left("Edits that do not make the repaired source"), clue(edits))

  test("codec.decodeComparison"):
    def decode(json: Json): Either[String, Rx.Comparison] =
      decodeComparison(UnitMode.UTF16).decodeJson(json).left.map(_.message)

    assertEquals(
      decode(Json.obj("kind" := "foo", "requested" := Seq(0), "kept" := Seq(0))),
      Left("Unknown comparison: foo")
    )
    for (start, end) <- Seq((-1, 1), (2, 1), (1, 3)) do
      val json = Json.obj(
        "kind" := "different",
        "requested" := Seq(0),
        "kept" := Seq(0),
        "input" := "ab",
        "original" := Json.arr(Json.arr(start.asJson, end.asJson)),
        "repaired" := Json.Null
      )
      assertEquals(decode(json), Left(s"Capture out of the input: $start-$end"))

  test("codec.decodeRx: captures other than the kept ones"):
    val span = Some((0, 1))
    for (kept, captures) <- Seq((Seq(0), Seq.empty), (Seq(0), Seq(span, None)), (Seq.empty, Seq(span))) do
      for counterexample <- Seq(
          Rx.Counterexample(UString(0x61), Some(captures), None),
          Rx.Counterexample(UString(0x61), None, Some(captures))
        )
      do
        val rx = Rx.Repaired(
          "a",
          "",
          Diagnostics.Dialect.JavaScript,
          UnitMode.UTF16,
          UsageKind.Match,
          "b",
          Seq(Rx.Edit(Seq(Rx.Change(0, 1, "b")))),
          AttackComplexity.Linear,
          Rx.Comparison(Rx.ComparisonKind.Different(counterexample), kept, kept),
          isTimeout = false
        )
        assertEquals(
          decodeRx.decodeJson(encodeRx(rx)).left.map(_.message),
          Left(s"Captures other than the kept ones: ${captures.size} for ${kept.size}")
        )

  test("codec.decodeKeep"):
    assertEquals(decodeKeep.decodeJson("all".asJson), Right(Keep.All))
    assertEquals(decodeKeep.decodeJson("named".asJson), Right(Keep.Named))
    assertEquals(decodeKeep.decodeJson("match-range".asJson), Right(Keep.MatchRange))
    assertEquals(decodeKeep.decodeJson("match".asJson), Right(Keep.Match))
    assertEquals(decodeKeep.decodeJson(Json.arr(1.asJson, "year".asJson)), Right(Keep.Captures(Seq(1, "year"))))
    assertEquals(decodeKeep.decodeJson("foo".asJson), Left(DecodingFailure("Unknown keep: foo", List.empty)))
    assertEquals(
      decodeKeep.decodeJson(Json.arr(true.asJson)),
      Left(DecodingFailure("Keep must be capture numbers and names", List.empty))
    )
    assertEquals(
      decodeKeep.decodeJson(1.asJson),
      Left(DecodingFailure("Keep must be a string or an array", List.empty))
    )

  test("codec.decodeKeep: a number that no capture has"):
    val keep = decodeKeep.decodeJson(Json.arr(Json.fromLong(2147483648L), Json.fromInt(-1), Json.fromDoubleOrNull(1.5)))
    assertEquals(keep, Right(Keep.Captures(Seq("2147483648", -1, "1.5"))))

  test("codec.encodeErrorKind"):
    assertEquals(encodeErrorKind(ErrorKind.Timeout), Json.obj("kind" := "timeout"))
    assertEquals(encodeErrorKind(ErrorKind.Cancel), Json.obj("kind" := "cancel"))
    assertEquals(encodeErrorKind(ErrorKind.Unsupported("foo")), Json.obj("kind" := "unsupported", "message" := "foo"))
    assertEquals(encodeErrorKind(ErrorKind.InvalidRegExp("foo")), Json.obj("kind" := "invalid", "message" := "foo"))
    assertEquals(
      encodeErrorKind(ErrorKind.InvalidKeep("foo")),
      Json.obj("kind" := "invalid-keep", "message" := "foo")
    )
    assertEquals(encodeErrorKind(ErrorKind.RuntimeAttacksRefuted), Json.obj("kind" := "runtime-attacks-refuted"))
    assertEquals(encodeErrorKind(ErrorKind.Unexpected("foo")), Json.obj("kind" := "unexpected", "message" := "foo"))
    for error <- Seq(ErrorKind.Unsupported("\ud800"), ErrorKind.InvalidRegExp("\ud800"), ErrorKind.Unexpected("\ud800"))
    do assertEquals(encodeErrorKind(error).hcursor.get[Json]("message"), Right(Json.arr(Json.fromInt(0xd800))))

  test("codec.decodeErrorKind"):
    for error <- Seq(
        ErrorKind.Timeout,
        ErrorKind.Cancel,
        ErrorKind.Unsupported("foo"),
        ErrorKind.InvalidRegExp("\ud800"),
        ErrorKind.InvalidKeep("foo"),
        ErrorKind.RuntimeAttacksRefuted,
        ErrorKind.Unexpected("foo")
      )
    do assertEquals(decodeErrorKind.decodeJson(encodeErrorKind(error)), Right(error))
    assertEquals(decodeErrorKind.decodeJson(Json.obj("kind" := "foo")).left.map(_.message), Left("Unknown error: foo"))

  test("codec.encodeString"):
    assertEquals(encodeString("a😀"), Json.fromString("a😀"))
    assertEquals(encodeString("a\ud800"), Json.arr(Json.fromInt(0x61), Json.fromInt(0xd800)))

  test("codec.encodeUString"):
    assertEquals(encodeUString(UnitMode.UTF16)(UString(0x61, 0xd83d, 0xde00)), Json.fromString("a😀"))
    assertEquals(encodeUString(UnitMode.CodePoint)(UString(0x61, 0x1f600)), Json.fromString("a😀"))
    assertEquals(encodeUString(UnitMode.Byte)(UString(0x61, 0x7f)), Json.fromString("a\u007f"))

    // A string that does not read back as the units is an array of them.
    assertEquals(
      encodeUString(UnitMode.UTF16)(UString(0x61, 0xd800)),
      Json.arr(Json.fromInt(0x61), Json.fromInt(0xd800))
    )
    for unitMode <- Seq(UnitMode.UTF16CodePoint, UnitMode.CodePoint) do
      assertEquals(encodeUString(unitMode)(UString(0xdc00)), Json.arr(Json.fromInt(0xdc00)))
    assertEquals(encodeUString(UnitMode.ScalarValue)(UString(0x61, 0x1f600)), Json.fromString("a😀"))
    assertEquals(encodeUString(UnitMode.Byte)(UString(0x61, 0x80)), Json.arr(Json.fromInt(0x61), Json.fromInt(0x80)))
    assertEquals(
      encodeUString(UnitMode.CodePoint)(UString(0xd800, 0xdc00)),
      Json.arr(Json.fromInt(0xd800), Json.fromInt(0xdc00))
    )

  test("codec.decodeUString"):
    // Each mode decodes what `encodeUString` gives, including a lone surrogate.
    for (unitMode, s) <- Seq(
        UnitMode.UTF16 -> UString(0x61, 0xd83d, 0xde00, 0xd800),
        UnitMode.UTF16CodePoint -> UString(0x61, 0x1f600, 0xd800),
        UnitMode.CodePoint -> UString(0x61, 0x1f600, 0xd800),
        UnitMode.ScalarValue -> UString(0x61, 0x1f600),
        UnitMode.Byte -> UString(0x61, 0xc3, 0xa9, 0xff)
      )
    do assertEquals(decodeUString(unitMode).decodeJson(encodeUString(unitMode)(s)), Right(s))
    assert(clue(decodeUString(UnitMode.Byte).decodeJson("é".asJson)).isRight)
    assertEquals(
      decodeUString(UnitMode.Byte).decodeJson("\u0100".asJson).left.map(_.message),
      Left("Invalid byte string: \u0100")
    )

    assertEquals(
      decodeUString(UnitMode.CodePoint).decodeJson(Json.arr(Json.fromInt(0xd800), Json.fromInt(0xdc00))),
      Right(UString(0xd800, 0xdc00))
    )
    assertEquals(
      decodeUString(UnitMode.Byte).decodeJson(Json.arr(Json.fromInt(0x100))).left.map(_.message),
      Left("Invalid unit in Byte mode: 100")
    )
    assertEquals(
      decodeUString(UnitMode.ScalarValue).decodeJson("\ud800".asJson).left.map(_.message),
      Left("Invalid unit in ScalarValue mode: D800")
    )
    assertEquals(
      decodeUString(UnitMode.ScalarValue).decodeJson(Json.arr(Json.fromInt(0xd800))).left.map(_.message),
      Left("Invalid unit in ScalarValue mode: D800")
    )

  test("codec.decodeUString: a high surrogate followed by a low surrogate"):
    val json = Json.arr(Json.fromInt(0xd800), Json.fromInt(0xdc00))
    for unitMode <- Seq(UnitMode.UTF16, UnitMode.CodePoint) do
      assertEquals(decodeUString(unitMode).decodeJson(json), Right(UString(0xd800, 0xdc00)))
    assertEquals(
      decodeUString(UnitMode.UTF16CodePoint).decodeJson(json).left.map(_.message),
      Left("Invalid units in UTF16CodePoint mode: a high surrogate followed by a low surrogate")
    )
    val reversed = Json.arr(Json.fromInt(0xdc00), Json.fromInt(0xd800))
    assertEquals(decodeUString(UnitMode.UTF16CodePoint).decodeJson(reversed), Right(UString(0xdc00, 0xd800)))

  test("codec.decodeString"):
    for s <- Seq("a😀", "a\ud800") do assertEquals(decodeString.decodeJson(encodeString(s)), Right(s))
    assertEquals(
      decodeString.decodeJson(Json.arr(Json.fromInt(0x10000))).left.map(_.message),
      Left("Invalid unit in UTF16 mode: 10000")
    )

  test("codec.decodeAttackPattern"):
    val attack = AttackPattern(
      Seq((UnitMode.CodePoint.decode("x"), UString(0x1f600), -1), (UString.empty, UnitMode.CodePoint.decode("y"), 2)),
      UString(0),
      17
    )
    val decoder = decodeAttackPattern(UnitMode.CodePoint)
    assertEquals(
      decoder.decodeJson(
        encodeAttackPattern(Diagnostics.Dialect.Python(Dialect.Python.Type.Str), UnitMode.CodePoint)(attack)
      ),
      Right(attack)
    )
    assertEquals(
      decoder.decodeJson(Json.obj("pumps" := Json.arr(), "suffix" := "a")).left.map(_.pathToRootString),
      Left(Some(".base"))
    )

    // A high surrogate followed by a low surrogate, which some repeat count gives, is not a string of `UTF16CodePoint`.
    val paired = AttackPattern(Seq((UString(0xd800), UString(0xdc00), 0)), UString.empty, 1)
    val json = encodeAttackPattern(Diagnostics.Dialect.JavaScript, UnitMode.CodePoint)(paired)
    assertEquals(decodeAttackPattern(UnitMode.CodePoint).decodeJson(json), Right(paired))
    assertEquals(
      decodeAttackPattern(UnitMode.UTF16CodePoint).decodeJson(json).left.map(_.message),
      Left("Invalid attack pattern in UTF16CodePoint mode: a high surrogate followed by a low surrogate")
    )
    // The failure points to the attack pattern in the JSON.
    assertEquals(
      decodeAttackPattern(UnitMode.UTF16CodePoint)
        .at("attack")
        .decodeJson(Json.obj("attack" := json))
        .left
        .map(_.pathToRootString),
      Left(Some(".attack"))
    )

  test("codec.decodeParameters"):

    given decodeLogger: Decoder[Context.Logger] =
      Decoder.decodeUnit.map(_ => null.asInstanceOf[Context.Logger])

    assertEquals(decodeParameters.decodeJson(Json.obj()), Right(Parameters()))
    assertEquals(
      decodeParameters.decodeJson(
        Json.obj(
          "attackTimeout" := Json.Null,
          "dynamicSeedingTimeout" := Json.Null,
          "incubationTimeout" := Json.Null,
          "runtimeAttackCompileTimeout" := Json.Null,
          "runtimeAttackTimeout" := Json.Null
        )
      ),
      Right(
        Parameters(
          attackTimeout = Duration.Inf,
          dynamicSeedingTimeout = Duration.Inf,
          incubationTimeout = Duration.Inf,
          runtimeAttackCompileTimeout = Duration.Inf,
          runtimeAttackTimeout = Duration.Inf
        )
      )
    )
    assertEquals(
      decodeParameters.decodeJson(
        Json.obj(
          "checker" := "fuzz",
          "timeout" := 123,
          "logger" := Json.arr(),
          "maxAttackStringSize" := 123,
          "attackLimit" := 123,
          "attackStringCharacteristics" := "char-class",
          "randomSeed" := 123,
          "maxIteration" := 123,
          "maxSimpleRepeatCount" := 123,
          "dynamicSeedingLimit" := 123,
          "dynamicSeedingTimeout" := 123,
          "maxInitialGenerationSize" := 123,
          "incubationLimit" := 123,
          "incubationTimeout" := 123,
          "maxGeneStringSize" := 123,
          "maxGenerationSize" := 123,
          "maxAttackCandidates" := 123,
          "crossoverSize" := 123,
          "exponentialAttackLimit" := 123,
          "maxExtensionVMIteration" := 123,
          "mutationSize" := 123,
          "attackTimeout" := 123,
          "maxDegree" := 123,
          "maxExtraDegree" := 123,
          "maxIncubationBoundedWidth" := 123,
          "maxBoostIteration" := 123,
          "boundedWidthRatio" := 1.5,
          "accelerationMode" := "off",
          "accelerationHitRatio" := 0.125,
          "alphabetRepresentative" := "smallest",
          "maxRepeatCount" := 123,
          "maxNFASize" := 123,
          "maxDFASize" := 123,
          "maxPatternSize" := 123,
          "dialect" := Json.obj("name" := "perl", "utf8" := false, "source" := "string"),
          "maxRefutedAttacks" := 123,
          "maxRefutedAttackPartSize" := 123,
          "runtimeAttack" := true,
          "repairAttackTimeout" := 123,
          "repairTimeout" := 123
        )
      ),
      Right(
        Parameters(
          checker = Checker.Fuzz,
          timeout = Duration(123, MILLISECONDS),
          logger = Some(null),
          maxAttackStringSize = 123,
          attackLimit = 123,
          attackStringCharacteristics = AttackStringCharacteristics.CharClass,
          randomSeed = 123,
          maxIteration = 123,
          maxSimpleRepeatCount = 123,
          dynamicSeedingLimit = 123,
          dynamicSeedingTimeout = Duration(123, MILLISECONDS),
          maxInitialGenerationSize = 123,
          incubationLimit = 123,
          incubationTimeout = Duration(123, MILLISECONDS),
          maxGeneStringSize = 123,
          maxGenerationSize = 123,
          maxAttackCandidates = 123,
          crossoverSize = 123,
          exponentialAttackLimit = 123,
          maxExtensionVMIteration = 123,
          mutationSize = 123,
          attackTimeout = Duration(123, MILLISECONDS),
          maxDegree = 123,
          maxExtraDegree = 123,
          maxIncubationBoundedWidth = 123,
          maxBoostIteration = 123,
          boundedWidthRatio = 1.5,
          accelerationMode = AccelerationMode.Off,
          accelerationHitRatio = 0.125,
          alphabetRepresentative = AlphabetRepresentative.Smallest,
          maxRepeatCount = 123,
          maxNFASize = 123,
          maxDFASize = 123,
          maxPatternSize = 123,
          dialect = Dialect.Perl(utf8 = false, source = PerlSource.String),
          maxRefutedAttacks = 123,
          maxRefutedAttackPartSize = 123,
          runtimeAttack = true,
          repairAttackTimeout = Duration(123, MILLISECONDS),
          repairTimeout = Duration(123, MILLISECONDS)
        )
      )
    )
    assertEquals(
      decodeParameters.decodeJson(Json.obj("dialect" := Json.obj("name" := "perl", "source" := Json.Null))),
      Right(Parameters(dialect = Dialect.Perl()))
    )
    assert(decodeParameters.decodeJson(Json.obj("dialect" := "xxx")).isLeft)
    // A map has the keys of the schema only.
    val commands = Json.obj("ruby" := "env LC_ALL=C ruby", "python-regex" := "venv/bin/python")
    assertEquals(
      decodeParameters.decodeJson(Json.obj("runtimeAttackCommand" := commands)),
      Right(
        Parameters(runtimeAttackCommand = Map("ruby" -> "env LC_ALL=C ruby", "python-regex" -> "venv/bin/python"))
      )
    )
    assertEquals(
      decodeParameters.decodeJson(Json.obj("runtimeAttackCommand" := Json.obj("xxx" := "foo"))).left.map(_.message),
      Left("Unknown key of runtimeAttackCommand: xxx")
    )
    assert(decodeParameters.decodeJson(Json.obj("runtimeAttackCommand" := Json.obj("ruby" := 1))).isLeft)

  test("codec.decodeDuration"):
    assertEquals(decodeDuration.decodeJson(Json.Null), Right(Duration.Inf))
    assertEquals(decodeDuration.decodeJson(100.asJson), Right(Duration(100, MILLISECONDS)))
    assertEquals(decodeDuration.decodeJson("100".asJson), Right(Duration(100, MILLISECONDS)))
    assertEquals(decodeDuration.decodeJson(Json.True), Left(DecodingFailure("Duration", List.empty)))
    assertEquals(decodeDuration.decodeJson(123.456.asJson), Left(DecodingFailure("Duration", List.empty)))
    assertEquals(decodeDuration.decodeJson("123.456".asJson), Left(DecodingFailure("Duration", List.empty)))

  test("codec.decodeChecker"):
    assertEquals(decodeChecker.decodeJson("auto".asJson), Right(Checker.Auto))
    assertEquals(decodeChecker.decodeJson("automaton".asJson), Right(Checker.Automaton))
    assertEquals(decodeChecker.decodeJson("fuzz".asJson), Right(Checker.Fuzz))
    assertEquals(decodeChecker.decodeJson("xxx".asJson), Left(DecodingFailure("Unknown checker: xxx", List.empty)))

  test("codec.decodeAccelerationMode"):
    assertEquals(decodeAccelerationMode.decodeJson("auto".asJson), Right(AccelerationMode.Auto))
    assertEquals(decodeAccelerationMode.decodeJson("on".asJson), Right(AccelerationMode.On))
    assertEquals(decodeAccelerationMode.decodeJson("off".asJson), Right(AccelerationMode.Off))
    assertEquals(
      decodeAccelerationMode.decodeJson("xxx".asJson),
      Left(DecodingFailure("Unknown acceleration mode: xxx", List.empty))
    )

  test("codec.decodeAlphabetRepresentative"):
    assertEquals(decodeAlphabetRepresentative.decodeJson("pretty".asJson), Right(AlphabetRepresentative.Pretty))
    assertEquals(decodeAlphabetRepresentative.decodeJson("non-latin1".asJson), Right(AlphabetRepresentative.NonLatin1))
    assertEquals(decodeAlphabetRepresentative.decodeJson("smallest".asJson), Right(AlphabetRepresentative.Smallest))
    assertEquals(
      decodeAlphabetRepresentative.decodeJson("xxx".asJson),
      Left(DecodingFailure("Unknown alphabet representative: xxx", List.empty))
    )

  test("codec.decodeAttackStringCharacteristics"):
    def decode(name: String): Decoder.Result[AttackStringCharacteristics] =
      decodeAttackStringCharacteristics.decodeJson(name.asJson)
    assertEquals(decode("none"), Right(AttackStringCharacteristics.None))
    assertEquals(decode("latin1"), Right(AttackStringCharacteristics.Latin1))
    assertEquals(decode("char-class"), Right(AttackStringCharacteristics.CharClass))
    assertEquals(decode("alphabet"), Right(AttackStringCharacteristics.Alphabet))
    assertEquals(decode("xxx"), Left(DecodingFailure("Unknown attack string characteristics: xxx", List.empty)))

  test("codec.decodeDialect"):
    assertEquals(decodeDialect.decodeJson("javascript".asJson), Right(Dialect.JavaScript()))
    assertEquals(decodeDialect.decodeJson("dotnet".asJson), Right(Dialect.DotNet()))
    assertEquals(decodeDialect.decodeJson("pcre".asJson), Right(Dialect.PCRE()))
    assertEquals(decodeDialect.decodeJson("python".asJson), Right(Dialect.Python()))
    assertEquals(decodeDialect.decodeJson("python-regex".asJson), Right(Dialect.PythonRegex()))
    assertEquals(decodeDialect.decodeJson("ruby".asJson), Right(Dialect.Ruby()))
    assertEquals(decodeDialect.decodeJson("perl".asJson), Right(Dialect.Perl()))
    assertEquals(decodeDialect.decodeJson("icu".asJson), Right(Dialect.ICU()))
    assertEquals(decodeDialect.decodeJson("boost-regex".asJson), Right(Dialect.BoostRegex()))
    assertEquals(
      decodeDialect.decodeJson(Json.obj("name" := "boost-regex", "type" := "u32regex")),
      Right(Dialect.BoostRegex(Dialect.BoostRegex.Type.U32Regex))
    )
    assertEquals(decodeDialect.decodeJson("xxx".asJson), Left(DecodingFailure("Unknown dialect: xxx", List.empty)))
    assertEquals(decodeDialect.decodeJson(Json.obj("name" := "javascript")), Right(Dialect.JavaScript()))
    assertEquals(decodeDialect.decodeJson(Json.obj("name" := "java")), Right(Dialect.Java()))
    assertEquals(
      decodeDialect.decodeJson(Json.obj("name" := "python", "type" := "bytes")),
      Right(Dialect.Python(Dialect.Python.Type.Bytes))
    )
    assertEquals(
      decodeDialect.decodeJson(Json.obj("name" := "python-regex", "type" := "bytes")),
      Right(Dialect.PythonRegex(Dialect.Python.Type.Bytes))
    )
    assertEquals(
      decodeDialect.decodeJson(Json.obj("name" := "ruby", "encoding" := "ASCII-8BIT")),
      Right(Dialect.Ruby(Dialect.Ruby.Encoding.ASCII8Bit))
    )
    assertEquals(
      decodeDialect.decodeJson(Json.obj("name" := "java", "usage" := "full-match")),
      Right(Dialect.Java(Dialect.Java.Usage.FullMatch))
    )
    assertEquals(
      decodeDialect.decodeJson(Json.obj("name" := "python", "type" := "bytes", "usage" := "prefix-match")),
      Right(Dialect.Python(Dialect.Python.Type.Bytes, Dialect.Python.Usage.PrefixMatch))
    )
    assertEquals(
      decodeDialect.decodeJson(Json.obj("name" := "python-regex", "usage" := "full-match")),
      Right(Dialect.PythonRegex(usage = Dialect.Python.Usage.FullMatch))
    )
    assertEquals(
      decodeDialect.decodeJson(Json.obj("name" := "ruby", "usage" := "prefix-match")),
      Right(Dialect.Ruby(usage = Dialect.Ruby.Usage.PrefixMatch))
    )
    assertEquals(
      decodeDialect.decodeJson(Json.obj("name" := "icu", "usage" := "prefix-match")),
      Right(Dialect.ICU(Dialect.ICU.Usage.PrefixMatch))
    )
    assertEquals(
      decodeDialect.decodeJson(Json.obj("name" := "boost-regex", "type" := "u32regex", "usage" := "full-match")),
      Right(Dialect.BoostRegex(Dialect.BoostRegex.Type.U32Regex, Dialect.BoostRegex.Usage.FullMatch))
    )
    assertEquals(
      decodeDialect.decodeJson(Json.obj("name" := "perl", "source" := "string", "utf8" := false)),
      Right(Dialect.Perl(utf8 = false, source = PerlSource.String))
    )
    assertEquals(
      decodeDialect.decodeJson(Json.obj("name" := "perl", "utf8" := Json.Null)),
      Right(Dialect.Perl())
    )
    assertEquals(
      decodeDialect.decodeJson(Json.obj("name" := "xxx")),
      Left(DecodingFailure("Unknown dialect: xxx", List.empty))
    )
    assertEquals(
      decodeDialect.decodeJson(Json.obj("name" := "ruby", "encoding" := "str")),
      Left(DecodingFailure("Unknown encoding of ruby: str", List.empty))
    )
    assertEquals(
      decodeDialect.decodeJson(Json.obj("name" := "perl", "source" := "xxx")),
      Left(DecodingFailure("Unknown source of perl: xxx", List.empty))
    )
    assertEquals(
      decodeDialect.decodeJson(Json.obj("name" := "javascript", "usage" := "match-loop")),
      Right(Dialect.JavaScript(Dialect.JavaScript.Usage.MatchLoop))
    )
    assertEquals(
      decodeDialect.decodeJson(Json.obj("name" := "dotnet", "usage" := "match-loop")),
      Right(Dialect.DotNet(Dialect.DotNet.Usage.MatchLoop))
    )
    assertEquals(
      decodeDialect.decodeJson(Json.obj("name" := "pcre", "usage" := "match-loop")),
      Right(Dialect.PCRE(Dialect.PCRE.Usage.MatchLoop))
    )
    assertEquals(
      decodeDialect.decodeJson(Json.obj("name" := "ruby", "usage" := "contiguous-match-loop")),
      Right(Dialect.Ruby(usage = Dialect.Ruby.Usage.ContiguousMatchLoop))
    )
    assertEquals(
      decodeDialect.decodeJson(Json.obj("name" := "perl", "usage" := "match-loop")),
      Right(Dialect.Perl(usage = Dialect.Perl.Usage.MatchLoop))
    )
    assertEquals(
      decodeDialect.decodeJson(Json.obj("name" := "javascript", "usage" := "auto")),
      Right(Dialect.JavaScript(Dialect.JavaScript.Usage.Auto))
    )
    // Ruby has no full match, and JavaScript, .NET, PCRE and Perl have no prefix match and no contiguous match loop.
    assertEquals(
      decodeDialect.decodeJson(Json.obj("name" := "ruby", "usage" := "full-match")),
      Left(DecodingFailure("Unknown usage of ruby: full-match", List.empty))
    )
    for name <- Seq("javascript", "dotnet", "pcre", "perl"); usage <- Seq("prefix-match", "contiguous-match-loop") do
      assertEquals(
        decodeDialect.decodeJson(Json.obj("name" := name, "usage" := usage)),
        Left(DecodingFailure(s"Unknown usage of $name: $usage", List.empty))
      )
    assertEquals(
      decodeDialect.decodeJson(Json.obj("name" := "javascript", "encoding" := "str")),
      Left(DecodingFailure("Unknown setting of javascript: encoding", List.empty))
    )
    assertEquals(
      decodeDialect.decodeJson(Json.obj("name" := "python", "encoding" := "str")),
      Left(DecodingFailure("Unknown setting of python: encoding", List.empty))
    )
    assertEquals(
      decodeDialect.decodeJson(Json.obj("name" := "perl", "encoding" := "bytes")),
      Left(DecodingFailure("Unknown setting of perl: encoding", List.empty))
    )
    assert(decodeDialect.decodeJson(Json.obj("encoding" := "str")).isLeft)
    assert(decodeDialect.decodeJson(Json.obj("name" := "perl", "utf8" := "yes")).isLeft)

  test("codec.encodeDialect"):
    import Diagnostics.Dialect.*
    for dialect <- Seq(JavaScript, Java, DotNet, PCRE, ICU) do
      assertEquals(encodeDialect(dialect), Json.obj("name" := dialect.name))
    assertEquals(encodeDialect(Python(Dialect.Python.Type.Str)), Json.obj("name" := "python", "type" := "str"))
    assertEquals(
      encodeDialect(PythonRegex(Dialect.Python.Type.Bytes)),
      Json.obj("name" := "python-regex", "type" := "bytes")
    )
    assertEquals(
      encodeDialect(BoostRegex(Dialect.BoostRegex.Type.Char)),
      Json.obj("name" := "boost-regex", "type" := "char")
    )
    assertEquals(
      encodeDialect(Ruby(Dialect.Ruby.Encoding.ASCII8Bit)),
      Json.obj("name" := "ruby", "encoding" := "ASCII-8BIT")
    )
    assertEquals(
      encodeDialect(Perl(utf8 = false, PerlSource.Literal)),
      Json.obj("name" := "perl", "utf8" := false, "source" := "literal")
    )

  test("codec.encodeUsageKind"):
    assertEquals(encodeUsageKind(UsageKind.Match), "match".asJson)
    assertEquals(encodeUsageKind(UsageKind.MatchLoop), "match-loop".asJson)

  test("codec.decodeUsageKind"):
    for usage <- UsageKind.values do assertEquals(decodeUsageKind.decodeJson(encodeUsageKind(usage)), Right(usage))
    assertEquals(decodeUsageKind.decodeJson("auto".asJson).left.map(_.message), Left("Unknown usage: auto"))
