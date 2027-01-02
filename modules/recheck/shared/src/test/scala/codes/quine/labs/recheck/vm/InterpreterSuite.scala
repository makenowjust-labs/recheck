package codes.quine.labs.recheck.vm

import scala.concurrent.duration.Duration
import scala.concurrent.duration.MILLISECONDS
import scala.language.implicitConversions
import scala.util.Try

import codes.quine.labs.recheck.AssertionCases
import codes.quine.labs.recheck.CaseFoldingCases
import codes.quine.labs.recheck.ReDoS
import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.exception.UnsupportedException
import codes.quine.labs.recheck.parameters.Parameters
import codes.quine.labs.recheck.vm.Inst.ReadKind
import codes.quine.labs.recheck.vm.Interpreter.Acceleration
import codes.quine.labs.recheck.vm.Interpreter.CoverageItem
import codes.quine.labs.recheck.vm.Interpreter.CoverageLocation
import codes.quine.labs.recheck.vm.Interpreter.FailedPoint
import codes.quine.labs.recheck.vm.Interpreter.Options
import codes.quine.labs.recheck.vm.Interpreter.Result
import codes.quine.labs.recheck.vm.Interpreter.Status
import codes.quine.labs.resyntax.ast.SourceLocation
import codes.quine.labs.resyntax.charset.UString
import codes.quine.labs.resyntax.charset.UnitMode
import codes.quine.labs.resyntax.dialect.Dialect
import codes.quine.labs.resyntax.dialect.Dialect.*
import codes.quine.labs.resyntax.ir.IRBackReferenceChoice
import codes.quine.labs.resyntax.ir.IRBackReferenceFolding
import codes.quine.labs.resyntax.ir.IRBackReferenceSemantics
import codes.quine.labs.resyntax.ir.IRCaseEquivalence

class InterpreterSuite extends munit.FunSuite:

  /** The options without a limit of the steps, which record nothing. */
  val defaultOptions: Options =
    Options(limit = Int.MaxValue, accelerationHitRatio = Parameters.DefaultAccelerationHitRatio)

  given ctx: Context = Context()

  /** Returns a JavaScript back-reference to the index. */
  def ref(index: Int): ReadKind.Ref =
    ReadKind.Ref(
      Seq(index),
      IRBackReferenceSemantics(true, IRBackReferenceChoice.FirstSet),
      IRCaseEquivalence.Identity,
      IRBackReferenceFolding.Simple
    )

  def matches(source: String, flags: String, input: String, opts: Options): Result =
    val t = for
      ir <- Try(ReDoS.parse(source, flags, Dialect.JavaScript()).ir)
      program = ProgramBuilder.build(ir, false)
      result = Interpreter.run(program, ir.unitMode.decode(input), opts)
    yield result
    t.get

  def assertMatches(source: String, flags: String, input: String)(using loc: munit.Location): Unit =
    val opts = defaultOptions
    assertEquals(matches(source, flags, input, opts).status, Status.Ok)
    assertEquals(matches(source, flags, input, opts.copy(acceleration = Acceleration.On)).status, Status.Ok)

  def assertCaptures(source: String, flags: String, input: String)(captures: Seq[Int])(using
      loc: munit.Location
  ): Unit =
    val opts = defaultOptions
    val result1 = matches(source, flags, input, opts)
    assertEquals(result1.status, Status.Ok)
    assertEquals(result1.captures, Some(captures))
    val result2 = matches(source, flags, input, opts.copy(acceleration = Acceleration.On))
    assertEquals(result2.status, Status.Ok)
    assertEquals(result2.captures, Some(captures))

  def assertNotMatches(source: String, flags: String, input: String)(using loc: munit.Location): Unit =
    val opts = defaultOptions
    assertEquals(matches(source, flags, input, opts).status, Status.Fail)
    assertEquals(matches(source, flags, input, opts.copy(acceleration = Acceleration.On)).status, Status.Fail)

  def assertLimit(source: String, flags: String, input: String)(using loc: munit.Location): Unit =
    val opts = defaultOptions.copy(acceleration = Acceleration.On)
    assertEquals(matches(source, flags, input, opts).status, Status.Limit)

  /** Returns the options using acceleration if it is asked for and the program allows it. */
  def options(program: Program, usesAcceleration: Boolean): Options =
    val accelerates = usesAcceleration && program.meta.allowsMemoization
    defaultOptions.copy(acceleration = if accelerates then Acceleration.On else Acceleration.Off)

  def runStatus(
      source: String,
      flags: String,
      dialect: Dialect,
      input: String | UString,
      usesAcceleration: Boolean
  ): Status =
    val ir = ReDoS.parse(source, flags, dialect).ir
    val program = ProgramBuilder.build(ir, false)
    val u = input match
      case s: String  => ir.unitMode.decode(s)
      case u: UString => u
    Interpreter.run(program, u, options(program, usesAcceleration)).status

  def accepts(
      source: String,
      dialect: Dialect,
      input: String | UString,
      flags: String = "",
      matches: Boolean = true
  )(using loc: munit.Location): Unit =
    val expected = if matches then Status.Ok else Status.Fail
    for usesAcceleration <- Seq(false, true) do
      assertEquals(
        runStatus(source, flags, dialect, input, usesAcceleration),
        expected,
        s"/$source/ in $dialect on $input"
      )

  def refutes(source: String, dialect: Dialect, input: String | UString, flags: String = "")(using
      loc: munit.Location
  ): Unit =
    accepts(source, dialect, input, flags, false)

  type Spans = Option[Seq[Option[(Int, Int)]]]

  val NoMatch: Spans = None

  val unset: Option[(Int, Int)] = None

  def g(start: Int, end: Int): Option[(Int, Int)] = Some((start, end))

  given Conversion[Seq[Option[(Int, Int)]], Spans] = Some(_)

  def runSpans(source: String, dialect: Dialect, input: String, usesAcceleration: Boolean): Spans =
    val ir = ReDoS.parse(source, "", dialect).ir
    val program = ProgramBuilder.build(ir, false)
    val result =
      Interpreter.run(program, ir.unitMode.decode(input), options(program, usesAcceleration))
    // The spans drop the unset groups at the end, which Perl does not report.
    result.captures.map: captures =>
      captures
        .grouped(2)
        .map:
          case Seq(s, e) if s >= 0 && e >= 0 => Some((s, e))
          case _                             => None
        .toSeq
        .reverse
        .dropWhile(_.isEmpty)
        .reverse

  def check(source: String, input: String, dialects: Dialect*)(expected: Spans)(using loc: munit.Location): Unit =
    for dialect <- dialects; usesAcceleration <- Seq(false, true) do
      assertEquals(runSpans(source, dialect, input, usesAcceleration), expected, s"/$source/ in $dialect on $input")

  test("Interpreter.run: result"):
    val opts = defaultOptions.copy(
      acceleration = Acceleration.On,
      needsLoopAnalysis = true,
      needsFailedPoints = true,
      needsCoverage = true,
      needsHeatmap = true,
      needsMatchCaptures = true
    )
    val result = matches("^(?:(a+)\\1(?<=\\2(a+)))*", "", "aaaab", opts)
    assertEquals(
      result,
      Result(
        Status.Ok,
        Some(Seq(0, 4, 0, 2, 2, 4)),
        Set.empty,
        Seq((0, 4)),
        Seq(Seq(0, 4, 0, 2, 2, 4)),
        14,
        28,
        Seq((0, 4), (1, 2), (2, 3), (3, 4)),
        Set(
          FailedPoint(CoverageLocation(6, Vector.empty), 4, ReadKind.Char('a'), None),
          FailedPoint(CoverageLocation(9, Vector.empty), 4, ReadKind.Char('a'), None),
          FailedPoint(CoverageLocation(12, Vector.empty), 3, ref(1), Some(UnitMode.UTF16.decode("aaa"))),
          FailedPoint(CoverageLocation(12, Vector.empty), 4, ref(1), Some(UnitMode.UTF16.decode("aaaa"))),
          FailedPoint(CoverageLocation(18, Vector.empty), 0, ReadKind.Char('a'), None),
          FailedPoint(CoverageLocation(21, Vector.empty), 0, ref(2), Some(UnitMode.UTF16.decode("aaaa"))),
          FailedPoint(CoverageLocation(21, Vector.empty), 1, ref(2), Some(UnitMode.UTF16.decode("aaa")))
        ),
        Set(
          CoverageItem(CoverageLocation(1, Vector.empty), true),
          CoverageItem(CoverageLocation(6, Vector.empty), true),
          CoverageItem(CoverageLocation(6, Vector.empty), false),
          CoverageItem(CoverageLocation(9, Vector.empty), true),
          CoverageItem(CoverageLocation(9, Vector.empty), false),
          CoverageItem(CoverageLocation(12, Vector.empty), true),
          CoverageItem(CoverageLocation(12, Vector.empty), false),
          CoverageItem(CoverageLocation(15, Vector.empty), true),
          CoverageItem(CoverageLocation(18, Vector.empty), true),
          CoverageItem(CoverageLocation(18, Vector.empty), false),
          CoverageItem(CoverageLocation(21, Vector.empty), true),
          CoverageItem(CoverageLocation(21, Vector.empty), false)
        ),
        Map(
          SourceLocation(5, 6) -> 4,
          SourceLocation(8, 10) -> 1,
          SourceLocation(14, 16) -> 1,
          SourceLocation(17, 18) -> 4
        )
      )
    )

  test("Interpreter.run: captures of each match"):
    val result = matches("(a)|b", "g", "ab", defaultOptions.copy(needsMatchCaptures = true))
    assertEquals(result.matchCaptures, Seq(Seq(0, 1, 0, 1), Seq(1, 2, -1, -1)))
    assertEquals(matches("(a)|b", "g", "ab", defaultOptions).matchCaptures, Seq.empty)

  test("Interpreter.run: matches/not matches"):
    assertMatches("^a$", "", "a")
    assertNotMatches("^a$", "", "b")

    assertMatches("^a$", "i", "A")
    assertNotMatches("^a$", "i", "B")

    assertMatches("^[ab]$", "i", "A")
    assertMatches("^[ab]$", "i", "B")
    assertNotMatches("^[ab]$", "i", "C")

    assertMatches("^\\w$", "i", "A")
    assertMatches("^\\w$", "i", "B")
    assertNotMatches("^\\w$", "i", " ")

    assertMatches("^.$", "u", "😀")
    assertMatches("(?<=^.)a$", "u", "😀a")
    assertNotMatches("^.$", "", "😀")

    assertMatches("^.$", "", "a")
    assertNotMatches("^.$", "", "\n")

    assertMatches("^.$", "s", "a")
    assertMatches("^.$", "s", "\n")

    assertMatches("^a", "", "a")
    assertMatches("^a", "", "ab")
    assertNotMatches("^a", "", "")
    assertNotMatches("^a", "", "b")

    assertMatches("a$", "", "a")
    assertMatches("a$", "", "aa")
    assertNotMatches("a$", "", "")
    assertNotMatches("a$", "", "b")

    assertMatches("^(a|b)$", "", "a")
    assertMatches("^(a|b)$", "", "b")
    assertNotMatches("^(a|b)$", "", "c")

    assertMatches("^[ab]$", "", "a")
    assertMatches("^[ab]$", "", "b")
    assertNotMatches("^[ab]$", "", "c")

    assertMatches("^[^ab]$", "", "c")
    assertMatches("^[^ab]$", "", "d")
    assertNotMatches("^[^ab]$", "", "a")
    assertNotMatches("^[^ab]$", "", "b")

    assertMatches("^ab$", "", "ab")
    assertNotMatches("^ab$", "", "aa")
    assertNotMatches("^ab$", "", "bb")

    assertMatches("^a*$", "", "")
    assertMatches("^a*$", "", "a")
    assertMatches("^a*$", "", "aaa")
    assertNotMatches("^a*$", "", "aab")
    assertNotMatches("^a*$", "", "aba")

    assertMatches("^a+$", "", "a")
    assertMatches("^a+$", "", "aaa")
    assertNotMatches("^a+$", "", "")
    assertNotMatches("^a+$", "", "aab")
    assertNotMatches("^a+$", "", "aba")

    assertMatches("^a?$", "", "")
    assertMatches("^a?$", "", "a")
    assertNotMatches("^a?$", "", "b")
    assertNotMatches("^a?$", "", "aa")

    assertMatches("^a{2,4}$", "", "aa")
    assertMatches("^a{2,4}$", "", "aaaa")
    assertNotMatches("^a{2,4}$", "", "")
    assertNotMatches("^a{2,4}$", "", "aaaaa")
    assertNotMatches("^a{2,4}$", "", "aba")

    assertMatches("^a{2}$", "", "aa")
    assertNotMatches("^a{2}$", "", "aaa")

    assertMatches("^a{2,}$", "", "aa")
    assertMatches("^a{2,}$", "", "aaa")
    assertNotMatches("^a{2,}$", "", "")
    assertNotMatches("^a{2,}$", "", "a")

    assertMatches("^a{0}$", "", "")
    assertMatches("^(a){0,2}$", "", "")
    assertMatches("^a{0,0}$", "", "")
    assertMatches("^a{1}$", "", "a")
    assertMatches("^a{1,1}$", "", "a")
    assertMatches("^a{0,}$", "", "a")
    assertMatches("^a{1,}$", "", "a")
    assertMatches("^a{1,3}$", "", "a")
    assertMatches("^a{2,3}$", "", "aa")
    assertMatches("^a{0,1}$", "", "a")
    assertMatches("^a{0,2}$", "", "aa")
    assertMatches("^a{2,2}$", "", "aa")
    assertMatches("^a{3}a{3}$", "", "aaaaaa")
    assertMatches("^(?=(a*?)a*)\\1aa$", "", "aa")
    assertMatches("^(?=(a+?)a*)\\1a$", "", "aa")
    assertMatches("^(?=(a??)a*)\\1aa$", "", "aa")
    assertMatches("^(?=(a{2,}?)a*)\\1a$", "", "aaa")
    assertMatches("^(?=(a{0,2}?)a*)\\1a$", "", "a")

    assertMatches("^a*a*$", "", "")
    assertMatches("^a*a*$", "", "aa")

    assertMatches("^(a?)*(a?)*$", "", "")

    assertMatches("\\b", "y", "a")
    assertMatches("a\\b", "y", "a ")
    assertNotMatches("\\b", "y", " ")
    assertNotMatches("a\\b", "y", "aa")

    assertMatches("\\B", "y", " ")
    assertMatches("a\\B", "y", "aa")
    assertNotMatches("\\B", "y", "a")
    assertNotMatches("a\\B", "y", "a ")

    assertMatches("\\n^", "my", "\n")
    assertMatches("^", "my", "")
    assertNotMatches("a^", "my", "a ")

    assertMatches("$", "my", "\n")
    assertMatches("$", "my", "")
    assertNotMatches("$", "my", "a")

    assertMatches("^(a)\\1$", "", "aa")
    assertNotMatches("^(a)\\1$", "", "ab")

    assertMatches("^(?<x>a)\\k<x>$", "", "aa")
    assertNotMatches("^(?<x>a)\\k<x>$", "", "ab")

    assertMatches("^(a\\1)$", "", "a")
    assertNotMatches("^(a\\1)$", "", "aa")

    assertMatches("(?<=^\\1(a))$", "", "aa")
    assertNotMatches("(?<=^\\1(a))$", "", "ba")

    assertMatches("(?<=^(\\1a))$", "", "a")
    assertNotMatches("(?<=^(\\1a))$", "", "aa")

    assertMatches("^(?=a)", "", "a")
    assertNotMatches("^(?=a)", "", "")

    assertMatches("^(?!a)", "", "")
    assertNotMatches("^(?!a)", "", "a")

    assertMatches("(?<=a)$", "", "a")
    assertNotMatches("(?=a)$", "", "")

    assertMatches("(?<!a)$", "", "")
    assertNotMatches("(?<!a)$", "", "a")

    assertMatches("(?<=ab)$", "", "ab")
    assertNotMatches("(?<=ab)$", "", "ba")

    assertMatches("(?<!ab)$", "", "ba")
    assertNotMatches("(?<!ab)$", "", "ab")

    assertLimit("^(a|a)*$", "", "a" * 32 + "b")

  test("Interpreter.run: captures"):
    assertCaptures("a", "", "a")(Seq(0, 1))
    assertCaptures("a", "", "bab")(Seq(1, 2))
    assertCaptures("^(?:(a)|(b))*$", "", "aba")(Seq(0, 3, 2, 3, -1, -1))
    assertCaptures("^(?:(a)|(b))*$", "", "bab")(Seq(0, 3, -1, -1, 2, 3))
    assertCaptures("(?=a)", "", "a")(Seq(0, 0))
    assertCaptures("(?=(a))", "", "a")(Seq(0, 0, 0, 1))
    assertCaptures("(?<=(a))", "", "a")(Seq(1, 1, 0, 1))
    assertCaptures("(?=(a))", "", "a")(Seq(0, 0, 0, 1))
    assertCaptures("(?=(?<=(a))(a))", "", "aa")(Seq(1, 1, 0, 1, 1, 2))
    assertCaptures("(?=(?<!(a))(a))", "", "a")(Seq(0, 0, -1, -1, 0, 1))
    assertCaptures("(?<=(a)(?=(a)))", "", "aa")(Seq(1, 1, 0, 1, 1, 2))
    assertCaptures("(?<=(a)(?!(a)))", "", "a")(Seq(1, 1, 0, 1, -1, -1))
    assertCaptures("^(a*)(a*)$", "", "aaa")(Seq(0, 3, 0, 3, 3, 3))
    assertCaptures("^(a*?)(a*?)$", "", "aaa")(Seq(0, 3, 0, 0, 0, 3))
    assertCaptures("^(?:(a)|(b)){2}$", "", "ba")(Seq(0, 2, 1, 2, -1, -1))
    assertCaptures("^(?:(a)|(b)){2}$", "", "ab")(Seq(0, 2, -1, -1, 1, 2))
    // A failure after an assertion does not memoize the states in it, which the assertion drops.
    assertCaptures("(?<=(aa)|(a))b", "", "aab")(Seq(2, 3, 0, 2, -1, -1))

  test("Interpreter.runWithTimeout"):
    def matchesWithTimeout(
        source: String,
        flags: String,
        input: String,
        opts: Options,
        timeout: Duration
    )(using ctx: Context): Result =
      val t = for
        ir <- Try(ReDoS.parse(source, flags, Dialect.JavaScript()).ir)
        program = ProgramBuilder.build(ir, false)
        result = Interpreter.runWithTimeout(program, ir.unitMode.decode(input), opts, timeout)
      yield result
      t.get

    assertEquals(matchesWithTimeout("^.*$", "", "xx", defaultOptions, Duration.Inf).status, Status.Ok)
    assertEquals(matchesWithTimeout("^.*$", "", "xx", defaultOptions, Duration.MinusInf).status, Status.Timeout)
    assertEquals(
      matchesWithTimeout("^.*$", "", "x".repeat(10000), defaultOptions, Duration.Zero).status,
      Status.Timeout
    )
    assertEquals(
      matchesWithTimeout("^.*$", "", "xx", defaultOptions, Duration(1000, MILLISECONDS))(using
        Context(Duration(100, MILLISECONDS))
      ).status,
      Status.Ok
    )

  test("Interpreter.MatchState"):
    val state = Interpreter.MatchState(Array(4, 2, 1))
    assertEquals(state, Interpreter.MatchState(Array(4, 2, 1)))
    assertEquals(state.hashCode, Interpreter.MatchState(Array(4, 2, 1)).hashCode)
    assertNotEquals(state, Interpreter.MatchState(Array(4, 2, 0)))
    assertNotEquals[Any, Any](state, Seq(4, 2, 1))
    assertEquals(state.toString, "MatchState(4, 2, 1)")

  test("Interpreter.Status#toString"):
    assertEquals(Interpreter.Status.Ok.toString, "ok")
    assertEquals(Interpreter.Status.Fail.toString, "fail")
    assertEquals(Interpreter.Status.Limit.toString, "limit")
    assertEquals(Interpreter.Status.Timeout.toString, "timeout")

  // The expected results are checked on Node, Python, Ruby, Java, .NET, Perl and PHP with PCRE2.

  test("Interpreter.run: atomic groups and possessive repeats"):
    for dialect <- Seq(Java(), Python(), PCRE()) do
      refutes("^(?>a|ab)c$", dialect, "abc")
      accepts("^(?>ab|a)c$", dialect, "abc")
      refutes("^a++a$", dialect, "aa")
      accepts("^a*+b", dialect, "aab")
      refutes("^(?>a+)a", dialect, "aaa")
    accepts("^(?:a|ab)c$", Java(), "abc")
    // An atomic group keeps the captures in it.
    accepts("^(?>(a))\\1$", Java(), "aa")
    // Java and Python match each iteration of a possessive repeat as an atomic group.
    for source <- Seq("^(?:a|ab){2}+$", "^(?:a|ab){2,}+$") do
      for dialect <- Seq(Java(), Python()) do refutes(source, dialect, "aba")
      for dialect <- Seq(PCRE(), Perl()) do accepts(source, dialect, "aba")

  test("Interpreter.run: captures held over backtracking"):
    for source <- Seq("^(?:(?=(a))b|a)$", "^(?:(?>(a))b|a)$", "^(?:(?!(a))b|a)$", "^(?:(a)++b|a)$") do
      check(source, "a", Java(), BoostRegex())(Seq(g(0, 1), g(0, 1)))
      check(source, "a", PCRE(), Python(), ICU())(Seq(g(0, 1)))
    // Java holds the captures in an iteration, but not the one of the repeated group.
    check("^(?:(?:(a)b)+c|[ab]+)$", "ab", Java())(Seq(g(0, 2), g(0, 1)))
    check("^(?:(?:(a)b)+c|[ab]+)$", "ab", BoostRegex(), PCRE())(Seq(g(0, 2)))
    check("^(?:(a){2}+|a)$", "a", Java())(Seq(g(0, 1), g(0, 1)))
    check("^(?:(a){2}+|a)$", "a", BoostRegex(), PCRE())(Seq(g(0, 1)))
    check("^(?:(ab)+c|[ab]+)$", "ab", Java())(Seq(g(0, 2)))
    check("^(?:(?:(a)(?:b|c))+d|[abc]+)$", "ab", Java())(Seq(g(0, 2)))
    // Java holds them in the matching at the later positions too.
    check("(?=(a))ab|c", "ac", Java())(Seq(g(1, 2), g(0, 1)))
    check("(?=(a))ab|c", "ac", BoostRegex())(Seq(g(1, 2)))

  test("Interpreter.run: counted repetitions of a read"):
    // A repetition of a read runs without a counter, and a repetition of a capture with it, in the same steps.
    def run(source: String, input: String, opts: Options): (Status, Int, Int) =
      val result = matches(source, "", input, opts)
      (result.status, result.steps, result.heatmap.values.sum)
    val cases = Seq(
      ("^[ab]{3}c", Seq("abac", "abc", "ab", "abbbc")),
      ("^[ab]{2,5}c", Seq("abc", "ababac", "abababc", "a", "abd")),
      ("^[ab]{0,3}b", Seq("aab", "ab", "b", "aaab", "aaa")),
      ("^.{1,4}x.*y", Seq("abxcy", "axxxxy", "abcdey", "xy")),
      ("^[ab]{2,}c", Seq("abc", "ababc", "ac")),
      ("^[ab]{1,3}?c", Seq("abc", "aaac", "aaaac"))
    )
    for
      (source, inputs) <- cases; input <- inputs; opts <- Seq(defaultOptions.copy(needsHeatmap = true), defaultOptions)
    do
      val captured = source.replaceFirst("(\\[ab\\]|\\.)", "($1)")
      assertEquals(run(source, input, opts), run(captured, input, opts), clue((source, input)))

  test("Interpreter.run: captures omitted"):
    // A program omitting the captures that the pattern does not read runs in the same steps.
    def run(source: String, input: String, omitsCaptures: Boolean): Result =
      val ir = ReDoS.parse(source, "", Dialect.JavaScript()).ir
      Interpreter.run(ProgramBuilder.build(ir, omitsCaptures), ir.unitMode.decode(input), defaultOptions)
    for (source, input) <- Seq(("^(a|ab)(c|bcd)(d*)$", "abcd"), ("^((a)|b)*(?:(c)|d)+$", "abacdc"), ("(x(y))?z", "xyz"))
    do
      val (recorded, omitted) = (run(source, input, false), run(source, input, true))
      assertEquals((omitted.status, omitted.steps), (recorded.status, recorded.steps))
      assertEquals(omitted.captures.map(_.take(2)), recorded.captures.map(_.take(2)))
      assert(clue(omitted.captures).forall(_.drop(2).forall(_ == -1)))
    // A back-reference reads the captures, so they are recorded.
    assertEquals(run("^(a+)\\1$", "aa", true).captures, Some(Seq(0, 2, 0, 1)))

  test("Interpreter.run: back-references to unset captures"):
    accepts("^(?:(a)|b)\\1$", JavaScript(), "b")
    for dialect <- Seq(Java(), Python(), PCRE(), Ruby(), DotNet(), Perl()) do refutes("^(?:(a)|b)\\1$", dialect, "b")
    // Only JavaScript resets the captures in a repetition on each iteration.
    accepts("^(?:(a)?b){2}\\1$", JavaScript(), "abb")
    refutes("^(?:(a)?b){2}\\1$", JavaScript(), "abba")
    accepts("^(?:(a)|b){1,2}\\1$", JavaScript(), "ab")
    refutes("^(?:(a)|b){1,2}\\1$", JavaScript(), "aba")
    for dialect <- Seq(Java(), Python(), PCRE(), Ruby(), DotNet()) do
      accepts("^(?:(a)?b){2}\\1$", dialect, "abba")
      refutes("^(?:(a)?b){2}\\1$", dialect, "abb")
      accepts("^(?:(a)|b){1,2}\\1$", dialect, "aba")

  test("Interpreter.run: back-references and capture tests in an open capture"):
    // They see the capture before it opens, which is from the previous iteration.
    check("^(a|b\\1)+$", "aba", PCRE(), Perl(), Java(), DotNet(), ICU())(Seq(g(0, 3), g(1, 3)))
    check("^(a|b\\1)+$", "abab", PCRE(), Perl(), Java(), DotNet(), ICU(), Ruby())(NoMatch)
    check("^(a|b\\1)+$", "aabaa", PCRE(), Perl(), Java(), DotNet(), ICU())(Seq(g(0, 5), g(4, 5)))
    check("^(a\\1?)+$", "aaa", PCRE(), Perl(), Java(), DotNet(), ICU())(Seq(g(0, 3), g(1, 3)))
    check("^(a|ab\\1)*$", "aaba", PCRE(), Perl(), Java(), DotNet(), ICU())(Seq(g(0, 4), g(1, 4)))
    check("^(a|(b\\1))+$", "aabaa", PCRE(), Perl(), Java(), DotNet(), ICU())(Seq(g(0, 5), g(4, 5), g(2, 4)))
    check("^(a(?(1)b|c))+$", "acab", PCRE(), Perl(), Python(), DotNet())(Seq(g(0, 4), g(2, 4)))
    check("^(a(?(1)b|c))+$", "acac", PCRE(), Perl(), Python(), DotNet())(NoMatch)
    // A capture in a look-behind matched backward opens at its end.
    check("(?<=^(a|\\1b)+)$", "aba", DotNet())(Seq(g(3, 3), g(0, 2)))
    // python-regex refers to an open capture only in V1.
    check("(?V1)^(a|b\\1)+$", "aba", PythonRegex())(Seq(g(0, 3), g(1, 3)))
    check("(?V1)^(a|b\\1)+$", "abab", PythonRegex())(NoMatch)
    check("(?V1)(?<=^(a|\\1b)+)$", "aba", PythonRegex())(Seq(g(3, 3), g(0, 2)))
    // JavaScript resets the capture on each iteration, so it is unset and the reference matches the empty string.
    check("^(a|b\\1)+$", "abab", JavaScript())(Seq(g(0, 4), g(3, 4)))
    check("^(a\\1)", "a", JavaScript())(Seq(g(0, 1), g(0, 1)))
    check("(?<=^(a|\\1b)+)$", "aba", JavaScript())(Seq(g(3, 3), g(0, 1)))
    // Ruby unsets a capture while it is open.
    check("^(a|b\\1)+$", "aba", Ruby())(NoMatch)
    check("^(a\\1?)+$", "aaa", Ruby())(Seq(g(0, 3), g(2, 3)))
    check("^(a(?(1)b|c))+$", "acab", Ruby())(NoMatch)
    check("^(a(?(1)b|c))+$", "acac", Ruby())(Seq(g(0, 4), g(2, 4)))
    // Onigmo does not restore the end of an open capture on backtracking in it, and a reference sees the end of a
    // failed attempt (e.g. this matches `"aba"` in Ruby), which is not reproduced.
    check("^(a|ab\\1)*$", "aba", Ruby())(NoMatch)
    // Python's `re` sees an open capture as unset when its old end is before its new start.
    check("^(?:(a(?(1)b|c))x)+$", "acxabx", PCRE(), Perl(), DotNet())(Seq(g(0, 6), g(3, 5)))
    check("^(?:(a(?(1)b|c))x)+$", "acxacx", Python())(Seq(g(0, 6), g(3, 5)))
    check("^(?:(a(?(1)b|c))x)+$", "acxabx", Python())(NoMatch)
    check("^(?:(?=(a(?(1)b|c).*))..)+$", "acab", Python())(Seq(g(0, 4), g(2, 4)))
    // Boost.Regex sets only the start of a capture on entering it, so a reference in it matches the empty string (e.g.
    // this matches `"abab"` in Boost.Regex), which is not reproduced.
    check("^(a|b\\1)+$", "aba", BoostRegex())(Seq(g(0, 3), g(1, 3)))
    check("^(a|b\\1)+$", "abab", BoostRegex())(NoMatch)

  test("Interpreter.run: Perl's captures on backtracking"):
    def perlOnly(source: String, input: String)(using munit.Location): Unit =
      refutes(source, Perl(), input)
      for dialect <- Seq(Java(), Python(), PCRE(), Ruby(), DotNet()) do accepts(source, dialect, input)

    // A repetition matching nothing keeps the capture of an earlier iteration, whatever node Perl compiles it into.
    accepts("^(?:(a)?b){2}\\1$", Perl(), "abba")
    accepts("^(?:(ab)*c)*\\1$", Perl(), "abccab")
    accepts("^(?:(a|bc)?x){2}\\1$", Perl(), "axxa")
    // Perl unsets the captures of a failed alternative, even ones of an earlier iteration.
    perlOnly("^(?:(a)|b){2}\\1$", "aba")
    perlOnly("^(?:(a)|b)*\\1$", "aba")
    perlOnly("^(?:(?:(a)|b)(?:c|d)){2}\\1$", "acbda")
    // Backtracking to an earlier alternation in the iteration does not restore them.
    perlOnly("^(?:(?:xb|x)(?:b|(a)))*\\1$", "xaxba")
    // A failed iteration of a repetition restores the captures before it.
    accepts("^(?:x?(?:b|(a)))*\\1$", Perl(), "axba")
    accepts("^(?:x(a)(a)?|b)*?\\1c", Perl(), "xaac")
    accepts("^(?:x(a)(a)?|b){1,3}?\\1c", Perl(), "xaac")

  test("Interpreter.run: back-references to duplicate names"):
    accepts("^(?:(?<x>a)|(?<x>b))\\k<x>$", JavaScript(), "bb")
    accepts("(?J)^(?:(?<x>a)|(?<x>b))\\k<x>$", PCRE(), "bb")
    refutes("(?J)^(?:(?<x>a)|(?<x>b))\\k<x>$", PCRE(), "ba")
    // Ruby tries the captures from the last, and uses the first one that matches.
    accepts("^(?<x>a)(?<x>b)\\k<x>$", Ruby(), "abb")
    accepts("^(?<x>a)(?<x>b)\\k<x>$", Ruby(), "aba")
    refutes("^(?<x>a)(?<x>b)\\k<x>$", Ruby(), "abc")
    // A group may hold another of the same name, which closes before it.
    for dialect <- Seq(DotNet(), PythonRegex()) do
      check("^(?<x>a(?<x>b)c)\\1$", "abcabc", dialect)(Seq(g(0, 6), g(0, 3)))
      check("^(?<x>a(?<x>b)c)\\1$", "abcb", dialect)(NoMatch)
      check("^(?<x>a(?=(?<x>b(?<x>c)))bc)\\1$", "abcabc", dialect)(Seq(g(0, 6), g(0, 3)))
    check("^(?<x>a(?<x>b)\\k<x>c)+$", "abbcabbc", DotNet())(Seq(g(0, 8), g(4, 8)))
    check("(?<=^(?<x>a(?<x>b)c))\\k<x>$", "abcabc", DotNet())(Seq(g(3, 6), g(0, 3)))
    // Ruby takes only the groups of the name opened before the reference.
    refutes("^(?:(?<x>a)|\\k<x>x|(?<x>b))+$", Ruby(), "abbx")
    accepts("^(?:(?<x>a)|\\k<x>x|(?<x>b))+$", Ruby(), "baax")

  test("Interpreter.run: case-insensitive back-references"):
    accepts("(?i)^(a)\\1$", Python(), "aA")
    refutes("(?i)^(é)\\1$", Java(), "éÉ")
    accepts("(?iu)^(é)\\1$", Java(), "éÉ")
    accepts("^(a)(?i:\\1)$", PCRE(), "aA")
    refutes("^(a)\\1$", PCRE(), "aA")
    // Perl's `l` (the C locale) folds no character across `U+00FF` and `U+0100`.
    accepts("(?il)^(.)\\1$", Perl(), "kK")
    refutes("(?il)^(.)\\1$", Perl(), "k\u212a")
    refutes("(?il)^(.)\\1$", Perl(), "éÉ")
    accepts("(?il)^(.)\\1$", Perl(), "μΜ")
    refutes("(?il)^(.)\\1$", Perl(), "μµ")

  test("Interpreter.run: Perl's case-insensitive literals under /l"):
    for (source, input, matches) <- Seq(
        ("k", "\u212a", false),
        ("\\x{212A}", "k", false),
        ("ſ", "s", false),
        ("ß", "ß", true),
        ("ß", "ẞ", false),
        ("ß", "ss", false),
        ("ss", "ß", false),
        ("µ", "μ", false),
        ("Ÿ", "ÿ", false),
        ("[a-z]", "\u212a", false),
        ("[\\x{200}-\\x{3000}]", "\u212a", true),
        ("\\x{FB00}", "ff", false),
        ("ΐ", "\u03b9\u0308\u0301", true)
      )
    do accepts(s"(?l)\\A$source\\z", Perl(), input, "i", matches)

  test("Interpreter.run: look-behinds with a multi-character folding"):
    for dialect <- Seq(Ruby(), Perl()) do
      accepts("(?i)(?<=ß)x", dialect, "ßx")
      accepts("(?i)(?<=ß)x", dialect, "ssx")
    accepts("(?i)(?<=ß)x", Ruby(), "\u017fSx")
    accepts("(?<=a(?i:ß)b)x", Ruby(), "aßbx")
    accepts("(?<=a(?i:ß)b)x", Ruby(), "aSsbx")
    accepts("(?i)(?<=\\u00DF)x", Ruby(), "ssx")
    accepts("(?i)(?<=\\u00DF)x", Ruby(), "ßx")
    accepts("(?i)(?<=ﬀi)x", Ruby(), "ffix")
    refutes("(?i)(?<=ﬀi)x", Ruby(), "ﬃx")
    accepts("(?i)(?<=\\N{U+DF})x", Perl(), "ssx")
    // Perl counts `\xDF` of a pattern that is not UTF-8 as one character in a look-behind.
    refutes("(?i)(?<=\\xDF)x", Perl(), "ssx")
    accepts("(?i)(?<=\\xDF)x", Perl(), "ßx")
    // Perl's starts are of the lengths of the literals, so `ss` matching `ß` is too short there.
    refutes("(?i)(?<=ss)x", Perl(), "ßx")

  test("Interpreter.run: classes folded to several characters"):
    for c <- CaseFoldingCases.cases; dialect <- c.dialects do
      val input = c.inputOf(ReDoS.parse(c.source, "i", dialect).ir.unitMode)
      accepts(c.source, dialect, input, "i", c.matches.contains(dialect))
    // Ruby tries the class before the foldings, and Perl tries the foldings first, the longest first.
    accepts("\\A(?>[ßs])s\\z", Ruby(), "ss", "i")
    refutes("\\A(?>[ßs])s\\z", Perl(), "ss", "i")
    accepts("\\A(?>[ﬀﬃ])i\\z", Ruby(), "ffi", "i")
    refutes("\\A(?>[ﬀﬃ])i\\z", Perl(), "ffi", "i")
    // Perl takes a character, an escape or a range of one character, but not a range, a POSIX class or a property.
    accepts("\\A[\\xDF-\\xDF]\\z", Perl(), "ss", "i")
    refutes("\\A[\\xC0-\\xFF]\\z", Perl(), "ss", "i")
    refutes("\\A[[:alpha:]]\\z", Perl(), "ss", "i")
    accepts("\\A[\\u00C0-\\u00FF]\\z", Ruby(), "ss", "i")
    // Perl's `aa` forbids a folding with ASCII characters, and `l` (the C locale) a Latin-1 character's one.
    refutes("(?aa)\\A[\\xDFx]\\z", Perl(), "ss", "i")
    accepts("(?aa)\\A[\\x{390}x]\\z", Perl(), "\u03b9\u0308\u0301", "i")
    refutes("(?l)\\A[\\xDFx]\\z", Perl(), "ss", "i")
    refutes("(?aa)\\A[İx]\\z", Perl(), "i\u0307", "i")
    refutes("(?l)\\A[İx]\\z", Perl(), "i\u0307", "i")
    accepts("(?l)\\A[\\x{390}x]\\z", Perl(), "\u03b9\u0308\u0301", "i")
    // A native string under `/d` does not match the folding of a Latin-1 character.
    refutes("\\A[\\xDFx]\\z", Perl(utf8 = false), "ss", "i")
    accepts("\\A[\\xDF\\p{L}]\\z", Perl(utf8 = false), "ss", "i")
    for dialect <- Seq(Ruby(), Perl()) do accepts("(?<=[ßx])y", dialect, "ssy", "i")
    for dialect <- Seq(JavaScript(), Python(), Java(), DotNet(), PCRE()) do refutes("(?<=[ßx])y", dialect, "ssy", "i")
    for dialect <- Seq(Ruby(), Perl()) do
      accepts("(?<=[ßx])y", dialect, "ßy", "i")
      accepts("(?<=[ß])y", dialect, "ßy", "i")

  test("Interpreter.run: case-insensitive back-references with full case folding"):
    for (source, input, matches) <- Seq(
        ("(ß)\\1", "ßss", true),
        ("(ß)\\1", "ßſS", true),
        ("(ss)\\1", "ssß", true),
        ("(ß)\\1s", "ßsss", true),
        ("(sß)\\1", "sßßs", true),
        ("(.)\\1", "ﬃﬀi", true),
        ("(ﬃ)\\1", "ﬃfﬁ", true),
        ("(İ)\\1", "İi\u0307", true),
        ("(İ)\\1", "i\u0307i\u0307", true),
        // The folding of a character matches whole.
        ("(s)\\1", "sß", false),
        ("(ß)\\1", "ßs", false),
        ("(ß)\\1s", "ßsß", false),
        ("(ff)\\1i", "ffﬃ", false),
        ("(ﬃ)\\1", "ﬃff", false)
      )
    do for dialect <- Seq(Perl(), Ruby()) do accepts(s"\\A$source\\z", dialect, input, "i", matches)
    accepts("\\A(ß)\\1\\z", Ruby(), "ßẞ", "i")
    // `aa` keeps a folding with ASCII characters, and `l` (the C locale) one with characters below `U+0100`.
    refutes("\\A(ß)\\1\\z", Perl(), "ßss", "iaa")
    accepts("\\A(ß)\\1\\z", Perl(), "ßẞ", "iaa")
    refutes("\\A(ß)\\1\\z", Perl(), "ßss", "il")
    accepts("\\A(\\x{390})\\1\\z", Perl(), "\u0390\u03b9\u0308\u0301", "il")
    accepts("\\A(ß)\\1\\z", Perl(), "ßss", "ia")
    // A native string under `/d` uses ASCII rules, unless the pattern switches to Unicode rules.
    refutes("\\A(\\xC9)\\1\\z", Perl(utf8 = false), "\u00c9\u00e9", "i")
    refutes("\\A(\\xDF)\\1\\z", Perl(utf8 = false), "\u00dfss", "i")
    accepts("\\A(\\xC9)\\1\\N{U+41}\\z", Perl(utf8 = false), "\u00c9\u00e9a", "i")
    accepts("\\A(\\N{U+DF})\\1\\z", Perl(utf8 = false), "\u00dfss", "i")

  test("Interpreter.run: line terminators"):
    for dialect <- Seq(Python(), Java(), PCRE(), Perl(), DotNet()) do
      accepts("^a$", dialect, "a\n")
      refutes("^a$", dialect, "a\n\n")
    refutes("^a$", JavaScript(), "a\n")
    accepts("^a\\Z", Python(), "a")
    refutes("^a\\Z", Python(), "a\n")
    // Ruby's `^` does not match after a line terminator at the end.
    refutes("a\\n^", Ruby(), "a\n")
    accepts("a\\n^", Ruby(), "a\nb")
    // Java's `\r\n` is one line terminator.
    refutes("(?m)\\r$", Java(), "\r\n")
    refutes("(?m)^\\n", Java(), "\r\n")
    accepts("(?m)a$", Java(), "a\r\n")
    accepts("(*CRLF)(?m)a$", PCRE(), "a\r\nb")
    refutes("(*CRLF)(?m)a$", PCRE(), "a\nb")

  test("Interpreter.run: line, text and word boundary assertions"):
    for c <- AssertionCases.cases; dialect <- c.dialects do
      accepts(c.source, dialect, c.input, c.flags, c.matches.contains(dialect))

  test("Interpreter.run: word boundaries"):
    accepts("^é\\b", Python(), "é")
    refutes("(?a)^é\\b", Python(), "é")
    refutes("^é\\b", JavaScript(), "é")

  test("Interpreter.run: strings of a class"):
    accepts("^[\\q{abc|a}]c$", JavaScript(), "abcc", "v")
    accepts("^[\\q{abc|a}]c$", JavaScript(), "ac", "v")
    refutes("^[\\q{abc|a}]$", JavaScript(), "ab", "v")

  test("Interpreter.run: unit modes"):
    accepts("^.$", Python(), "😀")
    accepts("^.$", Java(), "😀")
    refutes("^.$", DotNet(), "😀")
    // PCRE without `u` reads bytes, and a literal is its UTF-8 bytes.
    accepts("^é$", PCRE(), UString(0xc3, 0xa9))
    refutes("^.$", PCRE(), UString(0xc3, 0xa9))
    accepts("^..$", PCRE(), UString(0xc3, 0xa9))
    accepts("(*UTF)^.$", PCRE(), "é")

  test("Interpreter.run: acceleration on a program not allowing memoization"):
    val program = ProgramBuilder.build(ReDoS.parse("a(*PRUNE)b", "", PCRE()).ir, false)
    for acceleration <- Seq(Acceleration.Delayed, Acceleration.On) do
      interceptMessage[IllegalArgumentException]("requirement failed: The program does not allow memoization"):
        Interpreter.run(program, UString.empty, defaultOptions.copy(acceleration = acceleration))

  test("Interpreter.run: delayed acceleration"):
    def run(source: String, dialect: Dialect, input: String, acceleration: Acceleration): Result =
      val ir = ReDoS.parse(source, "", dialect).ir
      val opts = defaultOptions.copy(acceleration = acceleration, needsCoverage = true, needsHeatmap = true)
      val timeout = Duration(10000, MILLISECONDS)
      Interpreter.runWithTimeout(ProgramBuilder.build(ir, false), ir.unitMode.decode(input), opts, timeout)

    // The run ends in the timeout without memoizing.
    assertEquals(run("^()(?:|){60}\\1a$", JavaScript(), "b", Acceleration.Delayed).status, Status.Fail)

    // The runs start memoizing in an atomic group, a look-around, or a repetition, and give the same results.
    val empty = "(?:|)" * 12
    val cases = Seq(
      ("^(?:[ab]?(b?a|(b(?:){0,2}|(?:\\1))??((b?a*){0,2}))*?b)$", PCRE(), "aabba"),
      (s"^(a|b)(?>$empty\\1|${empty}b)c$$", PCRE(), "abd"),
      (s"^(a|b)(?=$empty\\1|(b))$empty\\1$$", Java(), "ab"),
      (s"^(a|b)(?!$empty\\1)$empty\\1$$", Java(), "ab"),
      (s"^(?:(a)|${empty}b)*(?(1)c|d)$$", Python(), "abc"),
      (s"(?:(a)|b)$empty\\1c", Python(usage = Python.Usage.MatchLoop), "aacbaac")
    )
    for (source, dialect, input) <- cases do
      val expected = run(source, dialect, input, Acceleration.Off)
      val delayed = run(source, dialect, input, Acceleration.Delayed)
      assert(delayed.iterations < expected.iterations, s"/$source/ in $dialect on $input")
      assertEquals(delayed.copy(iterations = expected.iterations), expected, s"/$source/ in $dialect on $input")

  test("ProgramBuilder.build: unsupported"):
    val ir = ReDoS.parse("a(?R)?", "", PCRE()).ir
    interceptMessage[UnsupportedException]("unsupported syntax (RCall) at 1")(ProgramBuilder.build(ir, false))

  // The expected spans are checked on Ruby, Java, .NET, Perl and PHP with PCRE2 without JIT.

  test("Interpreter.run: \\K"):
    check("a\\Kb", "ab", PCRE(), Perl(), Ruby())(Seq(g(1, 2)))
    check("(?:a\\K)*b", "aab", PCRE(), Perl(), Ruby())(Seq(g(2, 3)))
    check("a\\K(?:x|b)|ab", "aab", PCRE(), Perl(), Ruby())(Seq(g(2, 3)))
    check("(?:a\\Kx|ab)", "aab", PCRE(), Perl(), Ruby())(Seq(g(1, 3)))
    check("a+\\Kb", "aab", PCRE(), Perl(), Ruby())(Seq(g(2, 3)))
    check("(a)\\Kb", "aab", PCRE(), Perl(), Ruby())(Seq(g(2, 3), g(1, 2)))
    check("^(?:a\\K|b)+$", "aab", PCRE(), Perl(), Ruby())(Seq(g(2, 3)))
    check("(?:a\\K)+?b", "aab", PCRE(), Perl(), Ruby())(Seq(g(2, 3)))
    check("a(?:\\Kb|ab)", "aab", PCRE(), Perl(), Ruby())(Seq(g(0, 3)))
    check("(?:a(?!x)\\K)+b", "aab", PCRE(), Perl(), Ruby())(Seq(g(2, 3)))
    check("(a)\\K\\1", "aa", PCRE(), Perl(), Ruby())(Seq(g(1, 2), g(0, 1)))
    check("^(a)?a\\K\\1", "aa", PCRE(), Perl(), Ruby())(NoMatch)
    check("(a)(?:\\Kx|b)\\1", "aba", PCRE(), Perl(), Ruby())(Seq(g(0, 3), g(0, 1)))
    // Ruby allows `\K` in a look-around, and reports a start after the end as the end.
    check("(?=a\\K)a", "ab", Ruby())(Seq(g(1, 1)))
    check("a(?<=\\Ka)b", "ab", Ruby())(Seq(g(0, 2)))
    check("(?!a\\K)b", "ab", Ruby())(Seq(g(1, 2)))
    check("a(?=b\\K)", "ab", Ruby())(Seq(g(1, 1)))
    check("(?=abc\\K)ab", "abc", Ruby())(Seq(g(2, 2)))
    check("(?:a(?=b\\K)|x)b", "abc", Ruby())(Seq(g(2, 2)))
    // Ruby does not start the match before the position where it is tried.
    check("(?<=\\Ka)b", "ab", Ruby())(Seq(g(1, 2)))
    check("b(?<=\\Kab)", "ab", Ruby())(Seq(g(1, 2)))
    check("ab\\K(?<=\\Kb)", "ab", Ruby())(Seq(g(1, 2)))
    check("(?<=\\Ka)b", "ab", PythonRegex(), BoostRegex())(Seq(g(0, 2)))

  test("Interpreter.run: \\G"):
    // `\G` matches only at the start of the search, not at a later starting position.
    check("\\Gb", "ab", PCRE(), Perl(), Ruby(), Java(), DotNet())(NoMatch)
    check("a\\Gb", "ab", PCRE(), Perl(), Ruby(), Java(), DotNet())(NoMatch)
    check("\\Ga", "ab", PCRE(), Perl(), Ruby(), Java(), DotNet())(Seq(g(0, 1)))
    check("(?:x|\\G)a", "ab", PCRE(), Perl(), Ruby(), Java(), DotNet())(Seq(g(0, 1)))
    check("(?:a|\\G)b", "xb", PCRE(), Perl(), Ruby(), Java(), DotNet())(NoMatch)

  test("Interpreter.run: lazy repetitions of an empty body"):
    // .NET 10 got these wrong, and .NET 11 fixes them (dotnet/runtime#120872).
    check("a()+?a?", "aab", DotNet())(Seq(g(0, 2), g(1, 1)))
    check(".()+?b", "aab", DotNet())(Seq(g(1, 3), g(2, 2)))
    check(".(|)+?b..", "a1b{a,1}#", DotNet())(Seq(g(1, 5), g(2, 2)))
    check("(b?)+?b?|", "aab", DotNet())(Seq(g(0, 0), g(0, 0)))
    check("()+?a.+.|", "a1b{a,1}#", DotNet())(Seq(g(0, 9), g(0, 0)))
    check("..|()+?.", "a", DotNet())(Seq(g(0, 1), g(0, 0)))
    check("^(.)+()+?b", "wtfb", DotNet())(Seq(g(0, 4), g(2, 3), g(3, 3)))
    check("(.)()+?b", "wtfb", DotNet())(Seq(g(2, 4), g(2, 3), g(3, 3)))
    check("(?:(?:0?)+?(?:a?)+?)?", "0a", DotNet())(Seq(g(0, 2)))
    check("(?<!a*(?:a?)+?)", "x", DotNet())(NoMatch)

  test("Interpreter.run: conditionals"):
    // An inline flag in the yes branch reaches the no branch, but Ruby reads all after `(?i)` as the yes branch.
    check("^(a)?(?(1)(?i)A|b)$", "B", PCRE(), Perl(), DotNet())(Seq(g(0, 1)))
    check("^(a)?(?(1)(?i)A|b)$", "B", Ruby())(NoMatch)
    check("^(?(?=a)(?i)A|b)C$", "bC", PCRE(), Perl(), DotNet())(Seq(g(0, 2)))
    check("^(a)?(?(1)b|c)$", "ab", PCRE(), Perl(), Python(), Ruby(), DotNet())(Seq(g(0, 2), g(0, 1)))
    check("^(a)?(?(1)b|c)$", "c", PCRE(), Perl(), Python(), Ruby(), DotNet())(Seq(g(0, 1)))
    check("^(a)?(?(1)b|c)$", "b", PCRE(), Perl(), Python(), Ruby(), DotNet())(NoMatch)
    check("^(?:(a)|a)(?(1)b|c)$", "ac", PCRE(), Perl(), Python(), Ruby(), DotNet())(Seq(g(0, 2)))
    check("^(?:(a)|b)*(?(1)b|c)", "aab", PCRE(), Perl(), Python(), Ruby(), DotNet())(Seq(g(0, 3), g(1, 2)))
    check("^(?:(a)(?(1)a|b))*$", "aab", PCRE(), Perl(), Python(), Ruby(), DotNet())(NoMatch)
    check("^(?(?=(a+))\\1ab|x)", "aaab", PCRE(), Perl(), DotNet())(NoMatch)
    check("^(?<n>a)?(?(<n>)b|c)$", "ab", PCRE(), Perl(), Ruby())(Seq(g(0, 2), g(0, 1)))
    check("^(?<n>a)?(?('n')b|c)$", "c", PCRE(), Perl(), Ruby())(Seq(g(0, 1)))
    check("^(a)?(?(-1)b|c)$", "ab", PCRE())(Seq(g(0, 2), g(0, 1)))
    check("(?<R1>a)?(?(R1)b|c)", "ab", PCRE())(Seq(g(0, 2), g(0, 1)))
    check("^(?:(?(+1)b|a)(x))+$", "axbx", PCRE())(Seq(g(0, 4), g(3, 4)))
    check("^(?:(?(+1)b|a)(x))+$", "axax", PCRE())(NoMatch)
    // PCRE2 compares the minor version as a number.
    check("(?(VERSION>=10.0)yes|no)", "yesno", PCRE())(Seq(g(0, 3)))
    check("(?(VERSION>=99)yes|no)", "yesno", PCRE())(Seq(g(3, 5)))
    check("(?(VERSION=10.49)yes|no)", "yesno", PCRE())(Seq(g(0, 3)))
    check("(?(VERSION>=10.5)yes|no)", "yesno", PCRE())(Seq(g(0, 3)))
    check("(?(VERSION>=10.50)yes|no)", "yesno", PCRE())(Seq(g(3, 5)))
    check("(?(DEFINE)(a))b", "b", PCRE(), Perl())(Seq(g(0, 1)))
    check("(?(R)a|b)", "ab", PCRE(), Perl())(Seq(g(1, 2)))
    check("(?(R1)a|b)(a)", "ab", PCRE(), Perl())(NoMatch)
    check("^(?<x>a)?(?(x)b|c)$", "ab", DotNet())(Seq(g(0, 2), g(0, 1)))
    check("^(?(x)xb|ab)", "ab", DotNet())(Seq(g(0, 2)))
    check("^(?(0)ab|c)", "ab", DotNet())(NoMatch)
    check("^(?<x>a)?(?(x)b|c)$", "c", DotNet())(Seq(g(0, 1)))
    check("^(?(x)xb|ab)", "xb", DotNet())(Seq(g(0, 2)))
    check("^(?<x>z)?(?(x)xb|ab)", "xb", DotNet())(NoMatch)
    check("^(?<x>a)?(?<x>b)(?(<x>)b|c)$", "bb", Ruby())(NoMatch)
    check("^(?<x>b)(?<x>a)?(?(<x>)b|c)$", "bb", Ruby())(Seq(g(0, 2), g(0, 1)))
    check("^(?:(?<x>a)|(?<x>b))(?(<x>)b|c)$", "bb", Ruby())(NoMatch)
    check("(?J)^(?:(?<x>a)|(?<x>b))(?(<x>)b|c)$", "bb", PCRE())(Seq(g(0, 2), unset, g(0, 1)))
    check("^(?:(?<x>a)|(?<x>b))(?(<x>)b|c)$", "bb", Perl())(Seq(g(0, 2), unset, g(0, 1)))
    check("^(?P<n>a)?(?(n)b|c)$", "ab", Python())(Seq(g(0, 2), g(0, 1)))
    check("(?(?=a)ab|cd)", "ab", PCRE(), Perl(), DotNet())(Seq(g(0, 2)))
    check("(?(?!a)cd|ab)", "ab", PCRE(), Perl(), DotNet())(Seq(g(0, 2)))
    check("a(?(?<=a)b|c)", "ab", PCRE(), Perl(), DotNet())(Seq(g(0, 2)))
    check("a(?(?<!a)c|b)", "ab", PCRE(), Perl(), DotNet())(Seq(g(0, 2)))
    check("(?(?=a)ab|cd)", "cd", PCRE(), Perl(), DotNet())(Seq(g(0, 2)))
    check("(?(?!a)cd|ab)", "cd", PCRE(), Perl(), DotNet())(Seq(g(0, 2)))
    // A look-around condition keeps its captures, but .NET restores them for a negative one.
    check("^(?(?!(a)b)x|ab)\\1", "aba", PCRE(), Perl())(Seq(g(0, 3), g(0, 1)))
    check("^(?(?=(a)b)ab|x)\\1", "aba", PCRE(), Perl())(Seq(g(0, 3), g(0, 1)))
    check("^(?<x>a)(?(?=(?<x>b))b|c)\\k<x>", "aba", DotNet())(NoMatch)
    check("^(?<x>a)(?(?=(?<x>b))b|c)", "aba", DotNet())(Seq(g(0, 2), g(1, 2)))
    check("^(?<x>a)(?(?!(?<x>b))c|b)\\k<x>", "aba", DotNet())(Seq(g(0, 3), g(0, 1)))
    check("^(a)(?(?!(?<1>b))c|b)\\1", "aba", DotNet())(Seq(g(0, 3), g(0, 1)))
    check("^(a)?(?(?=a(?<1>b))a|x)", "aab", DotNet())(Seq(g(0, 2), g(2, 3)))
    check("(?(?=(a)(?<x>.))a)\\k<x>", "ab", DotNet())(Seq(g(0, 2), unset, g(1, 2)))
    // .NET does not capture the first unnamed group after a conditional with a look-around.
    check("^(?(?=(a)b)ab|x)\\1", "aba", DotNet())(NoMatch)
    check("(?(?=(a))a)(b)", "ab", DotNet())(Seq(g(0, 2), g(1, 2)))
    check("(?(?=(a))a)(b)\\2", "ab", DotNet())(NoMatch)
    check("(?(?=((a)))a)a(b)", "aab", DotNet())(Seq(g(0, 3), g(0, 1), g(2, 3)))
    check("(?(a(b))a)", "ab", DotNet())(Seq(g(0, 1), g(1, 2)))
    check("^.*?(?(?=a)a|b(*THEN)c)", "ba", PCRE(), Perl())(NoMatch)

  test("Interpreter.run: backtracking control verbs"):
    check("a+(*COMMIT)b", "aacaab", PCRE(), Perl())(NoMatch)
    check("a+(*COMMIT)b", "xxaab", PCRE(), Perl())(Seq(g(2, 5)))
    check("aa(*COMMIT)b|a", "aac", PCRE(), Perl())(NoMatch)
    check("aa(*PRUNE)b|a", "aac", PCRE(), Perl())(Seq(g(1, 2)))
    check("aa(*SKIP)b|a", "aac", PCRE(), Perl())(NoMatch)
    check("aa(*THEN)b|.", "aac", PCRE(), Perl())(Seq(g(0, 1)))
    check("aa(*THEN)b|a", "aac", PCRE(), Perl())(Seq(g(0, 1)))
    check("aa(*THEN)b|x+|a", "aac", PCRE(), Perl())(Seq(g(0, 1)))
    check("(?:aa(*THEN)b||a)", "aac", PCRE(), Perl())(Seq(g(0, 0)))
    check("(?:a(*THEN)x|ac|.)", "acd", PCRE(), Perl())(Seq(g(0, 2)))
    check("(?:ab|a(*THEN)x|z+|ac|ad)", "acd", PCRE(), Perl())(Seq(g(0, 2)))
    check("(?:a(*THEN)x|ac|(?i)ac|ad)", "acd", PCRE(), Perl())(Seq(g(0, 2)))
    check("(?:a(*THEN)x|(a)b)\\1", "abab", PCRE(), Perl())(Seq(g(0, 3), g(0, 1)))
    check("aa(*COMMIT)b|a", "aaaac", PCRE(), Perl())(NoMatch)
    check("aa(*PRUNE)b|a", "aaaac", PCRE(), Perl())(Seq(g(3, 4)))
    check("aa(*SKIP)b|a", "aaaac", PCRE(), Perl())(NoMatch)
    check("aa(*THEN)b|.", "aaaac", PCRE(), Perl())(Seq(g(0, 1)))
    // `(*SKIP:X)` sees a mark only on the backtracking path, not in an atomic group.
    check("a(?:(*MARK:X))(*SKIP:X)(*F)|(.)", "abc", PCRE(), Perl())(Seq(g(1, 2), g(1, 2)))
    check("a(?>(*MARK:X))(*SKIP:X)(*F)|(.)", "abc", PCRE(), Perl())(Seq(g(0, 1), g(0, 1)))
    check("a(*SKIP:Y)(*F)|(.)", "abc", PCRE(), Perl())(Seq(g(0, 1), g(0, 1)))
    check("a(*MARK:Y)(*SKIP:X)(*F)|(.)", "abc", PCRE(), Perl())(Seq(g(0, 1), g(0, 1)))
    check("a(*MARK:X)a(*SKIP:X)c|.", "aaab", PCRE(), Perl())(Seq(g(2, 3)))
    check("a(b(*THEN)c)|.b", "abd", PCRE(), Perl())(Seq(g(0, 2)))
    check("a(?:b(*THEN)x|bd)|.", "abd", PCRE(), Perl())(Seq(g(0, 3)))
    check("(?:a|aa)(*THEN)c", "aac", PCRE(), Perl())(Seq(g(1, 3)))
    // `(*THEN)` ends at an assertion in PCRE, but goes beyond it in Perl.
    check("^a?(?=.(*THEN)c)", "aca", PCRE())(Seq(g(0, 0)))
    check("^a?(?=.(*THEN)c)", "aca", Perl())(NoMatch)
    check("(?:a?(?=.(*THEN)c)|a)", "aca", PCRE())(Seq(g(0, 0)))
    check("(?:a?(?=.(*THEN)c)|a)", "aca", Perl())(Seq(g(0, 1)))
    check("(?:a?(?=.(*THEN)c|(*F))|a)", "aca", PCRE(), Perl())(Seq(g(0, 0)))
    check("(?:a?(?(?=.(*THEN)c)|x)|a)", "aca", PCRE())(Seq(g(0, 0)))
    check("(?:a?(?(?=.(*THEN)c)|x)|a)", "aca", Perl())(Seq(g(0, 1)))
    check("(?:a?(?(?<=(*THEN)b)|)|zz)", "a", PCRE())(Seq(g(0, 1)))
    check("(?:a?(?(?<=(*THEN)b)|)|zz)", "a", Perl())(NoMatch)
    check("(?:a?(?>.(*THEN)c)|a)", "aca", PCRE(), Perl())(Seq(g(0, 1)))
    check("(?:a?(?!.(*THEN)c)|a)", "aca", PCRE(), Perl())(Seq(g(0, 1)))
    check("(?!a(*COMMIT)b|a)a", "ac", PCRE(), Perl())(Seq(g(0, 1)))
    check("(?!a(*PRUNE)b|a)a", "ac", PCRE(), Perl())(Seq(g(0, 1)))
    check("(?!a(*SKIP)b|a)a", "ac", PCRE(), Perl())(Seq(g(0, 1)))
    check("(?(?=a(*COMMIT)b|a)x|a)", "ac", PCRE(), Perl())(Seq(g(0, 1)))
    check("(?(?!a(*COMMIT)b|a)a|x)", "ac", PCRE(), Perl())(Seq(g(0, 1)))
    check("(?=a(*COMMIT)b)|ac", "ac", PCRE(), Perl())(NoMatch)
    check("(?=a(*PRUNE)b)|c", "ac", PCRE(), Perl())(Seq(g(1, 2)))
    check("A((?:A|B(*ACCEPT)|C)D)", "AB", PCRE(), Perl())(Seq(g(0, 2), g(1, 2)))
    check("A((?:A|B(*ACCEPT)|C)D)", "ACD", PCRE(), Perl())(Seq(g(0, 3), g(1, 3)))
    check("(a(*ACCEPT)??b)c", "abd", PCRE(), Perl())(Seq(g(0, 1), g(0, 1)))
    check("(a(*ACCEPT)??b)c", "abc", PCRE(), Perl())(Seq(g(0, 3), g(0, 2)))
    check("(?:(a)(*ACCEPT))+b", "a", PCRE(), Perl())(Seq(g(0, 1), g(0, 1)))
    check("(?:a(*ACCEPT))+b", "a", PCRE(), Perl())(Seq(g(0, 1)))
    check("(?=a(*ACCEPT)b)a", "ac", PCRE(), Perl())(Seq(g(0, 1)))
    check("(?=(a)(*ACCEPT)b)", "ac", PCRE(), Perl())(Seq(g(0, 0), g(0, 1)))
    check("(?!a(*ACCEPT)b)a|c", "ac", PCRE(), Perl())(Seq(g(1, 2)))
    // Perl's `(*ACCEPT)` ends only an atomic group (or a possessive repetition), which Perl runs as a sub-match.
    check("(?>a(*ACCEPT)b)c", "ac", PCRE())(Seq(g(0, 1)))
    check("(?>a(*ACCEPT)b)c", "ac", Perl())(Seq(g(0, 2)))
    check("(?:a(*ACCEPT)b)++c", "ac", PCRE())(Seq(g(0, 1)))
    check("(?:a(*ACCEPT)b)++c", "ac", Perl())(Seq(g(0, 2)))
    check("(?(?=a(*ACCEPT)b)a|x)", "ac", PCRE(), Perl())(Seq(g(0, 1)))
    check("(?(?!a(*ACCEPT)b)x|a)", "ac", PCRE(), Perl())(Seq(g(0, 1)))
    check("(?>(a)(*ACCEPT)b)c", "ac", PCRE())(Seq(g(0, 1), g(0, 1)))
    check("(?>(a)(*ACCEPT)b)c", "ac", Perl())(Seq(g(0, 2), g(0, 1)))
    check("(?=(?>a(*ACCEPT)b))a", "ac", PCRE(), Perl())(Seq(g(0, 1)))
    check("(?=(?>a(*ACCEPT)b)c)", "ax", PCRE())(Seq(g(0, 0)))
    check("(?=(?>a(*ACCEPT)b)c)", "ax", Perl())(NoMatch)
    // The PCRE2 documentation says that Perl matches this with its optimizations, but Perl does not.
    check("(a(*COMMIT)b)+ac", "abac", PCRE(), Perl())(NoMatch)
    check("(?>a(*COMMIT)b|a)c", "ac", PCRE(), Perl())(NoMatch)
    check("(?>a(*COMMIT))b|ac", "ac", PCRE(), Perl())(Seq(g(0, 2)))
    check("(?>a(*PRUNE)b|a)c|c", "ac", PCRE(), Perl())(Seq(g(1, 2)))
    check("(?:a(*SKIP)x|a)", "aab", PCRE(), Perl())(NoMatch)
    check("(?=a(*SKIP)c)|.", "aab", PCRE(), Perl())(Seq(g(2, 3)))
    check("(?=aa(*SKIP)c)|b", "aab", PCRE(), Perl())(Seq(g(2, 3)))
    check("a(*FAIL)|b", "ab", PCRE(), Perl())(Seq(g(1, 2)))
    check("a(*F)|b", "ab", PCRE(), Perl())(Seq(g(1, 2)))
    check("a(*FAIL:X)|b", "ab", PCRE(), Perl())(Seq(g(1, 2)))
    check("a(*MARK:X)b", "ab", PCRE(), Perl())(Seq(g(0, 2)))
    check("a(*:X)b", "ab", PCRE(), Perl())(Seq(g(0, 2)))
    check("a(*COMMIT:X)b", "ab", PCRE(), Perl())(Seq(g(0, 2)))
    check("a(*PRUNE:X)b", "ab", PCRE(), Perl())(Seq(g(0, 2)))

  test("Interpreter.run: verbs and conditionals with Perl's captures"):
    // A back-reference makes Perl's captures on backtracking work.
    check("(?:(a)(*THEN)x|(a)b)\\2", "abab", Perl())(Seq(g(0, 3), unset, g(0, 1)))
    check("(a)(?:b(*COMMIT)x|b)|ab\\1?", "abab", Perl())(NoMatch)
    check("(?(?=(a))a(*PRUNE)x|y)|(ab)\\2", "abab", Perl())(NoMatch)
    check("^(?:(a)|b)(?(1)(*ACCEPT)|c)x", "abab", Perl())(Seq(g(0, 1), g(0, 1)))

  test("Interpreter.run: marks"):
    def marks(source: String, input: String, dialect: Dialect, recordsMarks: Boolean = true): Set[String] =
      val ir = ReDoS.parse(source, "", dialect).ir
      val program = ProgramBuilder.build(ir, false, recordsMarks)
      val results = Seq(Acceleration.Off, Acceleration.On).map: acceleration =>
        Interpreter.run(program, ir.unitMode.decode(input), defaultOptions.copy(acceleration = acceleration)).marks
      assertEquals(results(0), results(1))
      results(0)
    assertEquals(marks("a(*MARK:X)b", "ab", PCRE()), Set("X"))
    assertEquals(marks("a(*MARK:X)b", "ab", PCRE(), recordsMarks = false), Set.empty)
    assertEquals(marks("a(*MARK:X)b", "ac", PCRE()), Set.empty)
    // Every iteration and a look-ahead leave the marks, and backtracking restores them.
    assertEquals(marks("^(?:a(*MARK:A)|b(*MARK:B))+$", "ab", PCRE()), Set("A", "B"))
    assertEquals(marks("^(?=a(*MARK:A))(?!b(*MARK:B))a", "a", PCRE()), Set("A"))
    assertEquals(marks("^(?:a(*MARK:A)c|a(*MARK:B)b)$", "ab", PCRE()), Set("B"))
    // Perl does not restore the captures there.
    assertEquals(marks("^(?:(a)(*MARK:A)c|(a)(*MARK:B)b)\\2$", "aba", Perl()), Set("B"))

  test("Interpreter.run: non-atomic look-arounds"):
    check("^(?*(a+))\\1ab", "aaab", PCRE())(Seq(g(0, 4), g(0, 2)))
    check("^(*napla:(a+))\\1ab", "aaab", PCRE())(Seq(g(0, 4), g(0, 2)))
    check("^(?=(a+))\\1ab", "aaab", PCRE())(NoMatch)
    check("^(?*(a+)(*ACCEPT))\\1ab", "aaab", PCRE())(NoMatch)
    check("^(?*(a+)(*COMMIT))\\1ab|a", "aaab", PCRE())(NoMatch)
    check("^(?*(a+)(*PRUNE))\\1ab|a", "aaab", PCRE())(Seq(g(1, 2)))
    check("^aa(?<*(a|aa))\\1$", "aaaa", PCRE())(Seq(g(0, 4), g(0, 2)))
    check("^aa(*naplb:(a|aa))\\1$", "aaaa", PCRE())(Seq(g(0, 4), g(0, 2)))
    check("^(?x)(*napla: .* \\b(\\w++)) (?> .*? \\b\\1\\b ){2}", "word1 word2 word3 word2 word3 word4", PCRE())(
      Seq(g(0, 29), g(24, 29))
    )
    check("(?:a?(?*.(*THEN)c)|a)", "aca", PCRE())(Seq(g(0, 0)))

  test("Interpreter.run: (*NOTEMPTY)"):
    check("(*NOTEMPTY)a*", "baa", PCRE())(Seq(g(1, 3)))
    check("(*NOTEMPTY_ATSTART)a*", "baa", PCRE())(Seq(g(1, 3)))
    check("(*NOTEMPTY_ATSTART)a*?", "baa", PCRE())(Seq(g(1, 1)))
    check("(*NOTEMPTY)a*?", "baa", PCRE())(Seq(g(1, 2)))
    check("a*?", "baa", PCRE())(Seq(g(0, 0)))
    // The match is the reported one, which starts at `\K`.
    check("(*NOTEMPTY)a\\K", "a", PCRE())(NoMatch)
    check("(*NOTEMPTY_ATSTART)a\\K", "a", PCRE())(Seq(g(1, 1)))
    check("(*NOTEMPTY)(?=a)", "a", PCRE())(NoMatch)
    check("(*NOTEMPTY)(*ACCEPT)|a", "a", PCRE())(Seq(g(0, 1)))
    check("(*NOTEMPTY_ATSTART)a\\K", "ba", PCRE())(Seq(g(2, 2)))
    check("(*NOTEMPTY_ATSTART)\\Ka|", "ba", PCRE())(Seq(g(1, 2)))
    check("(*NOTEMPTY_ATSTART)b\\K|a", "ba", PCRE())(Seq(g(1, 1)))

  test("Interpreter.run: Java's captures"):
    // Java does not restore the captures in an atomic group or a look-around once it matches, even at a later starting
    // position, nor in an iteration that has nothing to backtrack to.
    check("^(?:(.)b)*cb\\1$", "abcba", PCRE(), Perl(), Python(), Ruby(), DotNet(), JavaScript())(
      Seq(g(0, 5), g(0, 1))
    )
    check("^(?:(.)b)*cb\\1$", "abcba", Java())(NoMatch)
    check("^(?:(.)b)*?cb\\1$", "abcba", Java())(Seq(g(0, 5), g(0, 1)))
    check("(?:(a)b)+x|b\\1", "aba", PCRE(), Perl(), Python(), Ruby(), DotNet())(NoMatch)
    check("(?:(a)b)+x|b\\1", "aba", Java())(Seq(g(1, 3), g(0, 1)))
    check("(?>(a))x|.\\1", "aa", Java())(Seq(g(0, 2), g(0, 1)))
    check("(?=(a))x|.\\1", "aa", Java())(Seq(g(0, 2), g(0, 1)))
    check("(?!(a))|.\\1", "aa", Java())(Seq(g(0, 2), g(0, 1)))
    check("(?<=(b))x|.\\1", "bab", Java())(Seq(g(1, 3), g(0, 1)))
    check("(?<!(b))x|.\\1", "bab", Java())(Seq(g(1, 3), g(0, 1)))
    check("(a)*+x|.\\1", "aa", Java())(Seq(g(0, 2), g(1, 2)))
    check("(?:(a))?+x|.\\1", "aa", Java())(Seq(g(0, 2), g(0, 1)))
    check("(?:(a)|b)*+x|.\\1", "aa", Java())(Seq(g(0, 2), g(1, 2)))
    check("(a)*x|.\\1", "aa", Java())(NoMatch)
    check("(?:(a)|b)*x|.\\1", "aa", Java())(NoMatch)
    check("^(?:(a)(b))*(?:\\1\\2)$", "abab", Java())(Seq(g(0, 4), g(2, 3), g(3, 4)))
    // Java's `\R` backtracks from `\r\n` to `\r`, also under a quantifier.
    check("^\\R\n$", "\r\n", Java())(Seq(g(0, 2)))
    check("^\\R*\n$", "\r\n", Java())(Seq(g(0, 2)))
    check("^(?:\\R)?\n$", "\r\n", Java())(Seq(g(0, 2)))

  test("Interpreter.run: empty iterations"):
    // JavaScript rejects an optional empty iteration, and the others end the repetition with it, from an iteration that
    // differs among them: Python from an optional one, Perl, .NET and PCRE's unbounded one from the last mandatory one,
    // and Java from any one.
    // PCRE's bounded one repeats copies of the node.
    check("^(?:()|a){2}\\1$", "a", Java(), Perl())(Seq(g(0, 1), g(1, 1)))
    check("^(?:()|a){2}\\1$", "a", PCRE(), Python(), DotNet())(Seq(g(0, 1), g(0, 0)))
    check("^(?:()|a){2}\\1$", "a", JavaScript())(Seq(g(0, 1)))
    check("^(?:()|a){0,2}\\1$", "a", Java(), Perl(), Python(), DotNet())(Seq(g(0, 1), g(1, 1)))
    check("^(?:()|a){0,2}\\1$", "a", PCRE())(Seq(g(0, 1), g(0, 0)))
    check("^(?:()|a){1,2}\\1$", "a", Java(), Perl(), DotNet())(Seq(g(0, 1), g(1, 1)))
    check("^(?:()|a){1,2}\\1$", "a", PCRE(), Python())(Seq(g(0, 1), g(0, 0)))
    check("^(?:()|a){2,}\\1$", "a", Java(), PCRE(), Perl(), Python(), DotNet())(Seq(g(0, 1), g(1, 1)))
    check("^(?:()|a)*?\\1$", "a", Java(), PCRE(), Perl(), Python(), DotNet())(Seq(g(0, 1), g(1, 1)))
    check("^(?:()|a)+\\1$", "a", Java(), PCRE(), Perl(), Python(), DotNet())(Seq(g(0, 1), g(1, 1)))
    check("^(?:()|a)+\\1$", "a", JavaScript())(Seq(g(0, 1)))
    check("^(?:()|a){3}\\1$", "aa", Java(), Perl())(Seq(g(0, 2), g(2, 2)))
    check("^(?:()|a){3}\\1$", "aa", PCRE(), Python(), DotNet())(Seq(g(0, 2), g(0, 0)))
    check("^(?:()|a){1,3}\\1$", "aa", Java(), Perl(), DotNet())(Seq(g(0, 2), g(2, 2)))
    check("^(?:()|a){1,3}\\1$", "aa", PCRE(), Python())(Seq(g(0, 2), g(0, 0)))
    check("(?:(a?))?\\1\\1$", "aa", Java(), PCRE(), Perl(), Python(), DotNet())(Seq(g(2, 2), g(2, 2)))
    check("(?:(a?))?\\1\\1$", "aa", JavaScript())(Seq(g(2, 2)))
    check("^(?:(a)*(a)?|(?:(a)|())|b?)?\\4", "b", Java(), PCRE(), Perl(), Python(), DotNet())(
      Seq(g(0, 0), unset, unset, unset, g(0, 0))
    )
    check("^(?:(a)*(a)?|(?:(a)|())|b?)?\\4", "b", JavaScript())(Seq(g(0, 1)))
    check("^(?:(a?)|()(a?))+\\3c", "cc", Java(), PCRE(), Perl(), DotNet())(Seq(g(0, 1), unset, g(0, 0), g(0, 0)))
    check("^(?:(a?)|()(a?))+\\3c", "cc", Python())(Seq(g(0, 1), g(0, 0), g(0, 0), g(0, 0)))
    check("^(?:(a?)|()(a?))+\\3c", "cc", JavaScript())(Seq(g(0, 1), g(0, 0)))
    check("(?:()(a?)|()(a?)){2}\\4\\1b", "bb", Java())(NoMatch)
    check("(?:()(a?)|()(a?)){2}\\4\\1b", "bb", PCRE(), Perl(), Python(), DotNet())(
      Seq(g(0, 1), g(0, 0), g(0, 0), g(0, 0), g(0, 0))
    )
    check("^(?:b?(?:|(a))|b?)+", "aaca", Java(), PCRE(), Python(), DotNet())(Seq(g(0, 0)))
    check("^(?:b?(?:|(a))|b?)+", "aaca", JavaScript())(Seq(g(0, 2), g(1, 2)))

  test("Interpreter.run: python-regex's empty iterations"):
    // python-regex's iteration that changes a capture that a back-reference refers to is not empty, though an unbounded
    // repetition counts it only if its body has a back-reference.
    val pr = PythonRegex()
    check("^(?:()|a){2}\\1$", "a", pr)(Seq(g(0, 1), g(0, 0)))
    check("^(?:()|a){0,2}\\1$", "a", pr)(Seq(g(0, 1), g(0, 0)))
    check("^(?:()|a){1,2}\\1$", "a", pr)(Seq(g(0, 1), g(0, 0)))
    check("^(?:()|a){2,}\\1$", "a", pr)(Seq(g(0, 1), g(1, 1)))
    check("^(?:()|a)*?\\1$", "a", pr)(Seq(g(0, 1), g(1, 1)))
    check("^(?:()|a)+?\\1$", "aa", pr)(Seq(g(0, 2), g(0, 0)))
    check("^(?:()|a){2,}?\\1$", "aa", pr)(Seq(g(0, 2), g(0, 0)))
    check("^(?:()|a|b\\1)*?\\1$", "a", pr)(Seq(g(0, 1), g(0, 0)))
    check("^(?:()|a|b\\1){2,}?\\1$", "aa", pr)(Seq(g(0, 2), g(1, 1)))
    check("^(?:(?:()|a){0,2}?b?)*?\\1$", "aa", pr)(Seq(g(0, 2), g(1, 1)))
    check("^(?:()|a)+\\1$", "a", pr)(Seq(g(0, 1), g(1, 1)))
    check("^(?:()|a){3}\\1$", "aa", pr)(Seq(g(0, 2), g(0, 0)))
    check("^(?:()|a){1,3}\\1$", "aa", pr)(Seq(g(0, 2), g(0, 0)))
    check("(?:(a?))?\\1\\1$", "aa", pr)(Seq(g(2, 2), g(2, 2)))
    check("^(?:(a?)|()(a?))+\\3c", "cc", pr)(Seq(g(0, 1), g(0, 0), g(0, 0), g(0, 0)))
    check("(?:()(a?)|()(a?)){2}\\4\\1b", "bb", pr)(Seq(g(0, 1), g(0, 0), g(0, 0), g(0, 0), g(0, 0)))
    // An empty iteration does not end the repetition before the minimum.
    check("^(?:x?|(a)){3}", "a", pr)(Seq(g(0, 0)))
    check("^(?:()|(b?))+c\\2", "cc", pr)(Seq(g(0, 1), g(0, 0), g(0, 0)))
    check("^(?:()|(b?))*c\\2", "cc", pr)(Seq(g(0, 1), None, g(0, 0)))

  test("Interpreter.run: python-regex's longest match"):
    // python-regex's `p` takes the longest match at a start position, and the first of the longest ones; a look-ahead
    // and an atomic group still take their first match.
    val pr = PythonRegex()
    check("(?p)a|ab|abc", "xabcd", pr)(Seq(g(1, 4)))
    check("a|ab|abc", "xabcd", pr)(Seq(g(1, 2)))
    check("(?p)(a|ab)(c|bcd)(d*)", "abcd", pr)(Seq(g(0, 4), g(0, 1), g(1, 4), g(4, 4)))
    check("(?p)(a|aa)*", "aaa", pr)(Seq(g(0, 3), g(2, 3)))
    check("(?p)(x|xy)(y|)", "xy", pr)(Seq(g(0, 2), g(0, 1), g(1, 2)))
    check("(?p)(?=(a|ab))(?:a|ab)", "ab", pr)(Seq(g(0, 2), g(0, 1)))
    check("(?p)(?:a|ab)(?=(c|cd))", "abcd", pr)(Seq(g(0, 2), g(2, 3)))
    check("(?p)(?>(a|ab))b?", "ab", pr)(Seq(g(0, 2), g(0, 1)))
    check("(?p)(?:ab|a)(?>(b|bc))?", "abc", pr)(Seq(g(0, 2)))
    check("(?p)\\A(?:a|ab)b?", "ab", pr)(Seq(g(0, 2)))
    check("(?p)(?:a|ab)(?:c|bcd)$", "abcdx", pr)(NoMatch)

  test("Interpreter.run: the steps of a longest match"):
    // The search tries every path at the start position, which doubles for each character.
    def steps(source: String, n: Int, usesAcceleration: Boolean): Int =
      val ir = ReDoS.parse(source, "", PythonRegex()).ir
      val program = ProgramBuilder.build(ir, false)
      Interpreter.run(program, ir.unitMode.decode("a" * n), options(program, usesAcceleration)).steps

    for usesAcceleration <- Seq(false, true) do
      assertEquals(steps("(a|a)*", 10, usesAcceleration), 10)
      assertEquals(steps("(?p)(a|a)*", 10, usesAcceleration), 2 * steps("(?p)(a|a)*", 9, usesAcceleration) + 2)

  // The expected spans are checked in `EngineBehaviorSuite`, and the ones with `\K` in a look-around on Ruby.

  test("Interpreter.run: repeated search"):
    def checkMatches(source: String, input: String, dialect: Dialect, flags: String = "")(expected: (Int, Int)*)(using
        munit.Location
    ): Unit =
      val ir = ReDoS.parse(source, flags, dialect).ir
      val program = ProgramBuilder.build(ir, false)
      val results = Seq(false, true).map: usesAcceleration =>
        Interpreter.run(program, ir.unitMode.decode(input), options(program, usesAcceleration))
      for result <- results do
        assertEquals(result.matches, expected, s"/$source/ in $dialect on $input")
        assertEquals(result.status, if expected.isEmpty then Status.Fail else Status.Ok)
        assertEquals(result.captures.map(c => (c(0), c(1))), expected.lastOption)
        // The memoization keeps the steps.
        assertEquals(result.steps, results.head.steps, s"/$source/ in $dialect on $input")

    val java = Java(Java.Usage.MatchLoop)
    val pcre = PCRE(PCRE.Usage.MatchLoop)
    val python = Python(usage = Python.Usage.MatchLoop)
    val ruby = Ruby(usage = Ruby.Usage.MatchLoop)
    val contiguous = Ruby(usage = Ruby.Usage.ContiguousMatchLoop)
    for dialect <- Seq(java, pcre, python, ruby) do
      checkMatches("a+", "aabab", dialect)((0, 2), (3, 4))
      checkMatches("c", "aabab", dialect)()
      checkMatches("a*b|a", "aaca", dialect)((0, 1), (1, 2), (3, 4))
      checkMatches("a*", "baac", dialect)((0, 0), (1, 3), (3, 3), (4, 4))
      checkMatches("^a", "aa", dialect)((0, 1))
    checkMatches("a+", "aabab", contiguous)((0, 2))
    checkMatches("a*b?", "aabac", contiguous)((0, 3), (3, 4), (4, 4))
    checkMatches("a+", "ba", contiguous)()
    // Java and Ruby advance after an empty match, and Python and PCRE try a match that is not empty before it.
    for dialect <- Seq(java, ruby) do checkMatches("|a", "ab", dialect)((0, 0), (1, 1), (2, 2))
    for dialect <- Seq(pcre, python) do checkMatches("|a", "ab", dialect)((0, 0), (0, 1), (1, 1), (2, 2))
    checkMatches("|a", "ab", Perl(), "g")((0, 0), (0, 1), (1, 1), (2, 2))
    // `\G` is at the begin of each search, which Ruby moves over the character after an empty match.
    checkMatches("\\Ga", "aaba", java)((0, 1), (1, 2))
    checkMatches("\\Ga?", "aaba", java)((0, 1), (1, 2), (2, 2))
    checkMatches("\\Ga?", "aaba", ruby)((0, 1), (1, 2), (2, 2), (3, 4), (4, 4))
    // `\K` empties the match, but a contiguous match advances.
    checkMatches("a\\K", "aab", pcre)((1, 1), (2, 2))
    checkMatches("a\\K", "aab", contiguous)((1, 1), (2, 2))
    checkMatches("(?=a\\K)", "aab", ruby)((0, 0), (1, 1))
    checkMatches("(?=a\\K)a", "aab", ruby)((1, 1))
    checkMatches("a(?<=\\Ka)", "aab", ruby)((0, 1), (1, 2))
    checkMatches("(?<=\\Ka)", "aab", ruby)((1, 1), (2, 2))
    checkMatches("(?<=\\Ka)a", "aaaa", ruby)((1, 2), (2, 3), (3, 4))
    // The longest match of each search.
    checkMatches("a|ab", "abab", PythonRegex(usage = Python.Usage.MatchLoop), "p")((0, 2), (2, 4))
    // A longest match rejects the empty one, too.
    checkMatches("a*?", "aa", PythonRegex(usage = Python.Usage.MatchLoop), "p")((0, 2), (2, 2))

  test("Interpreter.run: the limit of the steps"):
    /** Checks that a run stops on the limit iff its steps reach it, whatever the run ends with. */
    def checkLimit(source: String, input: String, dialect: Dialect = JavaScript(), flags: String = "")(
        status: Status,
        steps: Int
    ): Unit =
      val ir = ReDoS.parse(source, flags, dialect).ir
      val program = ProgramBuilder.build(ir, false)
      for usesAcceleration <- Seq(false, true) do
        val opts = options(program, usesAcceleration)
        def run(limit: Int): (Status, Int) =
          val result = Interpreter.run(program, ir.unitMode.decode(input), opts.copy(limit = limit))
          (result.status, result.steps)
        assertEquals(run(Int.MaxValue), (status, steps), clue(source))
        assertEquals(run(steps + 1), (status, steps), clue(source))
        assertEquals(run(steps), (Status.Limit, steps), clue(source))
        if steps > 0 then assertEquals(run(1)._1, Status.Limit, clue(source))
        assertEquals(run(0), (Status.Limit, 0), clue(source))

    checkLimit("^$", "")(Status.Ok, 0)
    checkLimit("^a$", "")(Status.Fail, 0)
    checkLimit("^abc$", "abc")(Status.Ok, 3)
    checkLimit("^abc$", "abc!")(Status.Fail, 3)
    checkLimit("^(a|a){10}$", "a" * 10 + "b")(Status.Fail, 2046)
    checkLimit("^(?:a|a){10}b$", "a" * 10 + "b!")(Status.Fail, 3070)
    checkLimit("^a{0,9}$", "aaa")(Status.Ok, 3)
    checkLimit("^a{0,9}$", "aaa!")(Status.Fail, 3)
    checkLimit("^(ab)\\1$", "abab")(Status.Ok, 4)
    checkLimit("^(ab)\\1$", "abac")(Status.Fail, 3)
    // Moving the start of the matching is a step, too.
    checkLimit("(?<=^abc)$", "abc")(Status.Ok, 6)
    checkLimit("^(?:a|ab)", "ab", PythonRegex(), "p")(Status.Ok, 3)
    checkLimit("a", "aaa", JavaScript(JavaScript.Usage.MatchLoop))(Status.Ok, 3)

  test("Interpreter.run: the steps and the heat over the largest integer"):
    // The memoized states add `2^30` steps on `a` at once.
    val ir = ReDoS.parse("^(?:|){31}a$", "", JavaScript()).ir
    val program = ProgramBuilder.build(ir, false)
    val opts = options(program, true).copy(needsHeatmap = true)
    val result = Interpreter.run(program, ir.unitMode.decode("a!"), opts)
    assertEquals(result.status, Status.Limit)
    assertEquals(result.steps, Int.MaxValue)
    assertEquals(result.heatmap.values.toSeq, Seq(Int.MaxValue))

  test("Interpreter.run: the limit of a repeated search"):
    // The searches share the steps.
    val ir = ReDoS.parse("a*b|a", "", JavaScript(JavaScript.Usage.MatchLoop)).ir
    val program = ProgramBuilder.build(ir, false)
    val input = ir.unitMode.decode("a" * 100)
    for usesAcceleration <- Seq(false, true) do
      val opts = options(program, usesAcceleration)
      val result = Interpreter.run(program, input, opts.copy(limit = 1000))
      assertEquals(result.status, Status.Limit)
      assertEquals(result.captures, None)
      assert(clue(result.matches.size) > 1 && result.matches.size < 100)
      assert(clue(Interpreter.run(program, input, opts).steps) > 5000)

  test("Interpreter.run: python-regex's case-insensitive back-references"):
    val pr = PythonRegex()
    accepts("\\A(I)\\1\\z", pr, "I\u0131", "i")
    refutes("\\A(i)\\1\\z", pr, "i\u0131", "i")
    accepts("\\A(\u00df)\\1\\z", pr, "\u00dfss", "iV1")
    refutes("\\A(\u00df)\\1\\z", pr, "\u00dfss", "iV0")
    refutes("\\A(s)\\1\\z", pr, "s\u00df", "iV1")
    // `İ` keeps its simple folding, which matches `i`.
    accepts("\\A(\u0130)\\1\\z", pr, "\u0130i", "iV1")
    refutes("\\A(\u0130)\\1\\z", pr, "\u0130i\u0307", "iV1")
    accepts("(?<=[\u00df])y", pr, "ssy", "iV1")

  test("Interpreter.run: look-behinds"):
    // .NET and JavaScript match a look-behind backward, and the others forward from the starts before the position.
    check("(?<=(a|aa))b", "aab", JavaScript(), DotNet())(Seq(g(2, 3), g(1, 2)))
    check("(?<=(a|aa))b", "aab", Java(), PCRE(), Perl())(Seq(g(2, 3), g(0, 2)))
    check("(?<=(a)|(aa))b", "aab", JavaScript(), DotNet(), PCRE(), Ruby())(Seq(g(2, 3), g(1, 2)))
    check("(?<=(a)|(aa))b", "aab", Perl())(Seq(g(2, 3), unset, g(0, 2)))
    // Java tries the shortest start first and matches the first group at the end, which is not reproduced, and it holds
    // the group from the matching at the earlier position.
    check("(?<=(a)|(aa))b", "aab", Java())(Seq(g(2, 3), g(0, 1), g(0, 2)))
    check("(?<=(aa)|(a))b", "aab", Java())(Seq(g(2, 3), g(0, 2), g(0, 1)))
    check("(?<=(a{2})|(a))b", "aaab", Java())(Seq(g(3, 4), g(1, 3), g(0, 1)))
    check("(?<=(aa)|(a))b", "aab", JavaScript(), DotNet(), PCRE(), Perl(), Ruby())(Seq(g(2, 3), g(0, 2)))
    check("(?<=(a{2})|(a))b", "aaab", JavaScript(), DotNet(), PCRE(), Perl(), Ruby())(Seq(g(3, 4), g(1, 3)))
    check("(?<=(a{1,3}?))b", "aaab", Java(), PCRE(), Perl())(Seq(g(3, 4), g(0, 3)))
    check("(?<=(b)c|(a)bc)d", "abcd", PCRE(), Ruby())(Seq(g(3, 4), g(1, 2)))
    check("(?<=(b)c|(a)bc)d", "abcd", Java(), Perl())(Seq(g(3, 4), unset, g(0, 1)))
    check("(?<=(a)bc|(b)c)d", "abcd", Java(), PCRE(), Perl(), Ruby())(Seq(g(3, 4), g(0, 1)))
    check("(?<=(a)\\1)b", "aab", JavaScript())(Seq(g(2, 3), g(1, 2)))
    check("(?<=(a)\\1)b", "aab", PCRE())(Seq(g(2, 3), g(0, 1)))
    check("(?<=(a)\\1)b", "aab", DotNet())(NoMatch)
    // The match must end at the position.
    check("(?<=ab?+)b", "ab", Java(), PCRE(), Perl())(NoMatch)
    check("(?<=(?<=(a))(b))c", "abc", Java(), PCRE(), Perl(), Python(), Ruby())(Seq(g(2, 3), g(0, 1), g(1, 2)))
    check("(?(?<=(a|aa))b|x)", "aab", PCRE(), Perl())(Seq(g(2, 3), g(0, 2)))
    check("(?(?<=(a|aa))b|x)", "aab", DotNet())(Seq(g(2, 3)))
    check("(a)?(?<=(?(1)a{4}))x", "aaaax", PCRE())(Seq(g(3, 5), g(3, 4)))
    // PCRE steps back by the length of the `yes` branch even if the condition is false, and checks where an alternative
    // ends only if it has several starts.
    check("(a)?(?<=(?(1)a{4}))x", "ccccx", PCRE())(Seq(g(4, 5)))
    check("(a)?(?<=(?(1)a{4}))x", "x", PCRE())(NoMatch)
    check("(a)?(?<!(?(1)a{4}))x", "ccccx", PCRE())(NoMatch)
    check("(a)?(?<!(?(1)a{4}))x", "x", PCRE())(Seq(g(0, 1)))
    check("(a)?(?<*(?(1)a{4}))x", "ccccx", PCRE())(Seq(g(4, 5)))
    check("(a)?(?<=(?(1)a{4})c)x", "cddddx", PCRE())(Seq(g(5, 6)))
    check("(a)?(?<=(?(1)a{4})|b)x", "ccccx", PCRE())(Seq(g(4, 5)))
    check("(a)?(?<=(?(1)a{4})|b{1,2})x", "ccccx", PCRE())(NoMatch)
    check("(a)?(?<=(?(1)a{4})|b{4,5})x", "ccccx", PCRE())(Seq(g(4, 5)))
    check("(a)?(?(?<=(?(1)a{4}))x|y)", "ccccx", PCRE())(Seq(g(4, 5)))
    // The alternatives share the minimum length if a length varies.
    check("(a)?(?<=(?(1)a{4})c|b{1,2})x", "cx", PCRE())(Seq(g(1, 2)))
    check("(?<=(?:a(*ACCEPT))bc|d{1,2})x", "ax", PCRE())(Seq(g(1, 2)))
    check("(z)?((?(1)a{2}))(?<=\\2)x", "ccx", PCRE())(Seq(g(2, 3), unset, g(2, 2)))
    check("(?<=(?:a(*THEN)x|ab))c", "abc", PCRE())(Seq(g(2, 3)))
    // Perl's starts are of the lengths of the literals, so `ss` matching `ß` is too short there.
    check("(?iu)(?<=a(ss))x", "a\u00dfx", Perl())(NoMatch)
    check("(?iu)(?<=(ass))x", "assx", Perl())(Seq(g(3, 4), g(0, 3)))
    // `(*ACCEPT)` ends a look-behind anywhere, and PCRE's length of a branch ends at it.
    check("(?<=(a)(*ACCEPT)b)c", "ac", PCRE(), Perl())(Seq(g(1, 2), g(0, 1)))
    check("(?<=(a)(*ACCEPT)b)x", "aax", PCRE())(Seq(g(2, 3), g(1, 2)))
    check("(?<=(a)(*ACCEPT)b)x", "aax", Perl())(Seq(g(2, 3), g(0, 1)))
    check("(?<=(a(*ACCEPT)b))x", "abx", PCRE())(NoMatch)
    check("(?<=(a(*ACCEPT)b))x", "abx", Perl())(Seq(g(2, 3), g(0, 1)))
    check("(?<=(?:a(*ACCEPT))bc)x", "ax", PCRE())(NoMatch)
    check("(?<=(?:a(*ACCEPT))bc)x", "ax", Perl())(Seq(g(1, 2)))
    // Java steps back by code points, and an unbounded look-behind tries all the starts before the position.
    check("(?<=(.))x", "\uD83D\uDE00x", Java())(Seq(g(1, 2), g(0, 1)))
    check("(?<=(\\X\\X))c", "abc", Java())(Seq(g(2, 3), g(0, 2)))
    check("(?<=(a?+a))b", "aaab", Java())(Seq(g(3, 4), g(1, 3)))
    check("(?<=(a*))b", "aaab", Java())(Seq(g(3, 4), g(0, 3)))
    check("(?<=xy(a*))b", "aaab", Java())(NoMatch)
