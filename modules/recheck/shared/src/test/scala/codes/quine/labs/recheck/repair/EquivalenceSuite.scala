package codes.quine.labs.recheck
package repair

import scala.language.implicitConversions

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.exception.UnsupportedException
import codes.quine.labs.recheck.parameters.Parameters
import codes.quine.labs.recheck.vm.HeldCaptureAnalyzer
import codes.quine.labs.recheck.vm.Interpreter
import codes.quine.labs.recheck.vm.ProgramBuilder
import codes.quine.labs.resyntax.charset.UString
import codes.quine.labs.resyntax.dialect.Dialect
import codes.quine.labs.resyntax.ir.IRPattern

class EquivalenceSuite extends munit.FunSuite:

  given ctx: Context = Context()

  /** A pattern with its dialect. */
  final case class Pattern(source: String, dialect: Dialect = Dialect.JavaScript(), flags: String = ""):

    lazy val ir: IRPattern = ReDoS.parse(source, flags, dialect).ir

    /** Returns the captures of the indices of this pattern in each match by the interpreter, or in the first one
      * without the indices.
      */
    def extract(input: String, indices: Seq[Int]): Seq[Seq[(Int, Int)]] =
      val options = Interpreter.Options(
        needsMatchCaptures = true,
        limit = Int.MaxValue,
        accelerationHitRatio = Parameters.DefaultAccelerationHitRatio
      )
      val result = Interpreter.run(ProgramBuilder.build(ir, false), ir.unitMode.decode(input), options)
      val matches = result.matchCaptures.map(cs => indices.map(i => (cs(2 * i), cs(2 * i + 1))))
      if indices.isEmpty then matches.take(1) else matches

  given Conversion[String, Pattern] = Pattern(_)

  def findCounterexample(
      a: IRPattern,
      b: IRPattern,
      captures: Seq[(Int, Int)],
      maxDFASize: Int = Int.MaxValue,
      maxNFASize: Int = Int.MaxValue
  ): Option[UString] =
    Equivalence.findCounterexample(
      a,
      b,
      captures,
      maxBackReferenceStrings = Parameters.DefaultMaxBackReferenceStrings,
      maxDFASize = maxDFASize,
      maxNFASize = maxNFASize
    )

  /** Returns the shortest counterexample, after checking that the interpreter tells the patterns apart on it, and does
    * not on the shorter inputs of the characters.
    */
  def counterexample(a: Pattern, b: Pattern, captures: Seq[(Int, Int)], chars: String = "abc")(using
      loc: munit.Location
  ): Option[String] =
    def differs(input: String): Boolean =
      a.extract(input, captures.map(_._1)) != b.extract(input, captures.map(_._2))
    val result = findCounterexample(a.ir, b.ir, captures).map(a.ir.unitMode.encode)
    val bound = result.fold(5)(_.length - 1)
    val shorter = (0 to bound).iterator.flatMap(n =>
      Iterator.fill(n)(chars).toSeq.foldLeft(Iterator(""))((ss, cs) => ss.flatMap(s => cs.iterator.map(s + _)))
    )
    for input <- shorter do assert(!differs(input), s"the interpreter tells the patterns apart on ${input}")
    for input <- result do assert(differs(input), s"the interpreter does not tell the patterns apart on ${input}")
    result

  test("Equivalence.findCounterexample: matching"):
    assertEquals(counterexample("a", "a", Seq.empty), None)
    assertEquals(counterexample("a", "b", Seq.empty), Some("a"))
    assertEquals(counterexample("^a$", "^(?:a|ab)$", Seq.empty), Some("ab"))
    assertEquals(counterexample("a|ab", "ab|a", Seq.empty), None)

  test("Equivalence.findCounterexample: expanded back-references"):
    assertEquals(counterexample("^(a|b)\\1$", "^(?:aa|bb)$", Seq.empty), None)
    assertEquals(counterexample("^(a|b)\\1$", "^[ab]{2}$", Seq.empty).map(_.length), Some(2))
    // A reference to an unset group matches the empty string in JavaScript.
    assertEquals(counterexample("^(?:(a)|b)\\1$", "^(?:aa|b)$", Seq.empty), None)
    assertEquals(counterexample("^(a)\\1|b$", "^(a)a|b$", Seq((1, 1))), None)

  test("Equivalence.findCounterexample: whole match"):
    assertEquals(counterexample("a|ab", "ab|a", Seq((0, 0))), Some("ab"))
    assertEquals(counterexample("a+", "aa*", Seq((0, 0))), None)
    assertEquals(counterexample("a+", "a+?", Seq((0, 0))), Some("aa"))
    assertEquals(counterexample("ab|ac", "a[bc]", Seq((0, 0))), None)
    assertEquals(counterexample("b|ab", "a?b", Seq((0, 0))), None)

  test("Equivalence.findCounterexample: captures"):
    assertEquals(counterexample("(a)+", "(?:a)*(a)", Seq((0, 0), (1, 1))), None)
    assertEquals(counterexample("(a)+", "(a)(?:a)*", Seq((0, 0), (1, 1))), Some("aa"))
    assertEquals(counterexample("(a)+", "(a)(?:a)*", Seq((0, 0))), None)
    assertEquals(counterexample("(a)|(b)", "(b)|(a)", Seq((1, 2), (2, 1))), None)
    assertEquals(counterexample("(a)|(b)", "(b)|(a)", Seq((1, 1))), Some("a"))
    assertEquals(counterexample("(a)?b", "(?:(a)b|b)", Seq((0, 0), (1, 1))), None)
    assertEquals(counterexample("(a+?)(a*)", "(a)(a*)", Seq((0, 0), (1, 1), (2, 2))), None)
    assertEquals(counterexample("(?:(?!ab)()|)a", "(?:()|)a", Seq((0, 0), (1, 1))), Some("ab"))
    // The ε-loop of `(a*)*` marks the capture again and again.
    assertEquals(counterexample("(a*)*b", "(a*)b", Seq((1, 1))), Some("b"))

  test("Equivalence.findCounterexample: captures unset on each iteration"):
    val captures = Seq((0, 0), (1, 1))
    val (js, java) = (Pattern("(?:(a)|b)+", flags = "u"), Pattern("(?:(a)|b)+", Dialect.Java()))
    assertEquals(counterexample(js, java, captures), Some("ab"))
    assertEquals(counterexample(Pattern("(?:(a)|b)+"), Pattern("(?:b|(a))+"), captures), None)

  test("Equivalence.findCounterexample: empty iterations"):
    val dialects = Seq(
      Dialect.JavaScript(),
      Dialect.Java(),
      Dialect.Perl(),
      Dialect.PCRE(),
      Dialect.Python(),
      Dialect.Ruby(),
      Dialect.DotNet()
    )
    val pairs = Seq(
      "^(a*)*b" -> "^(a*)b",
      "^(a|)*b" -> "^(a)*b",
      "^(?:(a)|b|)*c" -> "^(?:(a)|b)*c",
      "^(a|)?b" -> "^(a)?b",
      "^(a|)+b" -> "^(a)*b",
      "^(a|){2}b" -> "^(a){0,2}b",
      "^(a|){1,3}b" -> "^(a){0,3}b",
      "^(a|){2,}b" -> "^(a)*b",
      "^(|a)*b" -> "^(a)*b",
      "^(|a)+?b" -> "^(a)*?b"
    )
    // The dialects differ on these, so this checks that the counterexamples agree with the interpreter.
    for dialect <- dialects; (a, b) <- pairs do
      val (patternA, patternB) = (Pattern(a, dialect), Pattern(b, dialect))
      val isHeld =
        HeldCaptureAnalyzer.analyze(patternA.ir).nonEmpty || HeldCaptureAnalyzer.analyze(patternB.ir).nonEmpty
      counterexample(patternA, patternB, if isHeld then Seq((0, 0)) else Seq((0, 0), (1, 1)), "ab")
    assertEquals(counterexample("^(a|)*b", "^(a)*b", Seq((1, 1))), None)
    assertEquals(
      counterexample(Pattern("^(a|)*b", Dialect.Python()), Pattern("^(a)*b", Dialect.Python()), Seq((1, 1))),
      Some("b")
    )
    // The copies for `(*NOTEMPTY)` and an atomic group check the empty iterations too.
    for (a, b) <- Seq("(*NOTEMPTY)^(a|)*b" -> "(*NOTEMPTY)^(a)*b", "^(?>(a|)*)b" -> "^(?>(a)*)b") do
      assertEquals(counterexample(Pattern(a, Dialect.PCRE()), Pattern(b, Dialect.PCRE()), Seq((1, 1))), Some("b"))

  test("Equivalence.findCounterexample: look-around assertions"):
    assertEquals(counterexample("a(?=b)", "(?=ab)a", Seq((0, 0))), None)
    assertEquals(counterexample("a(?!b)", "a(?=c)", Seq((0, 0))), Some("a"))
    assertEquals(counterexample("(?<=a)b", "(?<=[ac])b", Seq((0, 0))), Some("cb"))
    assertEquals(counterexample("\\ba", "(?<!\\w)a", Seq((0, 0))), None)
    assertEquals(
      counterexample(Pattern("a\\Kb", Dialect.PCRE()), Pattern("(?<=a)b", Dialect.PCRE()), Seq((0, 0))),
      None
    )

  test("Equivalence.findCounterexample: captures in negative look-around assertions"):
    // A capture in a negative look-around is never set.
    assertEquals(counterexample("(?!(b))a", "(?!b)a()", Seq((1, 1))), Some("a"))
    assertEquals(counterexample("(?:(?!(a)b)\\w)*$", "(?:(?!ab)\\w)*$(x)?", Seq((0, 0), (1, 1))), None)
    assertEquals(counterexample("(?<!(a))b", "(?<!a)b", Seq((0, 0))), None)

  test("Equivalence.findCounterexample: captures in positive look-ahead assertions"):
    val captures = Seq((0, 0), (1, 1))
    // A look-ahead sets its captures when it is tried, at the positions after it.
    assertEquals(counterexample("(?=(a))a", "(a)", captures), None)
    assertEquals(counterexample("(?=(a*))a*", "(a*)", captures), None)
    assertEquals(counterexample("(?=(ab))a", "(?=a(b))a", Seq((1, 1))), Some("ab"))
    assertEquals(counterexample("(?=a(?=(b)))ab", "(?=a(b))ab", captures), None)
    // The look-aheads of the iterations overlap, and the last one tried sets the capture.
    assertEquals(counterexample("^(?:(?=([ab]))[ab])+$", "^[ab]*(?=([ab]))[ab]$", captures), None)
    assertEquals(counterexample("^(?:(?=(a*b))a)*b$", "^(?:(?=(a+b))a)*b$", captures), None)
    assertEquals(counterexample("^(?:(?=(a*b))a)*b$", "^(?:a(?=(a*b)))*b$", captures), Some("ab"))
    // A capture set after a look-ahead at its position is set later than the look-ahead sets it.
    val dotNet = Dialect.DotNet()
    assertEquals(
      counterexample(Pattern("(?=(?<x>ab))(?<x>a)", dotNet), Pattern("(?<x>a)(?=b)", dotNet), captures),
      None
    )
    assertEquals(
      counterexample(Pattern("(?<x>)(?=(?<x>ab))a", dotNet), Pattern("(?=(?<x>ab))a", dotNet), captures),
      None
    )
    // The look-aheads in an atomic group set their captures as they do outside it.
    val pcre = Dialect.PCRE()
    assertEquals(counterexample(Pattern("(?>(?=(a))a)b", pcre), Pattern("(?=(a))ab", pcre), captures), None)

  test("Equivalence.findCounterexample: captures in positive look-behind assertions"):
    val captures = Seq((0, 0), (1, 1))
    // A look-behind sets its captures when it is tried, at the positions before it.
    assertEquals(counterexample("(?<=(a))b", "(a)b", Seq((1, 1))), None)
    assertEquals(counterexample("a(?<=(a))", "(a)", captures), None)
    assertEquals(counterexample("(?<=(ab))c", "(?<=a(b))c", Seq((1, 1))), Some("abc"))
    assertEquals(counterexample("(?<=(a+))b", "(?<=(a))b", Seq((1, 1))), Some("aab"))
    // It reads the input backward, so the last capture that it sets is the first in the input.
    assertEquals(counterexample("(?<=(a)*)b", "(?<=(?:(a)a*)?)b", captures), None)
    assertEquals(counterexample("^(?:a(?<=(a))b)+$", "^(?:(a)b)+$", captures), None)
    assertEquals(counterexample("(?=a(?<=(a)))a", "(?=(a))a", captures), None)
    // A nested look-behind reads the input backward too, and the marks before it go with it.
    assertEquals(counterexample("(?<=(?<=a)(a))b", "(?<=a(a))b", captures), None)
    assertEquals(counterexample("(?<=(?<=a)(a))b", "(?<=(a))b", Seq((1, 1))), Some("ab"))
    val pcre = Dialect.PCRE()
    assertEquals(counterexample(Pattern("(?<=(a)b)c", pcre), Pattern("(?<=(a))bc", pcre), Seq((1, 1))), None)

  test("Equivalence.findCounterexample: atomic groups"):
    val perl = Dialect.Perl()
    assertEquals(counterexample(Pattern("(?>a|ab)c", perl), Pattern("ac", perl), Seq((0, 0))), None)
    assertEquals(counterexample(Pattern("(?>(a)|ab)c", perl), Pattern("(a)c", perl), Seq((0, 0), (1, 1))), None)
    assertEquals(
      counterexample(Pattern("(?>(a)|(ab))c", perl), Pattern("(?:(a)|(ab))c", perl), Seq((2, 2))),
      Some("abc")
    )
    assertEquals(counterexample(Pattern("(?>a+)b", perl), Pattern("a+b", perl), Seq((0, 0))), None)
    assertEquals(counterexample(Pattern("(?>a*)a", perl), Pattern("a+", perl), Seq.empty), Some("a"))

  for (name, dialect, a, b) <- Seq(
      ("Java", Dialect.Java(), "^(?:[ab]*[bc]*(?=(a|z))z|[abc]+)$", "^(?:[ab]*+[bc]*(?=(a|z))z|[abc]+)$"),
      ("Java's iterations", Dialect.Java(), "^(?:(?:(a)b)*c|[ab]+)$", "^(?:(?:(a)b)*+c|[ab]+)$"),
      (
        "Boost.Regex",
        Dialect.BoostRegex(),
        "^(?:[ab]*[bc]*(?>(a))(?!)|[abc]+)$",
        "^(?:[ab][bc]*(?>(a))(?!)|[abc]+)$"
      ),
      ("Perl", Dialect.Perl(), "^(?!(a)b)a$", "^(?!(a)[b])a$")
    )
  do
    test(s"Equivalence.findCounterexample: held captures: $name"):
      val (irA, irB) = (Pattern(a, dialect).ir, Pattern(b, dialect).ir)
      assertEquals(findCounterexample(irA, irB, Seq((0, 0))), None)
      interceptMessage[UnsupportedException]("equivalence of captures that the engine may hold"):
        findCounterexample(irA, irB, Seq((0, 0), (1, 1)))

  test("Equivalence.findCounterexample: held captures of different matches"):
    val (a, b) = (Pattern("^(?=(a))a$", Dialect.Java()), Pattern("^(?=(a))a+$", Dialect.Java()))
    assertEquals(counterexample(a, b, Seq((0, 0), (1, 1))), Some("aa"))
    // Only the held capture differs on a shorter input.
    val (c, d) = (Pattern("^(?:(?=(a))b|a|xx)$", Dialect.Java()), Pattern("^(?:a|(?=(a))b)$", Dialect.Java()))
    assertEquals(findCounterexample(c.ir, d.ir, Seq((0, 0), (1, 1))), Some(c.ir.unitMode.decode("xx")))
    assertEquals(c.extract("a", Seq(0, 1)), Seq(Seq((0, 1), (0, 1))))
    assertEquals(d.extract("a", Seq(0, 1)), Seq(Seq((0, 1), (-1, -1))))

  test("Equivalence.findCounterexample: back-references to held captures"):
    val (star, plus) = ("^(?:(a)b)*ab\\1$", "^(?:(a)b)+ab\\1$")
    for (a, b) <- Seq(star -> plus, star -> "^(?:(a)b)*aba$") do
      interceptMessage[UnsupportedException]("back-reference"):
        findCounterexample(Pattern(a, Dialect.Java()).ir, Pattern(b, Dialect.Java()).ir, Seq((0, 0)))
    assertEquals(Pattern(star, Dialect.Java()).extract("aba", Seq(0)), Seq(Seq((0, 3))))
    assertEquals(Pattern(plus, Dialect.Java()).extract("aba", Seq(0)), Seq.empty)
    val pcre = Dialect.PCRE()
    assertEquals(counterexample(Pattern(star, pcre), Pattern(plus, pcre), Seq((0, 0))), None)

  test("Equivalence.findCounterexample: longest matches"):
    val regex = Dialect.PythonRegex()
    def longest(source: String): Pattern = Pattern(s"(?p)$source", regex)
    assertEquals(counterexample(longest("(a|ab)"), longest("(ab|a)"), Seq((0, 0), (1, 1))), None)
    assertEquals(counterexample(Pattern("(a|ab)", regex), longest("(a|ab)"), Seq((0, 0))), Some("ab"))
    // A longer match than the first one ends later, and a track trying one fails after it.
    assertEquals(counterexample(longest("a|abc"), Pattern("a(?:bc)?", regex), Seq((0, 0))), None)
    // The first of the longest matches makes the captures.
    assertEquals(counterexample(longest("(a|ab)(c|bcd)(d*)"), longest("(ab|a)(c|bcd)(d*)"), Seq((1, 1))), Some("abcd"))

  private val contiguous = Dialect.Java(Dialect.Java.Usage.ContiguousMatchLoop)

  private val repeatedDialects = Seq(
    Dialect.JavaScript(),
    Dialect.Java(),
    Dialect.DotNet(),
    Dialect.PCRE(),
    Dialect.Perl(),
    Dialect.Python(),
    Dialect.PythonRegex(),
    Dialect.Ruby(),
    Dialect.ICU(),
    Dialect.BoostRegex()
  ).map(_.withMatchLoop)

  /** Defines a test comparing the patterns by repeated searches in each dialect. */
  def testRepeated(
      name: String,
      a: String,
      b: String,
      captures: Seq[(Int, Int)],
      expected: Option[String],
      dialects: Seq[Dialect] = repeatedDialects :+ contiguous
  )(using loc: munit.Location): Unit =
    test(s"Equivalence.findCounterexample:repeated searches: $name"):
      for dialect <- dialects do
        assertEquals(counterexample(Pattern(a, dialect), Pattern(b, dialect), captures), expected, dialect)

  private val (javascriptLoop, pythonLoop) = (Dialect.JavaScript().withMatchLoop, Dialect.Python().withMatchLoop)
  private val (javaLoop, pcreLoop) = (Dialect.Java().withMatchLoop, Dialect.PCRE().withMatchLoop)

  testRepeated("the same matches", "a+", "aa*", Seq((0, 0)), None)
  testRepeated("the first match", "a|ab", "ab|a", Seq((0, 0)), Some("ab"))
  testRepeated("a later match", "a", "(?<!a)a", Seq((0, 0)), Some("aa"))
  testRepeated("only whether they match", "a", "(?<!a)a", Seq.empty, None)
  testRepeated("a match only at the begin", "a", "^a", Seq((0, 0)), Some("aa"), Seq(contiguous))
  // No search begins between `a` and `b`.
  testRepeated("a position that no search begins at", "ab|b", "ab|(?<!a)b", Seq((0, 0)), None)
  testRepeated("captures of a later match", "(a)|b", "(?<!b)(a)|a|b", Seq((0, 0), (1, 1)), Some("ba"))
  // The next search begins in what the look-ahead of the match before it reads.
  testRepeated(
    "captures after the match",
    "a(?=(b*))|b",
    "a(?=(b?))|b",
    Seq((0, 0), (1, 1)),
    Some("abb"),
    Seq(javascriptLoop, pythonLoop, pcreLoop)
  )
  testRepeated(
    "captures before the match",
    "(?<=(a|b))c",
    "(?<=([ab]))c",
    Seq((0, 0), (1, 1)),
    None,
    Seq(javascriptLoop, pythonLoop, pcreLoop)
  )
  testRepeated("captures without the match", "a(b)", "(?<=a)(b)", Seq((1, 1)), None, repeatedDialects)
  testRepeated("the number of the matches", "(a)?b", "(?<!b)(a)?b", Seq((1, 1)), Some("bb"))
  testRepeated("empty matches", "a*", "a*?", Seq((0, 0)), Some("a"))
  testRepeated("the end after an empty match", "a*", "(?:a+|(?!a))", Seq((0, 0)), None)

  testRepeated("after an empty match: advance", "|a", "", Seq((0, 0)), None, Seq(javascriptLoop, javaLoop, contiguous))
  testRepeated("after an empty match: retry", "|a", "", Seq((0, 0)), Some("a"), Seq(pythonLoop, pcreLoop))
  testRepeated("after an empty match: retry at the same position", "|ba", "|b(?=a)a", Seq((0, 0)), None)
  // PHP tries only the same position again, but the next search finds the same.
  testRepeated(
    "after an empty match: retry after it",
    "(?!c)|a",
    "(?!c)|(?<!b)a",
    Seq((0, 0)),
    Some("ba"),
    Seq(pcreLoop)
  )
  testRepeated("begins of searches", "\\Ga|b", "\\Ga|\\Gb|b", Seq((0, 0)), None, Seq(javaLoop, pcreLoop))
  testRepeated("begins after an empty match: Java", "\\Ga|", "", Seq((0, 0)), Some("a"), Seq(javaLoop))
  testRepeated("begins after an empty match: no `\\G` in Java", "(?!b)|\\Ga", "(?!b)", Seq((0, 0)), None, Seq(javaLoop))
  testRepeated("matches emptied by `\\K`: retry", "a\\K", "(?<=a)", Seq((0, 0)), None, Seq(pcreLoop))
  // Ruby begins the next search after the second `a`, which `a\K` does not read then.
  testRepeated(
    "matches emptied by `\\K`: advance",
    "a\\K",
    "(?<=a)",
    Seq((0, 0)),
    Some("aa"),
    Seq(Dialect.Ruby().withMatchLoop)
  )
  testRepeated(
    "longest matches",
    "(?p)(?:a|ab|abc)",
    "(?p)ab?c?",
    Seq((0, 0)),
    Some("ac"),
    Seq(Dialect.PythonRegex().withMatchLoop)
  )
  testRepeated(
    "the same longest matches",
    "(?p)(?:a|ab|abc)",
    "(?p)(?:abc|ab?)",
    Seq((0, 0)),
    None,
    Seq(Dialect.PythonRegex().withMatchLoop)
  )
  testRepeated("back-references", "(a|b)\\1", "(?:(a)a|(b)b)", Seq((0, 0)), None, Seq(javascriptLoop, pcreLoop))

  // The dialects differ on these, so this checks that the counterexamples agree with the interpreter.
  for dialect <- repeatedDialects :+ contiguous do
    test(s"Equivalence.findCounterexample: repeated searches as the interpreter: $dialect"):
      val pairs = Seq(
        "(a)*" -> "(a)*?",
        "(a)*" -> "(a)*|b",
        "(a)*|b" -> "(a)+|b|",
        "(a|)b?" -> "(a)?b?",
        "(a)??b" -> "(a)?b",
        "|(a)b" -> "|(a)",
        "\\b|(a)" -> "\\b|(a)(?=a)",
        "(a)$|b*" -> "b*(a)$|b*",
        "^(a)*|b" -> "^(a)*|bb?",
        "(?!a)|(a)b" -> "(?=b)|$|(a)b",
        "(?<=a)|(b)" -> "(?<=a)|(b)(?!a)",
        "(?<!a)(b)*" -> "(?<!a)(b)*|(?<=a)b"
      )
      for (a, b) <- pairs do
        val (patternA, patternB) = (Pattern(a, dialect), Pattern(b, dialect))
        val isHeld =
          HeldCaptureAnalyzer.analyze(patternA.ir).nonEmpty || HeldCaptureAnalyzer.analyze(patternB.ir).nonEmpty
        for captures <- Seq(Seq.empty, Seq((0, 0)), Seq((0, 0), (1, 1))) if !isHeld || !captures.contains((1, 1)) do
          counterexample(patternA, patternB, captures, "ab")

  test("Equivalence.findCounterexample: repeated searches ending apart"):
    interceptMessage[UnsupportedException]("equivalence of repeated searches ending apart"):
      findCounterexample(Pattern("(a)b?", javaLoop).ir, Pattern("(a)", javaLoop).ir, Seq((1, 1)))
    // A difference before them tells the patterns apart.
    assertEquals(counterexample(Pattern("(a)b?", javaLoop), Pattern("(a|c)", javaLoop), Seq((1, 1))), Some("c"))

  test("Equivalence.findCounterexample: unsupported repeated searches"):
    interceptMessage[UnsupportedException]("equivalence of different repeated searches"):
      findCounterexample(Pattern("a", javaLoop).ir, Pattern("a", pythonLoop).ir, Seq((0, 0)))
    val ruby = Dialect.Ruby(usage = Dialect.Ruby.Usage.ContiguousMatchLoop)
    interceptMessage[UnsupportedException]("\\K in contiguous repeated search"):
      findCounterexample(Pattern("a\\K", ruby).ir, Pattern("a\\K", ruby).ir, Seq((0, 0)))

  /** Defines a test comparing the captures 0 and 1 of the .NET patterns, which may have a group in another of the same
    * name.
    */
  def testNested(name: String, a: String, b: String, expected: Option[String]): Unit =
    test(s"Equivalence.findCounterexample:nested captures: $name"):
      val dotNet = Dialect.DotNet()
      assertEquals(counterexample(Pattern(a, dotNet), Pattern(b, dotNet), Seq((0, 0), (1, 1))), expected)

  testNested("the same as the outer one", "^(?<x>a(?<x>b)c)$", "^(?<x>abc)$", None)
  testNested("different from the begin of the inner one", "^(?<x>a(?<x>b)c)$", "^a(?<x>bc)$", Some("abc"))
  testNested("in a repetition", "^(?<x>a(?<x>b)?)+$", "^(?<x>ab?)+$", None)
  testNested("in a look-ahead", "^(?<x>a(?=(?<x>b)))b$", "^(?<x>a)b$", None)
  testNested("in a look-behind", "(?<=(?<x>a(?<x>b)c))$", "(?<=(?<x>abc))$", None)
  testNested("before a back-reference", "^(?<x>a(?<x>b)c)\\k<x>$", "^(?<x>abc)abc$", None)

  /** Tests `$` and `\Z` that match before a final line terminator too, without reading it. */
  def testChompTextEnd(
      name: String,
      dialect: Dialect,
      a: String,
      b: String,
      captures: Seq[(Int, Int)],
      expected: Option[String],
      chars: String = "a\n"
  )(using loc: munit.Location): Unit =
    test(s"Equivalence.findCounterexample: the end before a final line terminator: $name"):
      assertEquals(counterexample(Pattern(a, dialect), Pattern(b, dialect), captures, chars), expected)

  testChompTextEnd("reading it", Dialect.Python(), "a$", "a\\n?\\Z", Seq((0, 0)), Some("a\n"))
  testChompTextEnd("a look-ahead", Dialect.Python(), "a$", "a(?=\\n?\\Z)", Seq((0, 0)), None)
  testChompTextEnd("in a capture", Dialect.Python(), "(a$)", "(a\\n?\\Z)", Seq((1, 1)), Some("a\n"))
  testChompTextEnd("only matching", Dialect.Python(), "a$", "a\\n?\\Z", Seq.empty, None)
  testChompTextEnd("in a choice", Dialect.Python(), "a$|\\n\\Z", "a(?=\\n?\\Z)|\\n\\Z", Seq((0, 0)), None)
  testChompTextEnd("in an atomic group", Dialect.PCRE(), "(?>a$)", "a(?=\\n?\\z)", Seq((0, 0)), None)
  testChompTextEnd("only matching in an atomic group", Dialect.PCRE(), "(?>a$)", "a$", Seq.empty, None)
  testChompTextEnd("Ruby", Dialect.Ruby(), "a\\Z", "a(?=\\n?\\z)", Seq((0, 0)), None)
  testChompTextEnd(".NET", Dialect.DotNet(), "a$", "a(?=\\n?\\z)", Seq((0, 0)), None)
  testChompTextEnd("Perl", Dialect.Perl(), "a$", "a(?=\\n?\\z)", Seq((0, 0)), None)
  testChompTextEnd(
    "Java",
    Dialect.Java(),
    "a$",
    "a(?=(?:\\r\\n|[\\n\\r\\u0085\\u2028\\u2029])?\\z)",
    Seq((0, 0)),
    None,
    "a\r\n"
  )
  testChompTextEnd(
    "Java between CRLF",
    Dialect.Java(),
    "\\r$",
    "\\r(?=(?:\\r\\n|[\\r\\u0085\\u2028\\u2029])?\\z)",
    Seq((0, 0)),
    None,
    "a\r\n"
  )
  testChompTextEnd("an empty match", Dialect.PCRE(), "(*NOTEMPTY)$", "(?!)", Seq.empty, None)

  test("Equivalence.findCounterexample: surrogate pairs"):
    // A high surrogate followed by a low one is one character, so `[\uDC00x]` reads only `x` here.
    val (a, b) = (Pattern("^[\\uD800][\\uDC00x]$", flags = "u"), Pattern("^[\\uD800]x$", flags = "u"))
    assertEquals(counterexample(a, b, Seq.empty, "\ud800\udc00x"), None)

  test("Equivalence.findCounterexample: a surrogate before a low one"):
    // Only a low surrogate is a character by itself there.
    val a = Pattern("^[\\uDC01-\\uDFFF\\uD800-\\uDBFFx]\\uDC00$", flags = "u")
    val b = Pattern("^x\\uDC00$", flags = "u")
    assertEquals(counterexample(a, b, Seq.empty, "\ud800x"), Some("\udc01\udc00"))

  test("Equivalence.findCounterexample: different unit modes"):
    interceptMessage[UnsupportedException]("equivalence of different unit modes"):
      findCounterexample(Pattern("^a$").ir, Pattern("^(?:a|\ud83d\ude00)$", flags = "u").ir, Seq.empty)

  test("Equivalence.findCounterexample: too large"):
    // PCRE keeps the captures over the iterations, so a node may have any of them set.
    val ir = ReDoS.parse("^(?:(a)|(b)|(c)|(d)|(e)|(f)|(g)|(h))*$", "", Dialect.PCRE()).ir
    interceptMessage[UnsupportedException]("equivalence search is too large"):
      findCounterexample(ir, ir, (1 to 8).map(i => (i, i)), maxNFASize = 1000)
    interceptMessage[UnsupportedException]("look-ahead DFA size is too large"):
      findCounterexample(ir, ir, Seq((0, 0)), maxDFASize = 1)
    // The look-ahead DFAs are small, but not together.
    val (a, b) = (Pattern("^(?:a{101})*$").ir, Pattern("^(?:a{103})*$").ir)
    assertEquals(findCounterexample(a, b, Seq.empty).map(_.length), Some(101))
    interceptMessage[UnsupportedException]("equivalence search is too large"):
      findCounterexample(a, b, Seq.empty, maxNFASize = 5000)
    interceptMessage[UnsupportedException]("equivalence search is too large"):
      findCounterexample(a, b, Seq.empty, maxDFASize = 1000)
