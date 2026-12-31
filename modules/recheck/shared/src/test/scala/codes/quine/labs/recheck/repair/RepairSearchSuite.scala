package codes.quine.labs.recheck
package repair

import scala.collection.mutable
import scala.concurrent.duration.*

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.diagnostics.AttackComplexity
import codes.quine.labs.recheck.exception.TimeoutException
import codes.quine.labs.recheck.exception.UnsupportedException
import codes.quine.labs.recheck.parameters.Checker
import codes.quine.labs.recheck.parameters.Parameters
import codes.quine.labs.recheck.repair.RepairSearch.Result
import codes.quine.labs.recheck.repair.Rx.ComparisonKind
import codes.quine.labs.recheck.vm.Interpreter
import codes.quine.labs.resyntax.charset.UString
import codes.quine.labs.resyntax.dialect.Dialect

class RepairSearchSuite extends munit.FunSuite:

  override val munitTimeout: Duration = 120.seconds

  given ctx: Context = Context()

  /** Searches for a repair keeping the captures (by default, the whole match and every capture), and drops the
    * complexity of a safe one.
    *
    * It checks that the edits make the repaired source.
    */
  def search(
      source: String,
      dialect: Dialect = Dialect.JavaScript(),
      captures: Option[Seq[Int]] = None,
      params: Parameters = Parameters()
  )(using ctx: Context): Result =
    val searchParams = params.copy(dialect = dialect)
    val original = Repair.Pattern.parse(source, "", dialect)
    val kept = captures.getOrElse(0 to original.ir.captureCount)
    RepairSearch(original, kept, searchParams, RepairCache(searchParams)).run() match
      case Result.Repaired(repaired, indices, complexity, comparison) =>
        assertEquals(repaired.edits.foldLeft(source)((s, edit) => edit(s)), repaired.source)
        val isSafe = complexity.isInstanceOf[AttackComplexity.Safe]
        Result.Repaired(repaired, indices, if isSafe then AttackComplexity.Linear else complexity, comparison)
      case result => result

  /** Returns the result of a safe repair to the source, keeping the captures (by default, all of it). */
  def repaired(
      source: String,
      dialect: Dialect = Dialect.JavaScript(),
      comparison: ComparisonKind = ComparisonKind.Same,
      captures: Option[Seq[Int]] = None
  ): Result =
    val pattern = Repair.Pattern.parse(source, "", dialect)
    Result.Repaired(pattern, captures.getOrElse(0 to pattern.ir.captureCount), AttackComplexity.Linear, comparison)

  /** Returns the comparison with the input that only the original matches, with the ranges of its captures. */
  def differentOn(input: String, ranges: (Int, Int)*): ComparisonKind =
    ComparisonKind.Different(Rx.Counterexample(UString.from(input.map(_.toInt)), Some(ranges.map(Some(_))), None))

  /** Defines a test that the search repairs the source into the safe `expected`, where `indices` are the indices of the
    * captures in it (by default, the same as `captures`).
    */
  def testRepaired(
      name: String,
      source: String,
      expected: String,
      dialect: Dialect = Dialect.JavaScript(),
      comparison: ComparisonKind = ComparisonKind.Same,
      captures: Option[Seq[Int]] = None,
      indices: Option[Seq[Int]] = None,
      params: Parameters = Parameters()
  )(using loc: munit.Location): Unit =
    test(s"RepairSearch#run:$name: $source (${dialect.name})"):
      assertEquals(
        search(source, dialect, captures, params),
        repaired(expected, dialect, comparison, indices.orElse(captures))
      )

  for source <- Seq("^a+$", "^(?:a|b)*$") do
    test(s"RepairSearch#run:safe: $source"):
      assertEquals(search(source), Result.Safe)

  testRepaired("nested repetitions", "^(a+)+$", "^(a+)$")
  testRepaired("nested repetitions", "^(?:a+)+$", "^a+$", Dialect.Java())

  testRepaired("longest matches", "(?p)^(a+)+$", "(?p)^(a+)$", Dialect.PythonRegex())
  testRepaired("longest matches", "(?p)^(a|a)*$", "(?p)^(a)*$", Dialect.PythonRegex())

  testRepaired("alternatives", "^(?:a|a)*$", "^a*$")
  testRepaired("alternatives", "^(?:\\w|\\d)+$", "^(?:\\w)+$")
  testRepaired("alternatives", "^(ab|abab)*$", "^(ab)*$")
  testRepaired("alternatives", "^(?:a|b|ab)*$", "^(?:a|b)*$")

  testRepaired("powers of a word", "^(aa|aaa)*$", "^(?:(?:aa)*(aa|aaa))?$")
  testRepaired(
    "powers of a word without the capture",
    "^(aa|aaa)*$",
    "^(?:aa)*(?:aaa)?$",
    captures = Some(Seq(0))
  )

  testRepaired("adjacent repetitions", "^\\s*\\s*$", "^\\s*$")
  testRepaired("adjacent repetitions", "^a*[ab]*$", "^[ab]*$")
  testRepaired("adjacent repetitions", "^a*a*b", "^a*b")
  testRepaired("adjacent repetitions", "^\\s*,?\\s*$", "^\\s*(?:,\\s*)?$")

  testRepaired("adjacent repetitions across groups", "^([^;]+).* Build", "^([^;]+)(?:;.*)? Build")
  testRepaired(
    "adjacent repetitions across groups",
    "^S-[a-z ]+(-?[^ ]*|) Build$",
    "^S-[a-z ]+((?![a-z])-?[^ ]*|) Build$"
  )

  test("RepairSearch#run:spaces at the end"):
    // It does not match only spaces.
    assertEquals(
      search("^\\{\\s*([^;]+?)\\s*\\}$"),
      repaired(
        "^\\{\\s*([^\\s;]+(?:\\s+[^\\s;]+)*)\\s*\\}$",
        comparison = differentOn("{\t}", (0, 3), (1, 2))
      )
    )

  testRepaired("words with separators", "^(?:\\w+\\s?)*$", "^(?:\\w\\s?)*$")
  testRepaired("words with separators", "^(\\w+\\s?)*$", "^(\\w++\\s?)*$", Dialect.Java())

  testRepaired("optional parts between repetitions", "^\\d+\\.?\\d+$", "^\\d+(?:\\.\\d+|\\d)$")
  testRepaired("optional parts between repetitions", "^(\\d+\\.?\\d+)$", "^(\\d+(?:\\.\\d+|\\d))$")
  testRepaired("optional parts between repetitions", "^[a-z0-9]+[a-z0-9._-]*@", "^[a-z0-9][a-z0-9._-]*@")

  // `\K` keeps the start of the match, and `\G` the matches after another one in the same line.
  for dialect <- Seq(Dialect.PCRE(), Dialect.Ruby(), Dialect.Perl(), Dialect.PythonRegex(), Dialect.BoostRegex()) do
    testRepaired("starts of searches", "foo.*?bar", "(?:(?<!.)|\\G)(?:(?!foo).)*\\Kfoo.*?bar", dialect)
  testRepaired("starts of searches", "foo[a-z]*bar", "foo(?:(?!foo)[a-z])*bar", captures = Some(Seq.empty))
  // The last `Mozilla` before `Mobile` is no start to read once, as each one may read `Mobile.*` to the end.
  testRepaired(
    "starts of searches",
    "Mozilla.*Mobile.*AspiegelBot",
    "(?<!.)(?:(?!Mozilla).)*Mozilla(?:(?!Mobile).)*Mobile.*AspiegelBot",
    captures = Some(Seq.empty)
  )

  // The repetitions stop at the next start, so a match may start later, but it keeps the captures.
  testRepaired(
    "repetitions that stop at the next start",
    "\\[\\[([a-z]{2}|simple):([^\\]]+?)\\]\\]",
    "\\[\\[([a-z]{2}|simple):([^\\]](?:(?!\\[\\[(?:[a-z]{2}|simple):)[^\\]])*?)\\]\\]",
    Dialect.PCRE(),
    differentOn("[[ss:[[[ss:]]", (0, 13), (2, 4), (5, 11))
  )

  // A repeated search has the empty match after the spaces too.
  testRepaired("searches", "\\s*$", "(?:(?<!\\s)\\s+)?$")
  testRepaired("searches", "(\\d+)+x", "(?<!\\d)(\\d+)x")
  // A match may start right after another one (e.g. `aa_Waa_W`), which only `\G` tells.
  testRepaired("searches", "([a-zA-Z]+)_W", "(?:(?<![a-zA-Z])|\\G)([a-zA-Z]+)_W", Dialect.Java())
  // JavaScript has no `\G`, so a match may start after a character that another one ends with (e.g. `a b/a b`).
  testRepaired("searches", "[a-z/]+[a-z](?: [a-z]+)?", "(?<![\\/])[a-z/]+[a-z](?: [a-z]+)?")
  // The regex of the outage of Stack Overflow in 2016.
  for dialect <- Seq(Dialect.DotNet(), Dialect.JavaScript()) do
    testRepaired(
      "searches",
      "^[\\s\\u200c]+|[\\s\\u200c]+$",
      "^[\\s\\u200c]+|(?<![\\s\\u200c])[\\s\\u200c]+$",
      dialect
    )
  testRepaired("searches", "(\\s)+$", "(?<!\\s)(\\s)+$")
  testRepaired("searches", "\\s\\s*$", "(?<!\\s)\\s\\s*$")
  testRepaired("searches", "([a-z]+)*$", "(?:(?<![a-z])([a-z]+))?$")

  test("RepairSearch#run:the outage of Cloudflare"):
    // The regex of the outage in 2019. A line of one of the characters is no attack any longer, though many lines are,
    // as each one is a start to read all of the lines after it.
    val item = "(?:\\\"|'|\\]|\\}|\\\\|\\d|(?:nan|infinity|true|false|null|undefined|symbol|math)|\\`|\\-|\\+)"
    val signs = "(?:\\s|-|~|!|{}|\\|\\||\\+)*"
    search(s"(?:$item+[)]*;?($signs.*(?:.*=.*)))", Dialect.PCRE()) match
      case Result.Repaired(repaired, indices, complexity: AttackComplexity.Polynomial, _) =>
        val stop = item.drop(3).dropRight(1)
        assertEquals(repaired.source, s"(?:(?<!.)|\\G)(?:(?!$stop).)*\\K(?:$item++[)]*+;?($signs+.*(?:=.*)))")
        assertEquals(indices, Seq(0, 1))
        assertEquals(complexity.degree, 2)
      case result => fail(s"unexpected result: $result")

  test("RepairSearch#run:the outage of Cloudflare without the match"):
    // Only whether it matches does not need the lines again, as it starts at the last one of the characters. It has
    // fewer alternatives than the regex of the outage.
    val stop = "\\\"|\\}|(?:nan|null)|\\-"
    search(
      s"(?:(?:$stop)+[)]*;?((?:\\s|-|~|!|{}|\\|\\|)*.*(?:.*=.*)))",
      Dialect.PCRE(),
      captures = Some(Seq.empty)
    ) match
      case Result.Repaired(repaired, _, _: AttackComplexity.Safe, comparison) =>
        val other = s"(?:(?!$stop).)"
        assertEquals(repaired.source, s"(?:(?:$stop)[)]*+;?((?:\\s|~|!|\\|\\|)*+$other?(?:$other*=.*)))")
        assertEquals(comparison, ComparisonKind.Same)
      case result => fail(s"unexpected result: $result")

  test("RepairSearch#run:the outage of Cloudflare without the match in JavaScript"):
    // Negative look-aheads after the repetitions of the alternatives are instead of the possessive quantifiers.
    val stop = "\\\"|\\}|(?:nan|null)|\\-"
    search(s"(?:(?:$stop)+[)]*;?((?:\\s|-|~|!|{}|\\|\\|)*.*(?:.*=.*)))", captures = Some(Seq.empty)) match
      case Result.Repaired(repaired, _, _: AttackComplexity.Safe, comparison) =>
        val other = s"(?:(?!$stop).)"
        val signs = "(?:\\s|~|!|\\|\\|)*(?!\\s|~|!|\\|\\|)"
        assertEquals(repaired.source, s"(?:(?:$stop)[)]*(?![)]);?($signs$other?(?:$other*=.*)))")
        assertEquals(comparison, ComparisonKind.Same)
      case result => fail(s"unexpected result: $result")

  // The repair removes the first capture, so the second one is the first after it.
  testRepaired(
    "captures not kept",
    "^(\\s*x\\s*)*(a+)+$",
    "^(?:\\s*x(?:\\s*x)*\\s*)?(a+)$",
    captures = Some(Seq(0, 2)),
    indices = Some(Seq(0, 1))
  )
  // The first capture is not kept, so its repetition may read only the minimum.
  testRepaired("captures not kept", "^([a-z]+\\s?)+(x)$", "^([a-z]\\s?)+(x)$", captures = Some(Seq(0, 2)))

  // .NET keeps the written numbers, and gives the names the ones after them that are free.
  for (source, captures, expected, indices) <- Seq(
      ("^(aa|aaa)*(?<5>y)$", Seq(0, 5), "^(?:aa)*(?:aaa)?(?<5>y)$", Seq(0, 5)),
      ("^(?<x>aa|aaa)*(?<2>y)(?<z>z)$", Seq(0, 3), "^(?:aa)*(?:aaa)?(?<2>y)(?<z>z)$", Seq(0, 1)),
      ("^(aa|aaa)*(?<x>y)(z)$", Seq(0, 3), "^(?:aa)*(?:aaa)?(?<x>y)(z)$", Seq(0, 2))
    )
  do
    testRepaired(
      "numbers of captures after removed ones",
      source,
      expected,
      Dialect.DotNet(),
      captures = Some(captures),
      indices = Some(indices)
    )
  // A group that never runs has a number too.
  testRepaired(
    "numbers of captures after removed ones",
    "^(aa|aaa)*(?(DEFINE)(x))(b)$",
    "^(?:aa)*(?:aaa)?(?(DEFINE)(x))(b)$",
    Dialect.PCRE(),
    captures = Some(Seq(0, 2)),
    indices = Some(Seq(0, 1))
  )
  // The groups of the same name of python-regex have the same number, which the other one keeps.
  testRepaired(
    "numbers of captures after removed ones",
    "^(?<x>aa|aaa)*(?<x>y)(z)$",
    "^(?:aa)*(?:aaa)?(?<x>y)(z)$",
    Dialect.PythonRegex(),
    captures = Some(Seq(0, 2))
  )

  for reference <- Seq("(?=(b))\\2", "(?(DEFINE)\\1)", "(?(DEFINE)(?(1)b|c))", "(?(VERSION>=99)(?1)|b)", "(?(R1)a|b)")
  do
    testRepaired(
      "captures that references without a node in the IR refer to",
      s"^(aa|aaa)*$reference$$",
      s"^(?:(?:aa)*(aa|aaa))?$reference$$",
      Dialect.PCRE(),
      captures = Some(Seq(0))
    )

  // It does not match a digit in the place of the delimiter.
  testRepaired(
    "a repair that differs",
    "^(\\d+).(\\d+)$",
    "^(\\d++).(\\d+)$",
    Dialect.Java(),
    differentOn("000", (0, 3), (0, 1), (2, 3))
  )
  // It does not match only spaces.
  testRepaired(
    "a repair that differs",
    "^; *([^;/]+) Build$",
    "^; *+([^;/]+) Build$",
    Dialect.Java(),
    differentOn(";  Build", (0, 8), (1, 2))
  )

  test("RepairSearch#run:a repair that changes the capture"):
    // `^(\w\s?)+\d$` matches the same strings, but the capture has only the last character of a word.
    assertEquals(search("^(\\w+\\s?)+\\d$", Dialect.Java()), Result.NotFound)

  testRepaired(
    "a repair that changes a capture not kept",
    "^(\\w+\\s?)+\\d$",
    "^(\\w\\s?)+\\d$",
    Dialect.Java(),
    captures = Some(Seq(0))
  )

  test("RepairSearch#run:a repair that is still vulnerable"):
    // Without `+`, it would be safe, but the match and the capture would have only the last line terminator.
    assertEquals(
      search("((\\r\\n|\\r|\\n)+) *$"),
      Result.Repaired(
        Repair.Pattern.parse("((\\r\\n|\\r(?!\\n)|\\n)+) *$", "", Dialect.JavaScript()),
        Seq(0, 1, 2),
        AttackComplexity.Polynomial(2, false),
        ComparisonKind.Same
      )
    )

  test("RepairSearch#run:empty iterations"):
    assertEquals(search("^(\\s*)*$"), repaired("^(\\s*)?$"))

  test("RepairSearch#run:possessive emulation"):
    assertEquals(search("^([a-z]+\\s?)+$"), repaired("^([a-z]+(?![a-z])\\s?)+$"))

  test("RepairSearch#run:not found"):
    assertEquals(search("^[^*]*(?:\\*(?!/)[^*]*)*@[^*]*(?:\\*(?!/)[^*]*)*$"), Result.NotFound)

  test("RepairSearch#run:two edits"):
    // Neither restricting the starts nor reading one character in the capture makes it better alone.
    assertEquals(
      search("; (SAMSUNG-)([A-Za-z0-9\\-]+).* Build/", Dialect.Java(), captures = Some(Seq.empty)),
      repaired(
        "; (SAMSUNG-)([A-Za-z0-9\\-])(?:(?!; SAMSUNG-[A-Za-z0-9\\-]).)* Build/",
        Dialect.Java(),
        captures = Some(Seq.empty)
      )
    )

  testRepaired(
    "the automaton checker",
    "^(a|a)*$",
    "^(a)*$",
    params = Parameters(checker = Checker.Automaton)
  )

  test("RepairSearch#run:two attacks"):
    // The edit of `(c+)d?c+` leaves the attack on `a*a*`, but the one on the original pattern is gone.
    assertEquals(
      search("^(?:(c+)d?c+|a*a*)$", Dialect.Java(), params = Parameters(checker = Checker.Fuzz)),
      repaired("^(?:(c+)(?:dc+|c)|a*)$", Dialect.Java())
    )

  test("RepairSearch#run:vulnerabilities that only the check of the result finds"):
    // The scoring runs generations of one string, which find some edits safe that the check does not.
    val params = Parameters(checker = Checker.Fuzz, maxInitialGenerationSize = 4, maxGenerationSize = 4)
    val logs = mutable.Buffer.empty[String]
    val logger = new Context.Logger:
      def apply(log: String): Unit = logs += log
    assertEquals(
      search("^(a+)*x(b+)*y(c*c*)$", Dialect.Java(), params = params)(using Context(logger = Some(logger))),
      repaired("^(a+)?x(b++)*y(c*)$", Dialect.Java())
    )
    val steps = logs.filter(log => log.startsWith("repair: round") || log == "repair: check of the result")
    assert(clue(steps.dropWhile(_ != "repair: check of the result")).exists(_.startsWith("repair: round")))

  test("RepairSearch#run:starts of searches after alternatives"):
    assertEquals(
      search("(?:MSIE|XBMC).*\\b(Xbox)\\b", Dialect.Java(), captures = Some(Seq.empty)),
      repaired("(?:MSIE|XBMC)(?:(?!MSIE|XBMC).)*\\b(Xbox)\\b", Dialect.Java(), captures = Some(Seq.empty))
    )

  // The automaton checker finds the next two constant, but `ReDoS.check` with the auto checker finds them vulnerable.
  testRepaired("large bounded repetitions", "^(a|a){50}$", "^(a){50}$")
  testRepaired("large bounded repetitions", "^(\\w+\\s?){1,50}$", "^(\\w+(?!\\w)\\s?){1,50}$")
  // A nested repetition is one repetition.
  testRepaired("large bounded repetitions", "^(?:a+){2,40}$", "^a{2,}$")
  // The look-ahead DFA of the original is too large for the characteristic samples, but not for the comparison.
  testRepaired(
    "large bounded repetitions",
    "^(?:(b+)+$|[a!]{0,5000})",
    "^(?:(b+)$|[a!]{0,5000})",
    Dialect.Java()
  )
  // The automata of them are too large for the characteristic samples and the comparison. The attack limit also limits
  // the time to count the steps of the repetitions, which is long by default.
  for q <- Seq("{1000000000}", "{0,1000000000}", "{1000000000,}") do
    testRepaired(
      "large bounded repetitions",
      s"^(?:(b+)+$$|[a!]$q)",
      s"^(?:(b+)$$|[a!]$q)",
      Dialect.Java(),
      ComparisonKind.Unknown,
      params = Parameters(exponentialAttackLimit = 1_000_000)
    )

  test("RepairSearch#run:look-behinds"):
    assertEquals(search("(?<=x)a+b?a+$", Dialect.Java()), repaired("(?<=x)a+(?:ba+|a)$", Dialect.Java()))

  testRepaired(
    "look-aheads in alternatives and optional parts",
    "^(?=ab)\\w\\wc+d?c+$|^z$",
    "^(?=ab)\\w\\wc+(?:dc+|c)$|^z$"
  )
  testRepaired(
    "look-aheads in alternatives and optional parts",
    "^(?:(?=ab)\\w\\wc+d?c+)?$",
    "^(?:(?=ab)\\w\\wc+(?:dc+|c))?$"
  )

  // The automaton checker expands a back-reference to a group of a finite language, so the comparison is exact.
  test("RepairSearch#run:back-references: safe"):
    assertEquals(search("^(a|a)\\1*$"), Result.Safe)

  testRepaired("back-references", "^(?:a|a)*(x)\\1$", "^a*(x)\\1$")
  // Without the expansion, the automaton checker gives up on them, and the fuzz checker bounds them from above and
  // fuzzes when the bound is not linear, as `ReDoS.check` does.
  testRepaired(
    "back-references not expanded",
    "^(?:a|a)*(x)\\1$",
    "^a*(x)\\1$",
    comparison = ComparisonKind.Unknown,
    params = Parameters(maxBackReferenceStrings = 0)
  )
  // The second round makes the back-references safe, though the comparison does not support them.
  testRepaired(
    "back-references not expanded",
    "^(?:a|a)*(x)\\1*\\1*$",
    "^a*(x)\\1?\\1*$",
    comparison = ComparisonKind.Unknown,
    params = Parameters(maxBackReferenceStrings = 0)
  )

  testRepaired("conditionals", "^(a)?(?(1)(?:b|b)*|c)$", "^(a)?(?(1)b*|c)$", Dialect.PCRE())
  testRepaired("conditionals", "^(a)?(?(1)c|(?:b|b)*)$", "^(a)?(?(1)c|b*)$", Dialect.PCRE())
  testRepaired("conditionals", "^(?(?=a)(?:a|a)*|b)$", "^(?(?=a)a*|b)$", Dialect.PCRE())
  testRepaired(
    "conditionals",
    "^(x)?(?(1)z|(?=ab)\\w\\w(c+)d?c+)$",
    "^(x)?(?(1)z|(?=ab)\\w\\w(c+)(?:dc+|c))$",
    Dialect.PCRE()
  )
  // The comparison does not support the conditionals on captures of Perl.
  testRepaired(
    "conditionals",
    "^(x)?(?(1)(?=ab)\\w\\w(c+)d?c+|z)$",
    "^(x)?(?(1)(?=ab)\\w\\w(c+)(?:dc+|c)|z)$",
    Dialect.Perl(),
    ComparisonKind.Unknown
  )

  test("RepairSearch#run:conditionals: a capture before the tested one"):
    // It stays, though it is not kept.
    search("^([a-z]+\\s?)*(;)?(?(2)x|y)$", Dialect.PCRE(), captures = Some(Seq(2))) match
      case Result.Repaired(_, indices, _, comparison) =>
        assertEquals((indices, comparison), (Seq(2), ComparisonKind.Same))
      case result => fail(result.toString)

  testRepaired(
    "repetitions up to the first of the items after them",
    "^.*Mobile.*AspiegelBot$",
    "^(?:(?!Mobile).)*Mobile.*AspiegelBot$"
  )
  testRepaired(
    "repetitions up to the first of the items after them",
    "^(?:\\w+\\s)*foo\\s(?:\\w+\\s)*bar$",
    "^(?:(?!foo\\s)\\w+\\s)*foo\\s(?:\\w+\\s)*bar$"
  )
  // The repetition reads its minimum first, so the domain may start with `.` as before.
  testRepaired(
    "repetitions up to the first of the items after them",
    "^\\S+@[a-zA-Z0-9._-]+\\.[a-zA-Z0-9._-]+$",
    "^\\S+@[a-zA-Z0-9._-][\\-0-9A-Z_a-z]*\\.[a-zA-Z0-9._-]+$",
    Dialect.Java()
  )

  testRepaired(
    "optional atoms read by the next iteration",
    "^(?:.*(?:\\r\\n?|\\n))*?x$",
    "^(?:.*(?:\\r|\\n))*?x$"
  )
  testRepaired(
    "optional atoms read by the next iteration",
    "(^[^\\S\\r\\n]*)---(?:\\r\\n?|\\n)(?:.*(?:\\r\\n?|\\n))*?[^\\S\\r\\n]*\\.\\.\\.$",
    "(^[^\\S\\r\\n]*)---(?:\\r\\n?|\\n)(?:.*(?:\\r|\\n))*?[^\\S\\r\\n]*\\.\\.\\.$"
  )

  testRepaired(
    "many exponential repetitions",
    "^P(?!$)(?:(\\d+)+Y)?(?:(\\d+)+M)?(?:(\\d+)+D)?(?:T(?!$)(?:(\\d+)+H)?(?:(\\d+)+M)?(?:(\\d+)+S)?)?$",
    "^P(?!$)(?:(\\d+)Y)?(?:(\\d+)M)?(?:(\\d+)D)?(?:T(?!$)(?:(\\d+)H)?(?:(\\d+)M)?(?:(\\d+)S)?)?$"
  )

  test("RepairSearch#run:a safe edit before an exponential one"):
    // Removing `*` after `\s` lowers the number of the exponential vulnerabilities, but the possessive one is safe.
    val source = "^([-/:,#%.'\"\\s!\\w]|\\w-\\w|'[\\s\\w]+'\\s*|\"[\\s\\w]+\"|\\([\\d,%\\.\\s]+\\))*$"
    assertEquals(
      search(source, Dialect.Java()),
      repaired("^([-/:,#%.'\"\\s!\\w]|\\w-\\w|'[\\s\\w]+'\\s*|\"[\\s\\w]+\"|\\([\\d,%\\.\\s]+\\))*+$", Dialect.Java())
    )

  // A search succeeds at the start of any input, but a full match backtracks to reach the end.
  test("RepairSearch#run:usages: match"):
    assertEquals(search("(a|a)*", Dialect.Java()), Result.Safe)

  test("RepairSearch#run:usages: full match"):
    val fullMatch = Dialect.Java(Dialect.Java.Usage.FullMatch)
    assertEquals(search("(a|a)*", fullMatch), repaired("(a)*", fullMatch))

  test("RepairSearch#run:usages: match loop"):
    val matchLoop = Dialect.JavaScript(Dialect.JavaScript.Usage.MatchLoop)
    assertEquals(search("^(a|a)*$", matchLoop), repaired("^(a)*$", matchLoop))

  /** Returns the context whose time runs out at the log message starting with `message`, as a slow step there would
    * make it.
    */
  def outOfTimeAt(message: String, timeout: FiniteDuration = 5.seconds): Context =
    var ctx: Context = null
    val logger = new Context.Logger:
      def apply(log: String): Unit = if log.startsWith(message) then while !ctx.isInterrupted() do ()
    ctx = Context(timeout, logger = Some(logger))
    ctx

  test("RepairSearch#run:timeouts: the first round"):
    intercept[TimeoutException](search("^(a|a)*$")(using outOfTimeAt("repair: round 0")))

  test("RepairSearch#run:timeouts: the edits after another in the first round"):
    intercept[TimeoutException]:
      search("^\\D+\\[\\]$", Dialect.Ruby())(using outOfTimeAt("repair: edits after"))

  test("RepairSearch#run:timeouts: the second round"):
    // The result is of the first one, which is still vulnerable and not compared.
    val timedOut = outOfTimeAt("repair: round 1")
    val result = search("^(\\s*x\\s*)*(a+)+$", captures = Some(Seq(0, 2)))(using timedOut)
    assert(timedOut.isInterrupted())
    result match
      case Result.Repaired(pattern, indices, complexity, comparison) =>
        assertEquals(
          (pattern.source, indices, complexity.isInstanceOf[AttackComplexity.Safe], comparison),
          ("^(\\s*x\\s*)*(a+)$", Seq(0, 2), false, ComparisonKind.Unknown)
        )
      case result => fail(s"not repaired: $result")

  test("RepairSearch#run:timeouts: the check of the result"):
    // The complexity is the score of the edit, which the fuzz checker gives.
    val timedOut = outOfTimeAt("repair: check of the result")
    val params = Parameters(exponentialAttackLimit = 1_000_000)
    assertEquals(
      search("^(?:(b+)+$|[a!]{1000000000})", Dialect.Java(), params = params)(using timedOut),
      repaired("^(?:(b+)$|[a!]{1000000000})", Dialect.Java(), ComparisonKind.Unknown)
    )
    assert(timedOut.isInterrupted())

  test("RepairSearch#run:timeouts: the comparison"):
    val timedOut = outOfTimeAt("repair: comparison")
    assertEquals(
      search("^(\\d+).(\\d+)$", Dialect.Java())(using timedOut),
      repaired("^(\\d++).(\\d+)$", Dialect.Java(), ComparisonKind.Unknown)
    )
    assert(timedOut.isInterrupted())

  test("RepairSearch#run:timeouts: the matches on the counterexample"):
    val expected = repaired("^\\{\\s*([^\\s;]+(?:\\s+[^\\s;]+)*)\\s*\\}$", comparison = ComparisonKind.Unknown)
    val timedOut = outOfTimeAt("repair: matches on the counterexample")
    assertEquals(search("^\\{\\s*([^;]+?)\\s*\\}$")(using timedOut), expected)
    assert(timedOut.isInterrupted())

  test("RepairSearch.matchesOf"):
    val ir = Repair.Pattern.parse("^(?:(a)|(b))*$", "", Dialect.JavaScript()).ir
    val input = UString.from("ab".map(_.toInt))
    def options(limit: Int): Interpreter.Options =
      Interpreter.Options(limit = limit, accelerationHitRatio = Parameters.DefaultAccelerationHitRatio)
    assertEquals(
      RepairSearch.matchesOf(ir, Seq(0, 1, 2), input, options(Int.MaxValue)),
      Seq(Seq(Some((0, 2)), None, Some((1, 2))))
    )
    val other = UString.from("c".map(_.toInt))
    assertEquals(RepairSearch.matchesOf(ir, Seq(0), other, options(Int.MaxValue)), Seq.empty)
    interceptMessage[UnsupportedException]("match with too many steps"):
      RepairSearch.matchesOf(ir, Seq(0), input, options(1))
    val repeated = Repair.Pattern.parse("(a)|b", "g", Dialect.JavaScript()).ir
    assertEquals(
      RepairSearch.matchesOf(repeated, Seq(0, 1), input, options(Int.MaxValue)),
      Seq(Seq(Some((0, 1)), Some((0, 1))), Seq(Some((1, 2)), None))
    )
    assertEquals(RepairSearch.matchesOf(repeated, Seq.empty, input, options(Int.MaxValue)), Seq(Seq.empty))

  test("RepairSearch.differenceOn"):
    val input = UString.from("a".map(_.toInt))
    val (first, second) = (Seq(Some((0, 1))), Seq(Some((1, 1))))
    assertEquals(
      RepairSearch.differenceOn(input, Seq(first), Seq.empty),
      ComparisonKind.Different(Rx.Counterexample(input, Some(first), None))
    )
    assertEquals(
      RepairSearch.differenceOn(input, Seq(first), Seq(first, second)),
      ComparisonKind.Different(Rx.Counterexample(input, None, Some(second)))
    )
    assertEquals(RepairSearch.differenceOn(input, Seq(first), Seq(first)), ComparisonKind.Unknown)
    assertEquals(RepairSearch.differenceOn(input, Seq.empty, Seq.empty), ComparisonKind.Unknown)

  test("RepairSearch#run:unsupported"):
    interceptMessage[UnsupportedException]("the checker cannot check the pattern"):
      search("^(a|a)*(?R)?$", Dialect.PCRE())

  test("RepairSearch#run:deep groups"):
    // Unrolling the repetition nests the groups deeper than the parser supports, so another edit repairs it.
    val deep = "^" + "(?:" * 149 + "(?:\\w+\\s?)*" + ")" * 149 + "$"
    assert(clue(search(deep)).isInstanceOf[Result.Repaired])
