package codes.quine.labs.recheck.verification

import java.nio.file.Path
import scala.concurrent.Await
import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.Future
import scala.concurrent.duration.*

import codes.quine.labs.recheck.ReDoS
import codes.quine.labs.recheck.RuntimeHelper
import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.diagnostics.AttackPattern
import codes.quine.labs.recheck.diagnostics.RuntimeAttack
import codes.quine.labs.recheck.diagnostics.RuntimeAttackResult
import codes.quine.labs.recheck.exception.TimeoutException
import codes.quine.labs.recheck.exception.UnexpectedException
import codes.quine.labs.recheck.exec.PythonExecutor
import codes.quine.labs.resyntax.charset.UString
import codes.quine.labs.resyntax.charset.UnitMode
import codes.quine.labs.resyntax.dialect.Dialect
import codes.quine.labs.resyntax.dialect.PerlSource
import codes.quine.labs.resyntax.dialect.UsageKind
import codes.quine.labs.resyntax.ir.build.IRBuildResult

class RuntimeAttackExecutorRuntimeSuite extends munit.FunSuite with RuntimeHelper:

  override val munitTimeout: Duration = 60.seconds

  /** A default context. */
  given ctx: Context = Context()

  /** Returns the attack string `s.repeat(n) + t`. */
  def attack(s: String, n: Int, t: String): AttackPattern =
    AttackPattern(Seq((UString.empty, UnitMode.CodePoint.decode(s), 0)), UnitMode.CodePoint.decode(t), n)

  def execute(
      source: String,
      flags: String,
      dialect: Dialect,
      attack: AttackPattern,
      timeout: Duration = 1.second,
      command: Option[String] = None
  ): RuntimeAttack =
    val IRBuildResult(ir, usage) = ReDoS.parse(source, flags, dialect)
    val runtimeAttack = RuntimeAttackExecutor.execute(
      source,
      flags,
      dialect,
      ir.unitMode,
      usage,
      attack,
      runtimeAttackCommand = command.map(dialect.name -> _).toMap,
      runtimeAttackCompileTimeout = Duration.Inf,
      runtimeAttackTimeout = timeout
    )
    runtimeAttack.fold(fail(_), identity)

  /** Creates a shell script in a new directory with a space in its name. */
  def script(name: String, body: String): Path =
    val file = createFile("recheck runtime ", name, s"#!/bin/sh\n$body\n")
    file.toFile.setExecutable(true)
    file

  def assertFinish(r: RuntimeAttack)(using munit.Location): Unit =
    assert(clue(r).result.isInstanceOf[RuntimeAttackResult.Finish])
    assert(!r.isConfirmed)

  /** The attack string `'cb' + 'a'.repeat(31) + '\0'`, on which a search of `b(a|a)*$` takes exponential time from `b`,
    * but a prefix match fails at `c`.
    */
  val prefixed: AttackPattern =
    AttackPattern(Seq((UnitMode.CodePoint.decode("cb"), UnitMode.CodePoint.decode("a"), 0)), UString(0), 31)

  /** Checks that a search of the prefixed pattern times out, and a prefix match of it finishes. */
  def assertPrefixMatch(source: String, search: Dialect, prefixMatch: Dialect, command: Option[String] = None)(using
      munit.Location
  ): Unit =
    assertEquals(execute(source, "", search, prefixed, command = command).result, RuntimeAttackResult.Timeout)
    assertFinish(execute(source, "", prefixMatch, prefixed, command = command))

  /** Checks that a search of the pattern finishes on `'a'.repeat(31) + '\0'`, and a full match of it times out. */
  def assertFullMatch(source: String, search: Dialect, fullMatch: Dialect, command: Option[String] = None)(using
      munit.Location
  ): Unit =
    assertFinish(execute(source, "", search, attack("a", 31, "\u0000"), command = command))
    assertEquals(
      execute(source, "", fullMatch, attack("a", 31, "\u0000"), command = command).result,
      RuntimeAttackResult.Timeout
    )

  /** Checks that a search of `a*b|a` finishes on a long string of `a`, and the loops, which try `a*b` from each `a`,
    * time out.
    */
  def assertMatchLoops(search: Dialect, command: Option[String] = None)(loops: Dialect*)(using
      munit.Location
  ): Unit =
    val string = attack("a", 200_000, "")
    assertFinish(execute("a*b|a", "", search, string, command = command))
    for loop <- loops do
      assertEquals(
        execute("a*b|a", "", loop, string, command = command).result,
        RuntimeAttackResult.Timeout,
        s"$loop"
      )

  runtimeTest("JavaScript", "node"):
    val r = execute("^(a|a)*$", "", Dialect.JavaScript(), attack("a", 31, "\u0000"))
    assertEquals(r.result, RuntimeAttackResult.Timeout)
    assert(clue(r.runtime).startsWith("node v"))
    assertFinish(execute("^(a|a)*$", "", Dialect.JavaScript(), attack("a", 3, "\u0000")))
    // V8 overflows its backtracking stack even on a linear matching.
    val overflow = execute("^(?:a|b)*$", "", Dialect.JavaScript(), attack("a", 10_000_000, "!"), 10.seconds)
    assertEquals(overflow.result, RuntimeAttackResult.EngineError("Maximum call stack size exceeded"))
    assert(!overflow.isConfirmed)

  runtimeTest("JavaScript: the usages", "node"):
    assertMatchLoops(Dialect.JavaScript())(Dialect.JavaScript(Dialect.JavaScript.Usage.MatchLoop))

  runtimeTest("Python", "python3"):
    // Python doubles its time for each `a`.
    val r = execute("^(a|a)*$", "", Dialect.Python(), attack("a", 31, "\u0000"))
    assertEquals(r.result, RuntimeAttackResult.Timeout)
    assert(clue(r.runtime).startsWith("python 3."))
    assertEquals(
      execute("^(?:é|é)*$", "", Dialect.Python(Dialect.Python.Type.Bytes), attack("é", 31, "\u0000")).result,
      RuntimeAttackResult.Timeout
    )
    assertFinish(execute("^(?:é|é)*$", "", Dialect.Python(Dialect.Python.Type.Bytes), attack("é", 3, "\u0000")))

  runtimeTest("Python: the C locale", "python3"):
    // `re.L` has no non-ASCII word byte in a UTF-8 locale, so it needs a Latin-1 locale to differ from the C locale.
    val command = Some("env LC_ALL=en_US.ISO8859-1 python3")
    val probe = run(PythonExecutor, "import re; print(re.match(rb'\\w', b'\\xe9', re.L))", command)
    assert(probe.trim != "None", "no en_US.ISO8859-1 locale")
    val bytes = Dialect.Python(Dialect.Python.Type.Bytes)
    assertFinish(execute("^(\\w|\\w)*$", "L", bytes, attack("é", 31, "\u0000"), command = command))
    val unicode = execute("^(\\w|\\w)*$", "", Dialect.Python(), attack("é", 31, "\u0000"), command = command)
    assertEquals(unicode.result, RuntimeAttackResult.Timeout)

  runtimeTest("Python: the usages", "python3"):
    assertPrefixMatch("b(a|a)*$", Dialect.Python(), Dialect.Python(usage = Dialect.Python.Usage.PrefixMatch))
    assertFullMatch("(a|a)*", Dialect.Python(), Dialect.Python(usage = Dialect.Python.Usage.FullMatch))
    assertMatchLoops(Dialect.Python())(
      Dialect.Python(usage = Dialect.Python.Usage.MatchLoop),
      Dialect.Python(usage = Dialect.Python.Usage.ContiguousMatchLoop)
    )

  // Checked with Python's regex package.
  runtimeTest("python-regex", "python-regex"):
    val r = execute("^(a|a)*$", "", Dialect.PythonRegex(), attack("a", 31, "\u0000"))
    assertEquals(r.result, RuntimeAttackResult.Timeout)
    assert(clue(r.runtime).startsWith("python-regex "))
    // The guard of regex makes `(a+)+` fast, which refutes the attack.
    assertFinish(execute("^(a+)+$", "", Dialect.PythonRegex(), attack("a", 31, "\u0000")))
    val bytes = Dialect.PythonRegex(Dialect.Python.Type.Bytes)
    assertEquals(
      execute("^(?:é|é)*$", "", bytes, attack("é", 31, "\u0000")).result,
      RuntimeAttackResult.Timeout
    )

  runtimeTest("python-regex: the usages", "python-regex"):
    val prefixMatch = Dialect.PythonRegex(usage = Dialect.Python.Usage.PrefixMatch)
    assertPrefixMatch("b(a|a)*$", Dialect.PythonRegex(), prefixMatch)
    assertFullMatch("(a|a)*", Dialect.PythonRegex(), Dialect.PythonRegex(usage = Dialect.Python.Usage.FullMatch))
    assertMatchLoops(Dialect.PythonRegex())(
      Dialect.PythonRegex(usage = Dialect.Python.Usage.MatchLoop),
      Dialect.PythonRegex(usage = Dialect.Python.Usage.ContiguousMatchLoop)
    )

  runtimeTest("python-regex: a Python without the package", "python3"):
    // `-S` leaves out the site packages, and the program tells why the import fails on the standard error.
    val command = Some("python3 -S")
    val ex =
      intercept[UnexpectedException](execute("a", "", Dialect.PythonRegex(), attack("a", 3, ""), command = command))
    assert(clue(ex.getMessage).startsWith("The `regex` package is not available for "))

  runtimeTest("Ruby", "ruby"):
    // Ruby's memoization makes it fast.
    val r = execute("^(a|a)*$", "", Dialect.Ruby(), attack("a", 31, "\u0000"))
    assertFinish(r)
    assert(clue(r.runtime).startsWith("ruby "))
    assertFinish(execute("^(?:é|é)*$", "n", Dialect.Ruby(), attack("Ã©", 31, "\u0000")))

  runtimeTest("Ruby: the usages", "ruby"):
    // A back-reference turns off Ruby's memoization.
    assertPrefixMatch("b(a|a)*\\1$", Dialect.Ruby(), Dialect.Ruby(usage = Dialect.Ruby.Usage.PrefixMatch))
    assertMatchLoops(Dialect.Ruby())(
      Dialect.Ruby(usage = Dialect.Ruby.Usage.MatchLoop),
      Dialect.Ruby(usage = Dialect.Ruby.Usage.ContiguousMatchLoop)
    )

  runtimeTest("Ruby: the program in UTF-8", "ruby"):
    // The C locale would read a non-ASCII character of the program as an invalid US-ASCII byte.
    val command = Some("env LC_ALL=C ruby")
    assertFinish(execute("^(?:é|é)*$", "", Dialect.Ruby(), attack("é", 3, "\u0000"), command = command))

  // This JVM matches the attack string without the command.
  for (name, command) <- Seq("Java" -> Some("java"), "Java on this JVM" -> None) do
    runtimeTest(name, "java"):
      val r = execute("^(a|a)*$", "", Dialect.Java(), attack("a", 31, "\u0000"), command = command)
      assertFinish(r)
      assert(clue(r.runtime).startsWith("java "))
      // `java.util.regex` recurses on each iteration of a group, which is not an effective attack.
      val overflow = execute("^(?:a|b)*$", "", Dialect.Java(), attack("a", 100000, "!"), command = command)
      assertEquals(overflow.result, RuntimeAttackResult.EngineError("StackOverflowError"))
      assert(!overflow.isConfirmed)
      // The data of the program keeps a character out of the BMP.
      val astral =
        AttackPattern(Seq((UString.empty, UnitMode.CodePoint.decode("😀"), 0)), UnitMode.CodePoint.decode("!"), 3)
      assertFinish(execute("^(?:😀)*!$", "", Dialect.Java(), astral, command = command))

    runtimeTest(s"$name: the usages", "java"):
      // Java's greedy loops remember the failed positions, which a bounded repetition does not.
      assertPrefixMatch("b(a|a){0,100}$", Dialect.Java(), Dialect.Java(Dialect.Java.Usage.PrefixMatch), command)
      assertFullMatch("(a|a){0,100}", Dialect.Java(), Dialect.Java(Dialect.Java.Usage.FullMatch), command)
      assertMatchLoops(Dialect.Java(), command)(
        Dialect.Java(Dialect.Java.Usage.MatchLoop),
        Dialect.Java(Dialect.Java.Usage.ContiguousMatchLoop)
      )

  runtimeTest(".NET", "dotnet"):
    // The first run builds the program, which takes some seconds.
    val r = execute("^(a|a)*$", "", Dialect.DotNet(), attack("a", 31, "\u0000"))
    assertFinish(r)
    assert(clue(r.runtime).startsWith(".NET "))
    // The runs share the program, which the first run builds.
    val rs = (1 to 4).map(_ => Future(execute("^(a|a)*$", "i", Dialect.DotNet(), attack("A", 3, "\u0000"), 10.seconds)))
    Await.result(Future.sequence(rs), 60.seconds).foreach(assertFinish)

  runtimeTest(".NET: the usages", "dotnet"):
    assertMatchLoops(Dialect.DotNet())(Dialect.DotNet(Dialect.DotNet.Usage.MatchLoop))

  runtimeTest(".NET: the invariant culture", "dotnet"):
    // The Turkish culture matches `i` with `İ` and `I` with `ı` under `IgnoreCase`.
    val command = Some("env LC_ALL=tr_TR.UTF-8 dotnet")
    def executeTurkish(c: String): RuntimeAttack =
      execute("^[ia]*[ib]*[ic]*$", "i", Dialect.DotNet(), attack(c, 2000, "!"), command = command)

    assertFinish(executeTurkish("İ"))
    assertEquals(executeTurkish("I").result, RuntimeAttackResult.Timeout)

  runtimeTest("Perl", "perl"):
    val r = execute("^(a|a)*$", "", Dialect.Perl(), attack("é", 31, "\u0000"))
    assertFinish(r)
    assert(clue(r.runtime).startsWith("perl 5."))
    // A string pattern may contain `$`, which a regex literal would interpolate.
    val perlString = Dialect.Perl(source = PerlSource.String)
    assertFinish(execute("^(?:a|a)*$x", "", perlString, attack("a", 31, "")))

  runtimeTest("Perl: the usages", "perl"):
    assertMatchLoops(Dialect.Perl())(Dialect.Perl(usage = Dialect.Perl.Usage.MatchLoop))

  runtimeTest("Perl: the C locale", "perl"):
    // Perl takes the locale of the environment, whose `\w` under `l` matches `é` in a UTF-8 locale.
    val command = Some("env LC_ALL=en_US.UTF-8 perl")
    assertFinish(execute("^\\w*\\w*\\w*$", "l", Dialect.Perl(), attack("é", 3000, "\u0000"), command = command))
    val unicode = execute("^\\w*\\w*\\w*$", "u", Dialect.Perl(), attack("é", 3000, "\u0000"), command = command)
    assertEquals(unicode.result, RuntimeAttackResult.Timeout)

  runtimeTest("PCRE", "php"):
    // PHP's default `pcre.backtrack_limit` stops the match.
    val r = execute("^(?:é|é)*$", "", Dialect.PCRE(), attack("Ã©", 31, "\u0000"))
    assertEquals(r.result, RuntimeAttackResult.EngineLimit("Backtrack limit exhausted"))
    assert(r.isConfirmed)
    assert(clue(r.runtime).startsWith("php "))
    assertEquals(
      execute("^(?:é|é)*$", "u", Dialect.PCRE(), attack("é", 31, "\u0000")).result,
      RuntimeAttackResult.EngineLimit("Backtrack limit exhausted")
    )
    assertFinish(execute("^(?:é|é)*$", "u", Dialect.PCRE(), attack("é", 3, "\u0000")))

  runtimeTest("PCRE: the usages", "php"):
    assertMatchLoops(Dialect.PCRE())(Dialect.PCRE(Dialect.PCRE.Usage.MatchLoop))

  // Checked with ICU, which has no time limit and a backtrack stack of 8,000,000 bytes by default.
  runtimeTest("ICU", "icu"):
    val r = execute("^(a|a)*$", "", Dialect.ICU(), attack("a", 31, "\u0000"), command = icuCommand)
    assertEquals(r.result, RuntimeAttackResult.Timeout)
    assert(clue(r.runtime).matches("icu [0-9.]+ \\(Unicode [0-9.]+\\)"))
    assertFinish(execute("^(a|a)*$", "", Dialect.ICU(), attack("a", 3, "\u0000"), command = icuCommand))
    // ICU's full case folding makes `ß` and `ss` ambiguous.
    val folding = execute("^(?:ss|ß)*$", "i", Dialect.ICU(), attack("ß", 31, "!"), command = icuCommand)
    assertEquals(folding.result, RuntimeAttackResult.Timeout)
    // The backtrack stack overflows even on a linear matching.
    val overflow = execute("^(?:a|b)*$", "", Dialect.ICU(), attack("a", 1_000_000, "!"), 10.seconds, icuCommand)
    assertEquals(overflow.result, RuntimeAttackResult.EngineError("U_REGEX_STACK_OVERFLOW"))

  runtimeTest("ICU: the usages", "icu"):
    assertPrefixMatch("b(a|a)*$", Dialect.ICU(), Dialect.ICU(Dialect.ICU.Usage.PrefixMatch), icuCommand)
    assertFullMatch("(a|a)*", Dialect.ICU(), Dialect.ICU(Dialect.ICU.Usage.FullMatch), icuCommand)
    assertMatchLoops(Dialect.ICU(), icuCommand)(
      Dialect.ICU(Dialect.ICU.Usage.MatchLoop),
      Dialect.ICU(Dialect.ICU.Usage.ContiguousMatchLoop)
    )

  runtimeTest("ICU: the command of the runtime", "icu"):
    // A failed compiler, which runs first for its version, tells its output.
    val command = Some("sh -c 'echo no ICU >&2; exit 1'")
    val ex = intercept[UnexpectedException](execute("a", "", Dialect.ICU(), attack("a", 3, ""), command = command))
    assertEquals(ex.getMessage, "cannot run `sh -c 'echo no ICU >&2; exit 1' --version`:\nno ICU")
    // A pattern that ICU rejects, though recheck accepts it, exits with the error.
    val invalid =
      intercept[UnexpectedException](execute("[&-c]", "", Dialect.ICU(), attack("a", 3, ""), command = icuCommand))
    assertEquals(invalid.getMessage, "U_REGEX_INVALID_RANGE at 4")

  // Checked with Boost.Regex, whose complexity limit stops most attacks of short patterns within a second.
  runtimeTest("Boost.Regex", "boost-regex"):
    val r = execute("^(a|a)*$", "", Dialect.BoostRegex(), attack("a", 31, "\u0000"), command = boostRegexCommand)
    assert(clue(r.result).isInstanceOf[RuntimeAttackResult.EngineLimit])
    assert(r.isConfirmed)
    assert(clue(r.runtime).matches("boost-regex [0-9.]+"))
    assertFinish(execute("^(a|a)*$", "", Dialect.BoostRegex(), attack("a", 3, "\u0000"), command = boostRegexCommand))
    // `p` (`match_posix`) tries every path for the longest match.
    val posix = execute("(a|a)*", "p", Dialect.BoostRegex(), attack("a", 31, "\u0000"), command = boostRegexCommand)
    assert(clue(posix.result).isInstanceOf[RuntimeAttackResult.EngineLimit])
    assertFinish(execute("(a|a)*", "", Dialect.BoostRegex(), attack("a", 31, "\u0000"), command = boostRegexCommand))
    // `E` (`match_not_null`) and `I` (`match_not_initial_null`) reject the empty match at the start.
    for flags <- Seq("E", "I") do
      val notNull =
        execute("(?:|(?:a|a)*c)", flags, Dialect.BoostRegex(), attack("a", 31, ""), command = boostRegexCommand)
      assert(clue(notNull.result).isInstanceOf[RuntimeAttackResult.EngineLimit])
    // `Z` (`match_not_dot_null`) makes `.` fail at NUL, which `\x00` alone matches.
    val nulls = attack("\u0000", 31, "!")
    val dotNull = execute("^(?:.|\\x00)*b", "", Dialect.BoostRegex(), nulls, command = boostRegexCommand)
    assert(clue(dotNull.result).isInstanceOf[RuntimeAttackResult.EngineLimit])
    assertFinish(execute("^(?:.|\\x00)*b", "Z", Dialect.BoostRegex(), nulls, command = boostRegexCommand))
    // `L` (`match_single_line`) makes `^` match only at the start, even with `(?m)`.
    val lines = attack("\n", 1000, "")
    val multiline = execute("(?m)^(?:\\n|x)*b", "", Dialect.BoostRegex(), lines, command = boostRegexCommand)
    assert(clue(multiline.result).isInstanceOf[RuntimeAttackResult.EngineLimit])
    assertFinish(execute("(?m)^(?:\\n|x)*b", "L", Dialect.BoostRegex(), lines, command = boostRegexCommand))
    // The limit grows with the length of the pattern, so a long one makes a polynomial attack slow.
    val long = s"^a*a*${"(?:z)?" * 50}$$"
    val slow = execute(long, "", Dialect.BoostRegex(), attack("a", 100_000, "b"), command = boostRegexCommand)
    assertEquals(slow.result, RuntimeAttackResult.Timeout)
    // The backtracking stack overflows even on a linear matching.
    val overflow = execute("^(a)*$", "", Dialect.BoostRegex(), attack("a", 100_000, ""), command = boostRegexCommand)
    assertEquals(
      overflow.result,
      RuntimeAttackResult.EngineError("Ran out of stack space trying to match the regular expression.")
    )
    // `u32regex` has the classes of ICU, where `\w` has `é`.
    val u32 = Dialect.BoostRegex(Dialect.BoostRegex.Type.U32Regex)
    val unicode = execute("^(\\w|\u00e9)*$", "", u32, attack("\u00e9", 31, "!"), command = boostRegexCommand)
    assert(clue(unicode.result).isInstanceOf[RuntimeAttackResult.EngineLimit])
    assert(clue(unicode.runtime).matches("boost-regex [0-9.]+ \\(ICU [0-9.]+\\)"))

  // Checked with Boost.Regex, whose complexity limit stops a search of `b(a|a)*$` and a full match of `(a|a)*`.
  for tpe <- Dialect.BoostRegex.Type.values do
    runtimeTest(s"Boost.Regex: the usages of ${tpe.name}", "boost-regex"):
      def executeUsage(source: String, usage: Dialect.BoostRegex.Usage, attack: AttackPattern): RuntimeAttack =
        execute(source, "", Dialect.BoostRegex(tpe, usage), attack, command = boostRegexCommand)

      val search = executeUsage("b(a|a)*$", Dialect.BoostRegex.Usage.Match, prefixed)
      assert(clue(search.result).isInstanceOf[RuntimeAttackResult.EngineLimit])
      assertFinish(executeUsage("b(a|a)*$", Dialect.BoostRegex.Usage.PrefixMatch, prefixed))
      assertFinish(executeUsage("(a|a)*", Dialect.BoostRegex.Usage.Match, attack("a", 31, "\u0000")))
      val full = executeUsage("(a|a)*", Dialect.BoostRegex.Usage.FullMatch, attack("a", 31, "\u0000"))
      assert(clue(full.result).isInstanceOf[RuntimeAttackResult.EngineLimit])
      assertMatchLoops(Dialect.BoostRegex(tpe), boostRegexCommand)(
        Dialect.BoostRegex(tpe, Dialect.BoostRegex.Usage.MatchLoop),
        Dialect.BoostRegex(tpe, Dialect.BoostRegex.Usage.ContiguousMatchLoop)
      )

  runtimeTest("Boost.Regex: the command of the runtime", "boost-regex"):
    // A failed compiler, which runs first for its version, tells its output.
    val command = Some("sh -c 'echo no Boost >&2; exit 1'")
    val ex =
      intercept[UnexpectedException](execute("a", "", Dialect.BoostRegex(), attack("a", 3, ""), command = command))
    assertEquals(ex.getMessage, "cannot run `sh -c 'echo no Boost >&2; exit 1' --version`:\nno Boost")

  runtimeTest("Ruby: the command of the runtime", "ruby"):
    // The wrapper's runtime line comes first, and it shows the arguments.
    val ruby = script("my ruby", s"echo recheck:runtime wrapped \"$$@\"; exec '${which("ruby").get}' \"$$@\"")
    val command = Some(s"'$ruby' --yjit")
    val r = execute("^(a|a)*$", "", Dialect.Ruby(), attack("a", 3, "\u0000"), command = command)
    assertEquals(r.runtime, "wrapped --yjit --disable-gems -")
    assertFinish(r)

  test("Java: a fake runtime"):
    // A fake runtime prints its version, creates the class file of a compilation, and reads the data of the program on
    // a run.
    val java = script(
      "fake java",
      """|if [ "$1" = -version ]; then echo fake 1.0; exit 0; fi
         |if [ "$1" = -m ]; then mkdir "$6"; touch "$6/RecheckRuntimeAttack.class"; exit 0; fi
         |cat > /dev/null
         |test -d "$2" || exit 2
         |echo "recheck:runtime fake $1 $3"
         |echo recheck:start
         |echo recheck:engine-error StackOverflowError""".stripMargin
    )
    val r = execute("a", "", Dialect.Java(), attack("a", 3, ""), command = Some(s"\"$java\""))
    assertEquals(
      r,
      RuntimeAttack("fake -cp RecheckRuntimeAttack", 1.second, RuntimeAttackResult.EngineError("StackOverflowError"))
    )
    // A run exiting without a message tells the command line.
    val exit =
      "sh -c 'case \"$1\" in -version) echo 1.0 ;; -m) mkdir \"$6\"; touch \"$6/RecheckRuntimeAttack.class\" ;; " +
        "*) exit 3 ;; esac' sh"
    interceptMessage[UnexpectedException](
      s"`$exit -m jdk.compiler/com.sun.tools.javac.Main --release 17 -d RecheckRuntimeAttack RecheckRuntimeAttack.java && " +
        s"$exit -cp RecheckRuntimeAttack RecheckRuntimeAttack` exited with 3"
    ):
      execute("a", "", Dialect.Java(), attack("a", 3, ""), command = Some(exit))

  test("RuntimeAttackExecutor.execute: a timeout that is not positive"):
    val finishing = Some("sh -c 'echo recheck:runtime fake; echo recheck:start; echo recheck:time 0' sh")
    for timeout <- Seq(Duration.Zero, Duration.MinusInf) do
      val r = execute("a", "", Dialect.JavaScript(), attack("a", 3, ""), timeout, finishing)
      assertEquals(r, RuntimeAttack("fake", Duration.Zero, RuntimeAttackResult.Timeout))
      intercept[UnexpectedException]:
        execute("a", "", Dialect.JavaScript(), attack("a", 3, ""), timeout, Some("recheck-missing-command"))

  runtimeTest("RuntimeAttackExecutor.execute: the deadline of the context", "node"):
    given Context = Context(timeout = 50.millis)
    val exponential = attack("a", 31, "\u0000")
    intercept[TimeoutException]:
      RuntimeAttackExecutor.execute(
        "^(a|a)*$",
        "",
        Dialect.JavaScript(),
        UnitMode.UTF16,
        UsageKind.Match,
        exponential,
        runtimeAttackCommand = Map.empty,
        runtimeAttackCompileTimeout = Duration.Inf,
        runtimeAttackTimeout = 10.seconds
      )
