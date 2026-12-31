package codes.quine.labs.recheck.cli

import java.io.ByteArrayInputStream
import java.io.ByteArrayOutputStream
import java.io.InputStream
import java.io.InputStreamReader
import java.nio.charset.StandardCharsets
import java.util.concurrent.Semaphore
import java.util.concurrent.TimeUnit
import scala.concurrent.duration.Duration
import scala.concurrent.duration.SECONDS

import io.circe.parser.parse

import codes.quine.labs.recheck.ReDoS
import codes.quine.labs.recheck.codec.encodeDiagnostics
import codes.quine.labs.recheck.codec.encodeRx
import codes.quine.labs.recheck.parameters.Checker
import codes.quine.labs.recheck.parameters.Parameters
import codes.quine.labs.recheck.repair.Keep
import codes.quine.labs.resyntax.dialect.Dialect
import codes.quine.labs.resyntax.dialect.PerlSource

class MainSuite extends munit.FunSuite:
  private class ExitException(val status: Int) extends SecurityException

  def runMain(
      args: Seq[String],
      newIn: InputStream = InputStream.nullInputStream(),
      newOut: ByteArrayOutputStream = new ByteArrayOutputStream()
  ): (String, String, Int) =
    val newErr = new ByteArrayOutputStream()

    val main = new Main:
      override def exit(exitCode: Int): Unit = throw new ExitException(exitCode)

    // The input is read as UTF-8 like `Main.main`.
    val newInReader = new InputStreamReader(newIn, StandardCharsets.UTF_8)
    val status =
      try
        Console.withIn(newInReader)(Console.withOut(newOut)(Console.withErr(newErr)(main.run(args.toArray))))
        0
      catch case ex: ExitException => ex.status
    (newOut.toString(StandardCharsets.UTF_8), newErr.toString(StandardCharsets.UTF_8), status)

  test("Main.command"):
    assert(clue(Main.command.parse(Seq.empty)).isLeft)
    assertEquals(
      Main.command.parse(Seq("/foo/")),
      Right(Main.CheckAction(InputPattern("foo", ""), Parameters(), json = false))
    )
    assertEquals(
      Main.command.parse(
        Seq("/foo/", "--dialect=perl", "--no-perl-utf8", "--perl-source=string")
      ),
      Right(
        Main.CheckAction(
          InputPattern("foo", ""),
          Parameters(dialect = Dialect.Perl(false, PerlSource.String)),
          json = false
        )
      )
    )
    assertEquals(
      Main.command.parse(Seq("/foo/", "--dialect=python", "--python-type=bytes")),
      Right(
        Main.CheckAction(
          InputPattern("foo", ""),
          Parameters(dialect = Dialect.Python(Dialect.Python.Type.Bytes)),
          json = false
        )
      )
    )
    assertEquals(
      Main.command.parse(Seq("/foo/", "--dialect=python-regex", "--python-regex-type=bytes")),
      Right(
        Main.CheckAction(
          InputPattern("foo", ""),
          Parameters(dialect = Dialect.PythonRegex(Dialect.Python.Type.Bytes)),
          json = false
        )
      )
    )
    assertEquals(
      Main.command.parse(Seq("/foo/", "--dialect=ruby", "--ruby-encoding=ASCII-8BIT")),
      Right(
        Main.CheckAction(
          InputPattern("foo", ""),
          Parameters(dialect = Dialect.Ruby(Dialect.Ruby.Encoding.ASCII8Bit)),
          json = false
        )
      )
    )
    assertEquals(
      Main.command.parse(Seq("/foo/", "--dialect=icu")),
      Right(Main.CheckAction(InputPattern("foo", ""), Parameters(dialect = Dialect.ICU()), json = false))
    )
    for (args, dialect) <- Seq(
        Seq("--usage=match-loop") -> Dialect.JavaScript(Dialect.JavaScript.Usage.MatchLoop),
        Seq("--dialect=dotnet", "--usage=match-loop") -> Dialect.DotNet(Dialect.DotNet.Usage.MatchLoop),
        Seq("--dialect=pcre", "--usage=match-loop") -> Dialect.PCRE(Dialect.PCRE.Usage.MatchLoop),
        Seq("--dialect=pcre", "--usage=auto") -> Dialect.PCRE(Dialect.PCRE.Usage.Auto),
        Seq("--dialect=perl", "--usage=match") -> Dialect.Perl(usage = Dialect.Perl.Usage.Match),
        Seq("--dialect=java", "--usage=contiguous-match-loop") -> Dialect.Java(Dialect.Java.Usage.ContiguousMatchLoop),
        Seq("--dialect=java", "--usage=full-match") -> Dialect.Java(Dialect.Java.Usage.FullMatch),
        Seq("--dialect=python", "--python-type=bytes", "--usage=prefix-match") ->
          Dialect.Python(Dialect.Python.Type.Bytes, Dialect.Python.Usage.PrefixMatch),
        Seq("--dialect=python-regex", "--usage=full-match") ->
          Dialect.PythonRegex(usage = Dialect.Python.Usage.FullMatch),
        Seq("--dialect=ruby", "--usage=prefix-match") ->
          Dialect.Ruby(usage = Dialect.Ruby.Usage.PrefixMatch),
        Seq("--dialect=icu", "--usage=prefix-match") -> Dialect.ICU(Dialect.ICU.Usage.PrefixMatch),
        Seq("--dialect=boost-regex", "--boost-regex-type=u32regex", "--usage=full-match") ->
          Dialect.BoostRegex(Dialect.BoostRegex.Type.U32Regex, Dialect.BoostRegex.Usage.FullMatch)
      )
    do
      assertEquals(
        Main.command.parse("/foo/" +: args),
        Right(Main.CheckAction(InputPattern("foo", ""), Parameters(dialect = dialect), json = false))
      )
    assertEquals(
      Main.command.parse(Seq("/foo/", "--dialect=boost-regex", "--boost-regex-type=u32regex")),
      Right(
        Main.CheckAction(
          InputPattern("foo", ""),
          Parameters(dialect = Dialect.BoostRegex(Dialect.BoostRegex.Type.U32Regex)),
          json = false
        )
      )
    )
    assertEquals(
      Main.command.parse(Seq("/foo/", "--dialect=python")),
      Right(
        Main.CheckAction(InputPattern("foo", ""), Parameters(dialect = Dialect.Python()), json = false)
      )
    )
    for (args, message) <- Seq(
        Seq("--python-type=str") -> "--python-type is not an option of javascript",
        Seq("--dialect=perl", "--ruby-encoding=UTF-8") -> "--ruby-encoding is not an option of perl",
        Seq("--dialect=python", "--perl-source=string") -> "--perl-source is not an option of python",
        Seq("--dialect=ruby", "--no-perl-utf8") -> "--no-perl-utf8 is not an option of ruby",
        Seq("--dialect=ruby", "--ruby-encoding=str") -> "unknown value of --ruby-encoding: str",
        Seq("--dialect=python", "--python-type=bytez") -> "unknown value of --python-type: bytez",
        Seq("--dialect=python", "--python-regex-type=str") -> "--python-regex-type is not an option of python",
        Seq("--dialect=ruby", "--usage=full-match") -> "unknown value of --usage for ruby: full-match",
        Seq("--dialect=java", "--usage=search") -> "unknown value of --usage for java: search",
        Seq("--usage=prefix-match") -> "unknown value of --usage for javascript: prefix-match",
        Seq("--dialect=perl", "--usage=full-match") -> "unknown value of --usage for perl: full-match",
        Seq("--runtime-attack-command=rb:ruby") -> "unknown key of --runtime-attack-command: rb",
        Seq("--runtime-attack-command=ruby") -> "invalid value of --runtime-attack-command: ruby"
      )
    do
      val result = Main.command.parse("/foo/" +: args)
      assert(clue(result).left.exists(_.errors == List(message)))
    // The option is given once for each dialect, and the command line may have `:`.
    assertEquals(
      Main.command.parse(
        Seq(
          "/foo/",
          "--runtime-attack-command=ruby:env A=b:c ruby",
          "--runtime-attack-command=python-regex:venv/python"
        )
      ),
      Right(
        Main.CheckAction(
          InputPattern("foo", ""),
          Parameters(runtimeAttackCommand = Map("ruby" -> "env A=b:c ruby", "python-regex" -> "venv/python")),
          json = false
        )
      )
    )
    assertEquals(
      Main.command.parse(Seq("/foo/", "--runtime-attack", "--runtime-attack-timeout=Inf")),
      Right(
        Main.CheckAction(
          InputPattern("foo", ""),
          Parameters(runtimeAttack = true, runtimeAttackTimeout = Duration.Inf),
          json = false
        )
      )
    )
    assertEquals(
      Main.command.parse(Seq("/foo/", "--max-refuted-attacks=3")),
      Right(Main.CheckAction(InputPattern("foo", ""), Parameters(maxRefutedAttacks = 3), json = false))
    )
    assertEquals(
      Main.command.parse(Seq("/foo/", "--max-degree=2", "--timeout=1s")),
      Right(
        Main.CheckAction(
          InputPattern("foo", ""),
          Parameters(maxDegree = 2, timeout = Duration(1, SECONDS)),
          json = false
        )
      )
    )
    assertEquals(
      Main.command.parse(Seq("--json", "/foo/")),
      Right(Main.CheckAction(InputPattern("foo", ""), Parameters(), json = true))
    )
    assertEquals(
      Main.command.parse(Seq("repair", "/a/")),
      Right(Main.RepairAction(InputPattern("a", ""), Parameters(), Keep.All, false))
    )
    assertEquals(
      Main.command.parse(Seq("repair", "--keep=match", "--json", "/a/")),
      Right(Main.RepairAction(InputPattern("a", ""), Parameters(), Keep.Match, true))
    )
    for (value, keep) <- Seq("all" -> Keep.All, "named" -> Keep.Named, "match-range" -> Keep.MatchRange) do
      assertEquals(
        Main.command.parse(Seq("repair", s"--keep=$value", "/a/")),
        Right(Main.RepairAction(InputPattern("a", ""), Parameters(), keep, false))
      )
    assertEquals(
      Main.command.parse(Seq("repair", "--keep=1, year", "/a/")),
      Right(Main.RepairAction(InputPattern("a", ""), Parameters(), Keep.Captures(Seq(1, "year")), false))
    )
    assertEquals(Main.command.parse(Seq("agent", "--thread-size=2")), Right(Main.BatchAction(2)))
    assertEquals(Main.command.parse(Seq("agent")), Right(Main.BatchAction(sys.runtime.availableProcessors())))

  test("Main#run"):
    assertEquals(
      runMain(Seq.empty),
      (
        "",
        "Missing expected command (agent or repair), or positional argument!\n\n" + Main.command.showHelp + "\n",
        2
      )
    )
    assertEquals(runMain(Seq("/foo/"))._3, 0)
    for
      args <- Seq(Seq("/foo/"), Seq("--json", "/foo/"), Seq("repair", "/foo/"))
      option <- Seq("--verbose", "-v")
    do
      val (out, err, status) = runMain(args :+ option)
      assertEquals((out, "", status), runMain(args))
      assert(clue(err).startsWith("["))
    assertEquals(
      runMain(Seq("/foo/", "--dialect=perl", "--perl-source=string"))._1.linesIterator.slice(1, 3).toSeq,
      Seq("Dialect   : perl (utf8: true, source: string)", "Usage     : match")
    )
    assertEquals(runMain(Seq("/(a|a)*$/"))._3, 1)
    assertEquals(runMain(Seq("agent")), ("", "", 0))

    // The agent reads/writes UTF-8 regardless of the platform's default charset.
    // See #1910.
    val request =
      s"""{"jsonrpc":"${RPC.JsonRPCVersion}","id":1,"method":"check","params":{"source":"“[^”]*”","flags":"u","params":{"checker":"automaton"}}}"""
    // The input is closed after the response is written.
    // Otherwise, the check would be canceled on closing the input before it finishes.
    val responded = new Semaphore(0)
    val agentIn = new ByteArrayInputStream(s"$request\n".getBytes(StandardCharsets.UTF_8)):
      override def read(bytes: Array[Byte], offset: Int, length: Int): Int =
        if available() == 0 then responded.tryAcquire(30, TimeUnit.SECONDS)
        super.read(bytes, offset, length)
    val agentOut = new ByteArrayOutputStream:
      override def flush(): Unit = responded.release()
    val (out, err, status) = runMain(Seq("agent"), agentIn, agentOut)
    assertEquals(err, "")
    assertEquals(status, 0)
    assert(clue(out).contains(""""source":"“[^”]*”""""))
    assert(clue(out).contains(""""status":"vulnerable""""))
    assert(clue(out).contains(""""summary":"2nd degree polynomial""""))

  test("Main#run: --json"):
    val params = Parameters(checker = Checker.Automaton)
    val (out, err, status) = runMain(Seq("--json", "--checker=automaton", "/(a|a)*$/"))
    assertEquals((err, status), ("", 1))
    assertEquals(parse(out), Right(encodeDiagnostics(ReDoS.check("(a|a)*$", "", params))))
    assert(clue(runMain(Seq("--json", "/\ud800/"))._1).contains(""""source":[55296]"""))

  test("Main#run: repair"):
    val (out, err, status) = runMain(Seq("repair", "/^(a+)+$/"))
    assertEquals((err, status), ("", 0))
    assertEquals(out, ReDoS.repair("^(a+)+$", "").toString + "\n")
    val (json, _, _) = runMain(Seq("repair", "--json", "--keep=match", "/^(a+)+$/"))
    assertEquals(parse(json), Right(encodeRx(ReDoS.repair("^(a+)+$", "", keep = Keep.Match))))
    assertEquals(runMain(Seq("repair", "/(/"))._3, 1)
