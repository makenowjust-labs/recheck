package codes.quine.labs.recheck.cli

import java.io.ByteArrayInputStream
import java.io.ByteArrayOutputStream
import java.io.InputStream
import java.io.InputStreamReader
import java.io.SequenceInputStream
import java.nio.charset.StandardCharsets
import java.nio.file.Files
import java.util.concurrent.Semaphore
import java.util.concurrent.TimeUnit
import scala.concurrent.duration.Duration
import scala.concurrent.duration.FiniteDuration
import scala.concurrent.duration.MILLISECONDS
import scala.concurrent.duration.SECONDS

import io.circe.Json
import io.circe.parser.parse
import io.circe.syntax.*

import codes.quine.labs.recheck.ReDoS
import codes.quine.labs.recheck.codec.encodeDiagnostics
import codes.quine.labs.recheck.diagnostics.AttackPattern
import codes.quine.labs.recheck.diagnostics.RuntimeAttack
import codes.quine.labs.recheck.diagnostics.RuntimeAttackResult
import codes.quine.labs.recheck.parameters.Checker
import codes.quine.labs.recheck.parameters.Parameters
import codes.quine.labs.resyntax.charset.UnitMode
import codes.quine.labs.resyntax.dialect.Dialect
import codes.quine.labs.resyntax.dialect.PerlSource

class MainSuite extends munit.FunSuite:
  private class ExitException(val status: Int) extends SecurityException

  /** Runs the command with the arguments, where `runtimeAttack` gives the result of a matching instead of the runtime.
    */
  def runMain(
      args: Seq[String],
      newIn: InputStream = InputStream.nullInputStream(),
      newOut: ByteArrayOutputStream = new ByteArrayOutputStream(),
      runtimeAttack: () => Option[RuntimeAttackResult] = () => None
  ): (String, String, Int) =
    val newErr = new ByteArrayOutputStream()

    val main = new Main:
      override def exit(exitCode: Int): Unit = throw new ExitException(exitCode)

      override def runRuntimeAttack(params: Parameters)(
          source: String,
          dialect: Dialect,
          mode: UnitMode,
          string: AttackPattern,
          timeout: FiniteDuration
      ): Option[RuntimeAttack] = runtimeAttack().map(RuntimeAttack("fake 1.0", timeout, _))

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
        Seq("--usage=match") -> "--usage is not an option of javascript",
        Seq("--dialect=perl", "--usage=match") -> "--usage is not an option of perl",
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
      Main.command.parse(Seq("generate-runtime-attack-script", "-")),
      Right(Main.GenerateRuntimeAttackScriptAction("-"))
    )
    assert(clue(Main.command.parse(Seq("generate-runtime-attack-script"))).isLeft)
    assertEquals(
      Main.command.parse(Seq("calibrate-runtime-attack")),
      Right(Main.CalibrateRuntimeAttackAction(Parameters(), 0.02, Duration(30, SECONDS)))
    )
    assertEquals(
      Main.command.parse(Seq("calibrate-runtime-attack", "--dialect=ruby", "--ratio=0.1", "--time=10s")),
      Right(Main.CalibrateRuntimeAttackAction(Parameters(dialect = Dialect.Ruby()), 0.1, Duration(10, SECONDS)))
    )
    assert(clue(Main.command.parse(Seq("calibrate-runtime-attack", "--ratio=0"))).isLeft)
    assert(clue(Main.command.parse(Seq("calibrate-runtime-attack", "--time=0s"))).isLeft)
    assert(clue(Main.command.parse(Seq("calibrate-runtime-attack", "--time=Inf"))).isLeft)
    assertEquals(Main.command.parse(Seq("agent", "--thread-size=2")), Right(Main.BatchAction(2)))
    assertEquals(Main.command.parse(Seq("agent")), Right(Main.BatchAction(sys.runtime.availableProcessors())))

  test("Main#run"):
    assertEquals(
      runMain(Seq.empty),
      (
        "",
        "Missing expected command (agent or calibrate-runtime-attack or generate-runtime-attack-script), or positional argument!\n\n" + Main.command.showHelp + "\n",
        2
      )
    )
    assertEquals(runMain(Seq("/foo/"))._3, 0)
    assertEquals(runMain(Seq("/foo/", "--enable-log"))._1.linesIterator.size, 9)
    assertEquals(
      runMain(Seq("/foo/", "--dialect=perl", "--perl-source=string"))._1.linesIterator.toSeq(1),
      "Dialect   : perl (utf8: true, source: string)"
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
    val agentIn = new SequenceInputStream(
      new ByteArrayInputStream(s"$request\n".getBytes(StandardCharsets.UTF_8)),
      new InputStream:
        def read(): Int =
          responded.tryAcquire(30, TimeUnit.SECONDS)
          -1
    )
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

  test("Main#run: calibrate-runtime-attack"):
    // A matching takes a while, so that the runs in the time are not too many.
    val finish = () =>
      Thread.sleep(5)
      Some(RuntimeAttackResult.Finish(Duration(200, MILLISECONDS)))
    val (out, err, status) = runMain(Seq("calibrate-runtime-attack", "--time=100ms"), runtimeAttack = finish)
    assertEquals((err, status), ("", 0))
    val lines = out.linesIterator.toSeq
    assertEquals(lines.take(3), Seq("Dialect: javascript", "Runtime: fake 1.0", "References:"))
    // The numbers of the runs of the references depend on the clock.
    assertEquals(
      lines.takeRight(6),
      Seq(
        "Attack time           : 6000 ms (estimated for 54773 repeats from the median of the references, 200 ms)",
        "Runtime attack timeout: 120 ms (0.02 of the attack time)",
        "",
        "Run the check with these options to enable the runtime-attack verification:",
        "",
        "  recheck --runtime-attack-timeout=120ms <pattern>"
      )
    )

    // It fails when no reference is measured, or when the runtime does not run.
    val short = () => Some(RuntimeAttackResult.Finish(Duration(1, MILLISECONDS)))
    val (shortOut, _, shortStatus) = runMain(Seq("calibrate-runtime-attack", "--time=1ms"), runtimeAttack = short)
    assertEquals(
      shortOut.linesIterator.toSeq.last,
      "Runtime attack timeout: none (no reference is measured on this runtime)"
    )
    assertEquals(shortStatus, 1)
    assertEquals(
      runMain(Seq("calibrate-runtime-attack")),
      ("", "The runtime of javascript cannot run the references\n", 1)
    )

  test("Main#run: generate-runtime-attack-script"):
    // The input is the output of `--json`.
    def diagnostics(args: String*): Json =
      val (out, err, _) = runMain(Seq("--json", "--checker=automaton") ++ args)
      assertEquals(err, "")
      parse(out).fold(throw _, identity)

    def file(json: String): String =
      val path = Files.createTempFile("recheck diagnostics ", ".json")
      Files.writeString(path, json)
      path.toFile.deleteOnExit()
      path.toString

    def generate(json: String): (String, String, Int) = runMain(Seq("generate-runtime-attack-script", file(json)))

    val js = diagnostics("/^(a|a)*$/")
    val (out, err, status) = generate(js.noSpaces)
    assertEquals((err, status), ("", 0))
    assert(clue(out).startsWith("// Run: node runtime-attack.cjs\nconst "))
    assert(clue(out).contains("const input = 'a'.repeat("))
    // `-` reads the standard input as UTF-8.
    val stdin = new ByteArrayInputStream(diagnostics("/^(é|é)*$/u").noSpaces.getBytes(StandardCharsets.UTF_8))
    val (utf8, _, _) = runMain(Seq("generate-runtime-attack-script", "-"), stdin)
    assert(clue(utf8).contains("const re = new RegExp('^(é|é)*$', 'u');"))

    // The dialect with its settings comes from the `dialect` field.
    val (python, _, _) = generate(diagnostics("--dialect=python", "--python-type=bytes", "/^(a|a)*$/").noSpaces)
    assert(clue(python).startsWith("# Run: python3 -I runtime-attack.py\n"))
    assert(clue(python).contains("string = b'a' * "))
    val (java, _, _) = generate(diagnostics("--dialect=java", "/^(a|a)*$/").noSpaces)
    assert(clue(java).startsWith("// Run: java --source 17 runtime-attack.java\n"))
    val (javaFull, _, _) = generate(diagnostics("--dialect=java", "--usage=full-match", "/(a|a)*/").noSpaces)
    assert(clue(javaFull).contains("String[] lines = \"full-match\\n"))
    val perlArgs = Seq("--dialect=perl", "--perl-source=string", "--no-perl-utf8", "/^(a|a)*$x/")
    val (perl, _, _) = generate(diagnostics(perlArgs*).noSpaces)
    assert(clue(perl).startsWith("# Run: perl runtime-attack.pl\n"))
    assert(clue(perl).contains("my $pattern = \"^(a|a)*\\$x\"; utf8::downgrade($pattern, 1);"))
    assert(clue(perl).contains("utf8::downgrade($input, 1);"))

    assertEquals(generate("{"), ("", "Invalid JSON: exhausted input\n", 1))
    assertEquals(generate(diagnostics("/foo/").noSpaces), ("", "The diagnostics are not vulnerable: safe\n", 1))
    assertEquals(
      generate(js.mapObject(_.remove("attack")).noSpaces),
      ("", "Invalid diagnostics: DecodingFailure at .attack: Missing required field\n", 1)
    )
    assertEquals(
      generate(js.mapObject(_.remove("unitMode")).noSpaces),
      ("", "Invalid diagnostics: DecodingFailure at .unitMode: Missing required field\n", 1)
    )
    assertEquals(
      generate(js.mapObject(_.add("dialect", "cobol".asJson)).noSpaces),
      ("", "Invalid diagnostics: DecodingFailure at .dialect: Unknown dialect: cobol\n", 1)
    )
    assertEquals(
      generate(js.mapObject(_.add("dialect", Json.obj("name" := "ruby", "encoding" := "bytes"))).noSpaces),
      ("", "Invalid diagnostics: DecodingFailure at .dialect: Unknown encoding of ruby: bytes\n", 1)
    )
    assertEquals(
      generate(js.mapObject(_.remove("dialect")).noSpaces),
      ("", "Invalid diagnostics: DecodingFailure at .dialect: Missing required field\n", 1)
    )
    val perlLiteral = js.mapObject(_.add("source", "^(a|a)*$x".asJson).add("dialect", "perl".asJson))
    assertEquals(
      generate(perlLiteral.noSpaces),
      ("", "The pattern cannot be a Perl regex literal, which would interpolate a variable or run code\n", 1)
    )
    val missing = runMain(Seq("generate-runtime-attack-script", "no such file.json"))
    assertEquals(missing, ("", "No such file: no such file.json\n", 1))
    val directory = runMain(Seq("generate-runtime-attack-script", "."))
    assertEquals(directory, ("", "Cannot read .: Is a directory\n", 1))
