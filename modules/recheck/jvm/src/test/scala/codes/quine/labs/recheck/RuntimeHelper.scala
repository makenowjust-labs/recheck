package codes.quine.labs.recheck

import java.nio.file.Files
import java.nio.file.Path
import java.nio.file.Paths
import scala.collection.concurrent.TrieMap
import scala.concurrent.duration.*
import scala.sys.process.Process
import scala.sys.process.ProcessLogger

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.exception.TimeoutException
import codes.quine.labs.recheck.exec.ExecResult
import codes.quine.labs.recheck.exec.Executor

/** RuntimeHelper provides the helpers of the tests running the runtimes in `PATH`. */
trait RuntimeHelper:
  self: munit.FunSuite =>

  /** Returns the path of the program in `PATH`, or `None` if it is not there. */
  def which(program: String): Option[Path] =
    sys.env
      .getOrElse("PATH", "")
      .split(java.io.File.pathSeparatorChar)
      .iterator
      .filter(_.nonEmpty)
      .map(Paths.get(_, program))
      .find(Files.isExecutable)

  /** Returns the command lines of the shell printing the versions of the runtime by the names of the tools. */
  private def versionCommands(runtime: String): Seq[(String, String)] =
    def macroCommand(compiler: Option[String], header: String, name: String): String =
      s"printf '#include <$header>\\n$name\\n' | ${compiler.getOrElse("c++")} -E -P -x c++ - | tail -n 1"

    runtime match
      case "node"         => Seq("node" -> "node --version")
      case "python3"      => Seq("python" -> "python3 --version")
      case "python-regex" =>
        versionCommands("python3") :+ ("regex" -> "python3 -I -c 'import regex; print(regex.__version__)'")
      case "ruby"   => Seq("ruby" -> "ruby --version")
      case "java"   => Seq("java" -> "java --version")
      case "dotnet" => Seq("dotnet" -> "dotnet --version")
      case "perl"   => Seq("perl" -> "perl -e 'printf \"%vd\", $^V'")
      case "php"    => Seq("http:php" -> "php -r 'echo PHP_VERSION;'", "http:pcre2" -> "php -r 'echo PCRE_VERSION;'")
      case "icu"    => Seq("http:icu4c" -> macroCommand(icuCommand, "unicode/uversion.h", "U_ICU_VERSION"))
      case "boost-regex" =>
        Seq(
          "http:boost-config" -> macroCommand(boostRegexCommand, "boost/version.hpp", "BOOST_LIB_VERSION"),
          "http:icu4c" -> macroCommand(boostRegexCommand, "unicode/uversion.h", "U_ICU_VERSION")
        )

  /** Asserts that the runtime is available in the version pinned for the tests. */
  def assertAvailable(runtime: String)(using munit.Location): Unit =
    for (tool, command) <- versionCommands(runtime) do
      val (pinned, path) = RuntimeVersions.values(tool)
      val output = RuntimeHelper.output(command)
      if RuntimeHelper.version(output.out) != RuntimeHelper.version(pinned) then
        fail(
          s"""|The version of `$tool` is not $pinned, which `$path` pins. `$command` printed:
              |${(output.out + output.err).trim}
              |Run `mise install` and `mise run python-requirements`, stop the sbt server with `sbt shutdown`, and run
              |the tests with `mise exec -- sbt ...`.""".stripMargin
        )

  /** Defines a test, which fails without running the body when the runtime is not available in the pinned version. */
  def runtimeTest(name: String, runtime: String)(body: => Unit)(using munit.Location): Unit =
    test(name):
      assertAvailable(runtime)
      body

  /** Creates a new directory having the file, and returns the file's path. */
  def createFile(prefix: String, name: String, content: String): Path =
    val dir = Files.createTempDirectory(prefix)
    val path = dir.resolve(name)
    Files.writeString(path, content)
    path.toFile.deleteOnExit()
    dir.toFile.deleteOnExit()
    path

  /** Runs the input on the runtime of the executor, or on the command line replacing it, and returns the standard
    * output.
    */
  def run(executor: Executor, input: String = "", command: Option[String] = None)(using munit.Location): String =
    given Context = Context(timeout = RuntimeHelper.RunTimeout)
    val result =
      try executor.exec(input, "", None, RuntimeHelper.CompileTimeout, command)
      catch
        case _: TimeoutException =>
          fail(s"`${executor.commandLine(command)}` did not finish in ${RuntimeHelper.RunTimeout}\n$input")
    result match
      case ExecResult.Exit(0, out, _) => out
      case result                     => fail(s"`${executor.commandLine(command)}` failed: $result\n$input")

  /** Runs the input on the runtime of the executor, or on the command line replacing it, and returns the lines of the
    * output marked by `case:`.
    */
  def cases(executor: Executor, input: String = "", command: Option[String] = None)(using munit.Location): Seq[String] =
    run(executor, input, command).linesIterator.collect { case s"case:$line" => line }.toSeq

  /** The command line of ICU's compiler, which mise sets as `RECHECK_TEST_ICU` with the paths of the ICU that it
    * installs.
    */
  def icuCommand: Option[String] = sys.env.get("RECHECK_TEST_ICU")

  /** The command line of Boost.Regex's compiler, which mise sets as `RECHECK_TEST_BOOST_REGEX` with the paths of the
    * Boost.Regex and the ICU that it installs.
    */
  def boostRegexCommand: Option[String] = sys.env.get("RECHECK_TEST_BOOST_REGEX")

private object RuntimeHelper:

  /** The timeout of a run of a runtime, which does not count the compilation. */
  val RunTimeout: FiniteDuration = 30.seconds

  /** The timeout of the compilation of a program. */
  val CompileTimeout: FiniteDuration = 60.seconds

  /** Output is the standard output and the standard error of a command line. */
  final case class Output(out: String, err: String)

  /** The outputs of the command lines printing the versions, which run once in this process. */
  private val outputs = TrieMap.empty[String, Output]

  /** Returns the output of the command line of the shell. */
  def output(command: String): Output =
    outputs.getOrElseUpdate(
      command, {
        val out = new StringBuilder
        val err = new StringBuilder
        Process(Seq("/bin/sh", "-c", command)).!(
          ProcessLogger(line => out ++= line ++= "\n", line => err ++= line ++= "\n")
        )
        Output(out.result(), err.result())
      }
    )

  /** Returns the first three numbers of the first version in the string, as the runtimes and mise differ in the rest
    * (e.g. `27.0.1.0.2` of Java for `temurin-27.0.1`, and `5.44.0` of Perl for `5.44.0.1`).
    */
  def version(s: String): Option[Seq[String]] =
    """\d+(?:[._]\d+)*""".r.findFirstIn(s).map(_.split("[._]").toSeq.padTo(3, "0").take(3))
