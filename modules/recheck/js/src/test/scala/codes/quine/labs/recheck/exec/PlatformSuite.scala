package codes.quine.labs.recheck.exec

import scala.collection.mutable
import scala.concurrent.duration.*
import scala.scalajs.js

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.exception.UnexpectedException

class PlatformSuite extends munit.FunSuite:

  given ctx: Context = Context()

  /** A runner having any command with a replacement, which records the calls and returns the results. */
  final class FakeRunner(result: Runner.Result, loadError: String | Null = null) extends Runner:

    val calls: mutable.Buffer[String] = mutable.Buffer.empty

    def isAvailable(command: String, replacement: js.UndefOr[String]): Boolean = replacement.isDefined

    def load(command: String, replacement: js.UndefOr[String], timeout: js.UndefOr[Double]): String | Null =
      calls += s"load $command $replacement $timeout"
      loadError

    def run(
        command: String,
        args: js.Array[String],
        replacement: js.UndefOr[String],
        input: String,
        marker: String,
        limit: js.UndefOr[Double],
        timeout: js.UndefOr[Double]
    ): Runner.Result =
      calls += s"run $command ${args.mkString(",")} $replacement $input $marker ${limit.isDefined} $timeout"
      result

  def result(exitCode: Int | Null, stdout: String, stderr: String): Runner.Result =
    new Runner.Result:
      val code: Int | Null = exitCode
      val out: String = stdout
      val err: String = stderr

  test("Platform.isAvailable"):
    assert(!Platform.isAvailable("ruby", Some("ruby.wasm")))
    Platform.withRunner(new FakeRunner(result(0, "", ""))):
      assert(Platform.isAvailable("ruby", Some("ruby.wasm")))
      assert(!Platform.isAvailable("ruby", None))
    assert(!Platform.isAvailable("ruby", Some("ruby.wasm")))

  test("Platform.canCompile"):
    Platform.withRunner(new FakeRunner(result(0, "", ""))):
      assert(RubyExecutor.isAvailable(Some("ruby.wasm")))
      assert(!JavaExecutor(SourceFile("Main.java", "")).isAvailable(Some("java.wasm")))

  test("Platform.load"):
    def load(runner: Runner, timeout: Duration): Unit =
      Platform.withRunner(runner):
        Platform.load("ruby", Some("ruby.wasm"), timeout)

    val runner = new FakeRunner(result(0, "", ""))
    load(runner, 1.minute)
    load(runner, Duration.Inf)
    assertEquals(runner.calls.toSeq, Seq("load ruby ruby.wasm 60000", "load ruby ruby.wasm undefined"))

    interceptMessage[UnexpectedException]("cannot load ruby.wasm: timed out"):
      load(new FakeRunner(result(0, "", ""), "cannot load ruby.wasm: timed out"), 1.minute)

  test("Platform.run"):
    def run(runner: Runner, timeout: Option[FiniteDuration])(using Context): ExecResult =
      Platform.withRunner(runner):
        Platform.run("ruby", Seq("--disable-gems", "-"), Some("ruby.wasm"), Map.empty, "input", "start", timeout)

    val exit = new FakeRunner(result(1, "out\n", "err\n"))
    assertEquals(run(exit, Some(100.millis)), ExecResult.Exit(1, "out\n", "err\n"))
    assertEquals(exit.calls.toSeq, Seq("run ruby --disable-gems,- ruby.wasm input start false 100"))

    assertEquals(run(new FakeRunner(result(null, "out\n", "")), None), ExecResult.Timeout("out\n"))

    val limited = new FakeRunner(result(0, "", ""))
    run(limited, None)(using Context(timeout = 50.seconds))
    assertEquals(limited.calls.last, "run ruby --disable-gems,- ruby.wasm input start true undefined")

    interceptMessage[UnexpectedException]("cannot run `ruby`: no runner"):
      Platform.run("ruby", Seq.empty, None, Map.empty, "", "start", None)
