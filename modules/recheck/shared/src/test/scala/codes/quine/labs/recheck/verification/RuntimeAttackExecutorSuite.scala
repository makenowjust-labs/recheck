package codes.quine.labs.recheck.verification

import scala.concurrent.duration.*

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.diagnostics.AttackPattern
import codes.quine.labs.recheck.diagnostics.RuntimeAttack
import codes.quine.labs.recheck.diagnostics.RuntimeAttackResult
import codes.quine.labs.recheck.exception.UnexpectedException
import codes.quine.labs.recheck.exec.ExecResult
import codes.quine.labs.resyntax.charset.UnitMode
import codes.quine.labs.resyntax.dialect.Dialect
import codes.quine.labs.resyntax.dialect.UsageKind

class RuntimeAttackExecutorSuite extends munit.FunSuite:

  /** A default context. */
  given ctx: Context = Context()

  val attack: AttackPattern =
    AttackPattern(
      Seq((UnitMode.CodePoint.decode("x"), UnitMode.CodePoint.decode("y"), 0)),
      UnitMode.CodePoint.decode("z"),
      2
    )

  test("RuntimeAttackExecutor.execute"):
    // A Perl pattern interpolating a variable is not run.
    val runtimeAttack = RuntimeAttackExecutor.execute(
      "a$x",
      "",
      Dialect.Perl(),
      UnitMode.CodePoint,
      UsageKind.Match,
      attack,
      runtimeAttackCommand = Map.empty,
      runtimeAttackCompileTimeout = Duration.Inf,
      runtimeAttackTimeout = 1.second
    )
    assertEquals(
      runtimeAttack,
      Left("The pattern cannot be a Perl regex literal, which would interpolate a variable or run code")
    )

  test("RuntimeAttackExecutor.boundTimeout"):
    assertEquals(RuntimeAttackExecutor.boundTimeout(Duration.Inf), None)
    assertEquals(RuntimeAttackExecutor.boundTimeout(Duration(-1, SECONDS)), Some(Duration(-1, SECONDS)))
    assertEquals(RuntimeAttackExecutor.boundTimeout(100.seconds), Some(100.seconds))
    val ctx50s = Context(timeout = 50.seconds)
    assert(RuntimeAttackExecutor.boundTimeout(100.seconds)(using ctx50s).exists(_ <= 50.seconds))
    assert(RuntimeAttackExecutor.boundTimeout(Duration.Inf)(using ctx50s).exists(_ <= 50.seconds))
    assertEquals(RuntimeAttackExecutor.boundTimeout(1.second)(using ctx50s), Some(1.second))

  test("RuntimeAttackExecutor.parseOutput"):
    def parse(output: ExecResult): RuntimeAttack =
      RuntimeAttackExecutor.parseOutput("python3", "python3 -", output, 1.second)

    assertEquals(
      parse(ExecResult.Exit(0, "recheck:runtime python 3.15.0\nrecheck:start\nrecheck:time 12\n", "")),
      RuntimeAttack("python 3.15.0", 1.second, RuntimeAttackResult.Finish(12.millis))
    )
    assertEquals(
      parse(ExecResult.Exit(0, "recheck:runtime php 8.5\nrecheck:engine-limit Backtrack limit exhausted\n", "")),
      RuntimeAttack("php 8.5", 1.second, RuntimeAttackResult.EngineLimit("Backtrack limit exhausted"))
    )
    assertEquals(
      parse(
        ExecResult.Exit(0, "recheck:runtime node v26\nrecheck:engine-error Maximum call stack size exceeded\n", "")
      ),
      RuntimeAttack("node v26", 1.second, RuntimeAttackResult.EngineError("Maximum call stack size exceeded"))
    )
    // Without the runtime line, the runtime is the program name.
    assertEquals(parse(ExecResult.Timeout("")), RuntimeAttack("python3", 1.second, RuntimeAttackResult.Timeout))
    interceptMessage[UnexpectedException]("invalid runtime attack output: foo")(
      parse(ExecResult.Exit(0, "foo\n", ""))
    )
    interceptMessage[UnexpectedException]("error")(parse(ExecResult.Exit(1, "", "error\n")))
    interceptMessage[UnexpectedException]("`python3 -` exited with 2")(parse(ExecResult.Exit(2, "", "")))
