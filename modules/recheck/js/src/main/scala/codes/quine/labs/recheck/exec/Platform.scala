package codes.quine.labs.recheck.exec

import java.util.concurrent.TimeUnit
import scala.annotation.unused
import scala.concurrent.duration.Duration
import scala.concurrent.duration.FiniteDuration
import scala.scalajs.js
import scala.scalajs.js.JSConverters.*

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.exception.UnexpectedException

/** Platform runs the commands of the executors by the runner, which only [[withRunner]] gives. */
private[recheck] object Platform:

  private var runner: js.UndefOr[Runner] = js.undefined

  val javascript: Executor = BrowserExecutor

  /** Runs the body with the runner running the commands, if any. */
  def withRunner[A](runner: js.UndefOr[Runner])(body: => A): A =
    val previous = this.runner
    this.runner = runner
    try body
    finally this.runner = previous

  def isAvailable(command: String, replacement: Option[String]): Boolean =
    runner.exists(_.isAvailable(command, replacement.orUndefined))

  val canCompile: Boolean = false

  /** Loads the command by the runner, which does not count toward the timeout of the context. */
  def load(command: String, replacement: Option[String], timeout: Duration)(using ctx: Context): Unit =
    val millis = timeout match
      case d: FiniteDuration => Some(d.toMillis.toDouble)
      case _                 => None
    runner.foreach: runner =>
      ctx.pauseTimeout(runner.load(command, replacement.orUndefined, millis.orUndefined)) match
        case null          => ()
        case error: String => throw new UnexpectedException(error)

  /** Runs the command by the runner. */
  def run(
      command: String,
      args: Seq[String],
      replacement: Option[String],
      @unused env: Map[String, String],
      input: String,
      marker: String,
      timeout: Option[FiniteDuration]
  )(using ctx: Context): ExecResult =
    val runner = this.runner.getOrElse(throw new UnexpectedException(s"cannot run `$command`: no runner"))
    // It is rounded up so that the context is overdue after a run over the limit.
    val limit = Option(ctx.deadline).map(deadline => math.ceil(deadline.timeLeft.toUnit(TimeUnit.MILLISECONDS)))
    val result = runner.run(
      command,
      args.toJSArray,
      replacement.orUndefined,
      input,
      marker,
      limit.orUndefined,
      timeout.map(_.toMillis.toDouble).orUndefined
    )
    result.code match
      case null      => ExecResult.Timeout(result.out)
      case code: Int => ExecResult.Exit(code, result.out, result.err)

  def compile(
      command: String,
      replacement: Option[String],
      program: SourceFile,
      versionArgs: Seq[Seq[String]],
      compileArgs: (String, String) => Seq[String],
      entry: String => String,
      env: Map[String, String],
      timeout: Duration
  )(using Context): String =
    // $COVERAGE-OFF$
    sys.error("unreachable")
    // $COVERAGE-ON$
