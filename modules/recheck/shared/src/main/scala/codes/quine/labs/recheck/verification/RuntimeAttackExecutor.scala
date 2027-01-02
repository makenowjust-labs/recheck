package codes.quine.labs.recheck.verification

import java.util.concurrent.TimeUnit
import scala.concurrent.duration.Duration
import scala.concurrent.duration.FiniteDuration

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.diagnostics.AttackPattern
import codes.quine.labs.recheck.diagnostics.RuntimeAttack
import codes.quine.labs.recheck.diagnostics.RuntimeAttackResult
import codes.quine.labs.recheck.exception.UnexpectedException
import codes.quine.labs.recheck.exec.ExecResult
import codes.quine.labs.resyntax.charset.UnitMode
import codes.quine.labs.resyntax.dialect.Dialect
import codes.quine.labs.resyntax.dialect.UsageKind

/** RuntimeAttackExecutor runs the attack strings of runtime-attack verification on the runtimes. */
object RuntimeAttackExecutor:

  /** Runs the attack string on the runtime of the dialect, where the program of the usage matches strings of the mode,
    * and returns the runtime attack, or why the pattern cannot be put in the program.
    *
    * It throws [[UnexpectedException]] when this platform cannot run the runtime, or the runtime fails to run the
    * program. `runtimeAttackCompileTimeout` limits the compilation of the program, which some runtimes need.
    *
    * The command line of the dialect in `runtimeAttackCommand` replaces the command of the runtime, if any. Without it,
    * the Java dialect runs no command on the JVM, and matches the string on the JVM itself (see [[JavaRegex]]).
    */
  def execute(
      source: String,
      flags: String,
      dialect: Dialect,
      unitMode: UnitMode,
      usage: UsageKind,
      attack: AttackPattern,
      // Parameters:
      runtimeAttackCommand: Map[String, String],
      runtimeAttackCompileTimeout: Duration,
      runtimeAttackTimeout: Duration
  )(using ctx: Context): Either[String, RuntimeAttack] = ctx.interrupt:
    val command = runtimeAttackCommand.get(dialect.name)
    // The diagnostics show an infinite duration as no timeout.
    val timeout = if runtimeAttackTimeout == Duration.MinusInf then Duration.Zero else runtimeAttackTimeout
    dialect match
      case _: Dialect.Java if command.isEmpty && JavaRegex.isAvailable =>
        ctx.log(s"runtime attack: match on this JVM: $attack")
        val pattern = unitMode.encode(RuntimeAttackProgram.encodeSource(source, dialect, unitMode))
        val input = unitMode.encode(attack.asUString)
        val result = JavaRegex.run(pattern, flags, usage, input, boundTimeout(timeout))
        ctx.interrupt(Right(RuntimeAttack(JavaRegex.runtime, timeout, result)))
      case _ =>
        for program <- RuntimeAttackProgram.generate(source, flags, dialect, unitMode, usage, attack) yield
          val executor = program.executor
          if !executor.isAvailable(command) then
            throw new UnexpectedException(s"The runtime attack of the ${dialect.name} dialect cannot run here")
          val commandLine = executor.commandLine(command)
          ctx.log(s"runtime attack: command: $commandLine\n${program.script}")
          val start = RuntimeAttackProgram.StartLine
          val output =
            executor.exec(program.script, start, boundTimeout(timeout), runtimeAttackCompileTimeout, command)
          parseOutput(executor.runtime(command), commandLine, output, timeout)

  /** Returns the time limit of a matching for the timeout, which is bounded by the deadline of the context. */
  private[verification] def boundTimeout( /* Parameters: */ timeout: Duration)(using
      ctx: Context
  ): Option[FiniteDuration] = timeout match
    case d: FiniteDuration if (ctx.deadline eq null) || d <= ctx.deadline.timeLeft => Some(d)
    case _ => Option(ctx.deadline).map(_.timeLeft)

  /** Converts the execution result to the runtime attack.
    *
    * The runtime name is `name` if the output does not have it, and an error message shows the command line `command`.
    */
  private[verification] def parseOutput(
      name: String,
      command: String,
      output: ExecResult,
      // Parameters:
      timeout: Duration
  )(using ctx: Context): RuntimeAttack = ctx.interrupt:
    def line(out: String, name: String): Option[String] =
      out.linesIterator.collectFirst { case s if s.startsWith(s"$name ") => s.substring(name.length + 1) }

    def runtime(out: String): String = line(out, RuntimeAttackProgram.RuntimeLine).getOrElse(name)

    output match
      case ExecResult.Timeout(out)    => RuntimeAttack(runtime(out), timeout, RuntimeAttackResult.Timeout)
      case ExecResult.Exit(0, out, _) =>
        val result = line(out, RuntimeAttackProgram.TimeLine).flatMap(_.toLongOption) match
          case Some(time) => RuntimeAttackResult.Finish(FiniteDuration(time, TimeUnit.MILLISECONDS))
          case None       =>
            line(out, RuntimeAttackProgram.EngineLimitLine)
              .map(RuntimeAttackResult.EngineLimit(_))
              .orElse(line(out, RuntimeAttackProgram.EngineErrorLine).map(RuntimeAttackResult.EngineError(_)))
              .getOrElse(throw new UnexpectedException(s"invalid runtime attack output: ${out.trim}"))
        RuntimeAttack(runtime(out), timeout, result)
      case ExecResult.Exit(code, _, err) =>
        throw new UnexpectedException(if err.trim.nonEmpty then err.trim else s"`$command` exited with $code")
