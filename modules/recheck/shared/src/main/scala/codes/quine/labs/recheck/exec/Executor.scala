package codes.quine.labs.recheck.exec

import scala.concurrent.duration.Duration
import scala.concurrent.duration.FiniteDuration

import codes.quine.labs.recheck.context.Context

/** Executor runs programs on a runtime, which is a command in `PATH`.
  *
  * A replacement replaces the command with a command line of the shell (e.g. `env LC_ALL=C ruby`), which the arguments
  * follow.
  *
  * On Scala.js, the runner of the JavaScript side runs the command, and a replacement is the URL of a WASI command.
  */
sealed abstract class Executor:

  /** The command of the runtime. */
  def command: String

  /** The arguments of the command running the input. */
  protected def args: Seq[String]

  /** The environment variables to set in addition to the inherited ones. */
  protected def variables: Map[String, String] = Map.empty

  /** Returns whether this platform can run the runtime, whose command is replaced by the replacement, if any. */
  def isAvailable(replacement: Option[String]): Boolean = Platform.isAvailable(command, replacement)

  /** Returns the command line of the runtime, which is the replacement or the command. */
  def runtime(replacement: Option[String]): String = replacement.getOrElse(command)

  /** Returns the command line running the input. */
  def commandLine(replacement: Option[String]): String = (runtime(replacement) +: args).mkString(" ")

  /** Runs the input on the runtime, whose command is replaced by the replacement, if any.
    *
    * The timeout counts from the time when the process prints the marker as a line, so that the startup of the runtime
    * is not counted. Waiting for the marker is limited only by the context. `compileTimeout` limits the compilation of
    * an executor compiling the program (see [[Executor.Compiled]]), and the loading of a WASI command.
    */
  def exec(
      input: String,
      marker: String,
      timeout: Option[FiniteDuration],
      compileTimeout: Duration,
      replacement: Option[String]
  )(using Context): ExecResult =
    Platform.load(command, replacement, compileTimeout)
    Platform.run(command, args, replacement, variables, input, marker, timeout)

object Executor:

  /** The executor of JavaScript programs on this platform. */
  val javascript: Executor = Platform.javascript

  /** Stdin is an executor whose input is the program, which the command reads from the standard input. */
  abstract class Stdin private[exec] (
      val command: String,
      options: Seq[String] = Seq.empty,
      stdin: Seq[String] = Seq("-")
  ) extends Executor:

    protected val args: Seq[String] = options ++ stdin

  /** Compiled is an executor running a program file that the command compiles once, whose input is the data of the
    * program on the standard input.
    *
    * The command compiles the program into an output, which is a binary running by itself or a directory that the
    * command runs. The output is written into a directory of this user, and stays there for the same source, the same
    * command line and the same version of the command, while it has its entry file (see [[entry]]). The compilation
    * does not count toward the timeout of the context, and `compileTimeout` of [[exec]] limits it.
    */
  abstract class Compiled private[exec] (
      val command: String,
      program: SourceFile,
      override protected val variables: Map[String, String] = Map.empty
  ) extends Executor:

    protected val args: Seq[String] = Seq.empty

    /** The arguments of the runs of the command printing its version, whose outputs tell an output from another. */
    protected def versionArgs: Seq[Seq[String]]

    /** Returns the arguments of the command compiling the program file `source` into `output`, which the command
      * creates.
      */
    protected def compileArgs(source: String, output: String): Seq[String]

    /** Returns the arguments of the command running the program compiled into `output`, or `None` if `output` is a
      * binary running by itself.
      */
    protected def runArgs(output: String): Option[Seq[String]] = None

    /** Returns the file of the program compiled into `output` that a run reads, which is `output` itself for a binary.
      *
      * An output without it (e.g. emptied by a cleaner of the temporary directory) is compiled again.
      */
    protected def entry(output: String): String = output

    override def isAvailable(replacement: Option[String]): Boolean =
      Platform.canCompile && super.isAvailable(replacement)

    /** Returns the command line compiling the program and running it. */
    override def commandLine(replacement: Option[String]): String =
      val commandLine = runtime(replacement)
      val output = outputName(program.name)
      val run = runArgs(output).fold(s"./$output")(args => (commandLine +: args).mkString(" "))
      s"${(commandLine +: compileArgs(program.name, output)).mkString(" ")} && $run"

    override def exec(
        input: String,
        marker: String,
        timeout: Option[FiniteDuration],
        compileTimeout: Duration,
        replacement: Option[String]
    )(using ctx: Context): ExecResult =
      val output = ctx.pauseTimeout:
        Platform.compile(
          command,
          replacement,
          program,
          versionArgs,
          compileArgs,
          entry,
          variables,
          compileTimeout
        )
      runArgs(output) match
        case Some(args) => Platform.run(command, args, replacement, variables, input, marker, timeout)
        case None       => Platform.run(output, Seq.empty, None, variables, input, marker, timeout)

  /** Returns the name of the output compiled from a source file, which is the name without the extension. */
  private[exec] def outputName(name: String): String =
    val dot = name.lastIndexOf('.')
    if dot < 0 then name else name.take(dot)
