package codes.quine.labs.recheck.exec

import scala.annotation.unused
import scala.concurrent.duration.Duration
import scala.concurrent.duration.FiniteDuration

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.exception.UnexpectedException

/** Platform runs no command on Scala Native. */
private[exec] object Platform:

  val javascript: Executor = NodeExecutor

  def isAvailable(@unused command: String, @unused replacement: Option[String]): Boolean = false

  val canCompile: Boolean = false

  def load(@unused command: String, @unused replacement: Option[String], @unused timeout: Duration)(using
      Context
  ): Unit = ()

  def run(
      command: String,
      @unused args: Seq[String],
      @unused replacement: Option[String],
      @unused env: Map[String, String],
      @unused input: String,
      @unused marker: String,
      @unused timeout: Option[FiniteDuration]
  )(using Context): ExecResult =
    throw new UnexpectedException(s"cannot run `$command` on Scala Native")

  def compile(
      @unused command: String,
      @unused replacement: Option[String],
      @unused program: SourceFile,
      @unused versionArgs: Seq[Seq[String]],
      @unused compileArgs: (String, String) => Seq[String],
      @unused entry: String => String,
      @unused env: Map[String, String],
      @unused timeout: Duration
  )(using Context): String =
    sys.error("unreachable")
