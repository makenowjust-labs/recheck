package codes.quine.labs.recheck.verification

import scala.concurrent.duration.FiniteDuration

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.diagnostics.RuntimeAttackResult
import codes.quine.labs.resyntax.dialect.UsageKind

/** JavaRegex is not available here, since `java.util.regex` of this platform is not the engine of Java. */
private[verification] object JavaRegex:

  val isAvailable: Boolean = false

  def runtime: String = sys.error("unreachable")

  def run(pattern: String, flags: String, usage: UsageKind, input: String, timeout: Option[FiniteDuration])(using
      Context
  ): RuntimeAttackResult = sys.error("unreachable")
