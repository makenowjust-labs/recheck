package codes.quine.labs.recheck
package diagnostics

import scala.collection.mutable

import codes.quine.labs.recheck.exception.ReDoSException
import codes.quine.labs.resyntax.charset.UnitMode
import codes.quine.labs.resyntax.dialect.UsageKind

/** DiagnosticsState is the state of a checking of a RegExp, which builds the diagnostics of the checking. */
final class DiagnosticsState(source: String, flags: String, val dialect: Diagnostics.Dialect):

  /** The unit mode of the pattern, or `None` before the pattern is parsed. */
  var unitMode: Option[UnitMode] = None

  /** The usage that the pattern is checked for, or `None` before the pattern is parsed. */
  var usage: Option[UsageKind] = None

  /** The checker that runs now or ran last, or `None` before any checker runs. */
  var checker: Option[Diagnostics.Checker] = None

  /** The upper bound that the checker found, if any. */
  var upperBound: Option[UpperBound] = None

  /** The attacks that runtime-attack verification refuted. */
  val refutedAttacks: mutable.Buffer[RefutedAttack] = mutable.ArrayBuffer.empty

  /** The warnings of the checking, without the same ones. */
  val warnings: mutable.Set[Warning] = mutable.LinkedHashSet.empty

  /** Returns the safe diagnostics of the complexity. */
  def safe(complexity: AttackComplexity.Safe): Diagnostics.Safe =
    Diagnostics.Safe(
      source,
      flags,
      dialect,
      unitMode.get,
      usage.get,
      complexity,
      refutedAttacks.toSeq,
      checker.get,
      upperBound,
      warnings.toSeq
    )

  /** Returns the vulnerable diagnostics of the attack. */
  def vulnerable(
      complexity: AttackComplexity.Vulnerable,
      attack: AttackPattern,
      hotspot: Hotspot,
      runtimeAttack: Option[RuntimeAttack]
  ): Diagnostics.Vulnerable =
    Diagnostics.Vulnerable(
      source,
      flags,
      dialect,
      unitMode.get,
      usage.get,
      complexity,
      attack,
      hotspot,
      runtimeAttack,
      refutedAttacks.toSeq,
      checker.get,
      upperBound,
      warnings.toSeq
    )

  /** Returns the unknown diagnostics of the exception. */
  def unknown(ex: ReDoSException): Diagnostics.Unknown =
    val error = Diagnostics.ErrorKind.from(ex)
    Diagnostics.Unknown(
      source,
      flags,
      dialect,
      unitMode,
      usage,
      error,
      refutedAttacks.toSeq,
      checker,
      upperBound,
      warnings.toSeq
    )
