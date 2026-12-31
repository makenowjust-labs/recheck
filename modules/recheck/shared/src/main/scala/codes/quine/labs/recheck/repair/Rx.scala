package codes.quine.labs.recheck
package repair

import codes.quine.labs.recheck.diagnostics.AttackComplexity
import codes.quine.labs.recheck.diagnostics.AttackPatternStyle
import codes.quine.labs.recheck.diagnostics.Diagnostics.Dialect
import codes.quine.labs.recheck.diagnostics.Diagnostics.ErrorKind
import codes.quine.labs.recheck.diagnostics.LoneSurrogate
import codes.quine.labs.resyntax.charset.UString
import codes.quine.labs.resyntax.charset.UnitMode
import codes.quine.labs.resyntax.dialect.UsageKind

/** Rx is what `ReDoS.repair` reports: a better RegExp for a vulnerable one, and how their matches compare. */
sealed abstract class Rx extends Product with Serializable:

  final override def toString: String = LoneSurrogate.escape(show)

  /** Returns the text of [[toString]], whose sources may have lone surrogates. */
  protected def show: String

/** Rx types. */
object Rx:

  /** Safe is the result for a RegExp that the checker finds safe, which needs no repair. */
  final case class Safe(source: String, flags: String, dialect: Dialect) extends Rx:

    protected def show: String =
      Seq(
        s"Input  : /$source/$flags",
        s"Dialect: ${dialect.name}",
        "Status : safe"
      ).mkString("\n")

  /** Repaired has the source of a better RegExp with the same flags and its complexity, which is safe unless no repair
    * makes it safe, `kept` the indices of the captures compared, where `0` is the match, the comparison of the matches,
    * and `isTimeout` whether the time ran out before the repair finished, which may have found a better one.
    */
  final case class Repaired(
      source: String,
      flags: String,
      dialect: Dialect,
      unitMode: UnitMode,
      usage: UsageKind,
      repaired: String,
      complexity: AttackComplexity,
      kept: Seq[Int],
      comparison: Comparison,
      isTimeout: Boolean
  ) extends Rx:

    protected def show: String =
      val keep = if kept.isEmpty then "(none)" else kept.map(i => if i == 0 then "match" else s"$i").mkString(", ")
      Seq(
        s"Input     : /$source/$flags",
        s"Dialect   : ${dialect.name}",
        s"Usage     : ${usage.name}",
        s"Status    : repaired${if isTimeout then " (timeout)" else ""}",
        s"Repaired  : /$repaired/$flags",
        s"Complexity: $complexity",
        s"Kept      : $keep",
        s"Comparison: ${comparison.toString(AttackPatternStyle.of(dialect, unitMode))}"
      ).mkString("\n")

  /** Unknown is the result when the repair finds no better RegExp, or it fails by the error. */
  final case class Unknown(source: String, flags: String, dialect: Dialect, error: Option[ErrorKind]) extends Rx:

    protected def show: String =
      Seq(
        s"Input  : /$source/$flags",
        s"Dialect: ${dialect.name}",
        "Status : unknown",
        s"Error  : ${error.fold("no repair found")(_.toString)}"
      ).mkString("\n")

  /** Comparison tells how the matches of a repaired RegExp compare with the original ones. */
  enum Comparison:

    /** Equivalent is the comparison of the RegExps that match the same on every input. */
    case Equivalent

    /** Different has an input on which the RegExps do not match the same, which is the shortest one unless a kept
      * capture may keep its value over backtracking (e.g. in Java), or is in an iteration that may be empty in Ruby.
      */
    case Different(counterexample: Counterexample)

    /** Unknown is the comparison that is not supported (e.g. for a back-reference), or that does not finish. */
    case Unknown

    /** Returns the string representation of this with the input in the style. */
    def toString(style: AttackPatternStyle): String = this match
      case Comparison.Equivalent         => "equivalent"
      case Comparison.Different(example) => s"different on ${example.toString(style)}"
      case Comparison.Unknown            => "unknown"

  /** Counterexample is an input on which the RegExps do not match the same, with their matches: the begin and the end
    * of each kept capture in the order of `kept`, or `None` for an unset one, or `None` for no match. For a repeated
    * search, they are the first matches that differ.
    *
    * The positions are in the units of the unit mode.
    */
  final case class Counterexample(
      input: UString,
      original: Option[Seq[Option[(Int, Int)]]],
      repaired: Option[Seq[Option[(Int, Int)]]]
  ):

    /** Returns the string representation of this with the input in the style. */
    def toString(style: AttackPatternStyle): String =
      def showMatch(m: Option[Seq[Option[(Int, Int)]]]): String = m.fold("no match"): spans =>
        spans
          .map(_.fold("unset")((start, end) => s"${style.literal(input.slice(start, end))} at $start–$end"))
          .mkString("[", ", ", "]")

      s"${style.literal(input)} (original: ${showMatch(original)}, repaired: ${showMatch(repaired)})"
