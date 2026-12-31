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
      Seq(
        s"Input     : /$source/$flags",
        s"Dialect   : ${dialect.name}",
        s"Usage     : ${usage.name}",
        s"Status    : repaired${if isTimeout then " (timeout)" else ""}",
        s"Repaired  : /$repaired/$flags",
        s"Complexity: $complexity",
        s"Comparison: ${comparison.toString(kept, AttackPatternStyle.of(dialect, unitMode))}"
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

    /** Same is the comparison of the RegExps that match the same on every input, with the same kept captures. */
    case Same

    /** Different has an input on which the RegExps do not match the same, which is the shortest one unless a kept
      * capture may keep its value over backtracking (e.g. in Java), or is in an iteration that may be empty in Ruby.
      */
    case Different(counterexample: Counterexample)

    /** Unknown is the comparison that is not supported (e.g. for a back-reference), or that does not finish. */
    case Unknown

    /** Returns the string representation of this with a line for each kept capture and the input in the style. */
    def toString(kept: Seq[Int], style: AttackPatternStyle): String =
      val (summary, rows) = this match
        case Comparison.Same               => (s"same (${summaryOf(kept)})", sameRows(kept))
        case Comparison.Different(example) =>
          (s"different on ${style.literal(example.input)}", example.rows(kept, style))
        // The repair takes only the edits that keep the examples.
        case Comparison.Unknown => ("unknown (same on the examples)", sameRows(kept))
      val width = rows.map(_._1.length).max
      (summary +: rows.map((title, value) => s"  ${title.padTo(width, ' ')}: $value")).mkString("\n")

  /** Counterexample is an input on which the RegExps do not match the same, with their matches: the begin and the end
    * of each kept capture in the order of `kept`, or `None` for an unset one, or `None` for no match.
    *
    * The positions are in the units of the unit mode.
    */
  final case class Counterexample(
      input: UString,
      original: Option[Seq[Option[(Int, Int)]]],
      repaired: Option[Seq[Option[(Int, Int)]]]
  ):

    /** Returns the titles of the kept captures with their values in the original and repaired matches in the style. */
    private[Rx] def rows(kept: Seq[Int], style: AttackPatternStyle): Seq[(String, String)] =
      def row(title: String)(show: Seq[Option[(Int, Int)]] => String): (String, String) =
        (title, Seq(original, repaired).map(_.fold("no match")(show)).mkString(" -> "))

      val matches = if kept.contains(0) then Seq.empty else Seq(row("Matches or not")(_ => "match"), matchNotKept)
      matches ++ kept.zipWithIndex.map: (index, i) =>
        row(titleOf(index)): spans =>
          spans(i).fold("unset")((start, end) => s"${style.literal(input.slice(start, end))} at $start–$end")

  private val matchNotKept = (titleOf(0), "not kept")

  private def titleOf(index: Int): String = if index == 0 then "Match" else s"Capture $index"

  private def sameRows(kept: Seq[Int]): Seq[(String, String)] =
    val matches = ("Matches or not", "same") +: (if kept.contains(0) then Seq.empty else Seq(matchNotKept))
    matches ++ kept.map(index => (titleOf(index), "same"))

  private def summaryOf(kept: Seq[Int]): String = (kept.contains(0), kept.exists(_ != 0)) match
    case (true, true)   => "match + captures"
    case (true, false)  => "match"
    case (false, true)  => "captures only"
    case (false, false) => "matches or not only"
