package codes.quine.labs.recheck
package repair

import scala.io.AnsiColor.*

import codes.quine.labs.recheck.diagnostics.AttackComplexity
import codes.quine.labs.recheck.diagnostics.AttackPatternStyle
import codes.quine.labs.recheck.diagnostics.Diagnostics.Dialect
import codes.quine.labs.recheck.diagnostics.Diagnostics.ErrorKind
import codes.quine.labs.recheck.diagnostics.LoneSurrogate
import codes.quine.labs.recheck.diagnostics.SourceHighlighter
import codes.quine.labs.resyntax.charset.UString
import codes.quine.labs.resyntax.charset.UnitMode
import codes.quine.labs.resyntax.dialect.UsageKind

/** Rx is what `ReDoS.repair` reports: a better RegExp for a vulnerable one, and how their matches compare. */
sealed abstract class Rx extends Product with Serializable:

  /** Returns the text of the result, which highlights the diff by escape sequences if `color` is `true`, and lists its
    * changes otherwise.
    */
  final def format(color: Boolean): String = LoneSurrogate.escape(show(color))

  /** Returns the text of [[format]], whose sources may have lone surrogates. */
  protected def show(color: Boolean): String

  final override def toString: String = format(color = true)

/** Rx types. */
object Rx:

  /** Safe is the result for a RegExp that the checker finds safe, which needs no repair. */
  final case class Safe(source: String, flags: String, dialect: Dialect) extends Rx:

    protected def show(color: Boolean): String =
      Seq(
        s"Input  : /$source/$flags",
        s"Dialect: ${dialect.name}",
        "Status : safe"
      ).mkString("\n")

  /** Repaired has the source of a better RegExp with the same flags, the edits that make it from the original source in
    * turn, its complexity, which is safe unless no repair makes it safe, the comparison of the matches, and `isTimeout`
    * whether the time ran out before the repair finished, which may have found a better one.
    */
  final case class Repaired(
      source: String,
      flags: String,
      dialect: Dialect,
      unitMode: UnitMode,
      usage: UsageKind,
      repaired: String,
      edits: Seq[Edit],
      complexity: AttackComplexity,
      comparison: Comparison,
      isTimeout: Boolean
  ) extends Rx:

    protected def show(color: Boolean): String =
      val edit = Edit.compose(source, edits)
      val diff =
        if color then s" /${edit.highlight(source)}/$flags"
        else edit.describe(source).map(line => s"\n  $line").mkString
      Seq(
        s"Input     : /$source/$flags",
        s"Dialect   : ${dialect.name}",
        s"Usage     : ${usage.name}",
        s"Status    : repaired${if isTimeout then " (timeout)" else ""}",
        s"Repaired  : /$repaired/$flags",
        s"Diff      :$diff",
        s"Complexity: $complexity",
        s"Comparison: ${comparison.toString(usage, AttackPatternStyle.of(dialect, unitMode))}"
      ).mkString("\n")

  /** Unknown is the result when the repair finds no better RegExp, or it fails by the error. */
  final case class Unknown(source: String, flags: String, dialect: Dialect, error: Option[ErrorKind]) extends Rx:

    protected def show(color: Boolean): String =
      Seq(
        s"Input  : /$source/$flags",
        s"Dialect: ${dialect.name}",
        "Status : unknown",
        s"Error  : ${error.fold("no repair found")(_.toString)}"
      ).mkString("\n")

  /** Edit is an edit of a source, which makes all of its changes at once.
    *
    * The changes are in the order of their positions, and do not overlap.
    */
  final case class Edit(changes: Seq[Change]):

    /** Returns the source after the edit. */
    def apply(source: String): String =
      changes.foldRight(source)((change, s) => s.patch(change.start, change.text, change.end - change.start))

    /** Returns the source with what the edit removes in red, each followed by what it adds there in green. */
    private[Rx] def highlight(source: String): String =
      val diff = changes.foldRight(source)((change, s) => s.patch(change.end, change.text, 0))
      val offsets = changes.scanLeft(0)(_ + _.text.length)
      val parts = changes
        .zip(offsets)
        .flatMap: (change, offset) =>
          val (start, end) = (change.start + offset, change.end + offset)
          Seq((start, end, RED_B), (end, end + change.text.length, GREEN_B))
        .filter((start, end, _) => start < end)
      SourceHighlighter.highlight(diff, parts)

    /** Returns a line for each change, which has its range in the source, what it removes and what it adds. */
    private[Rx] def describe(source: String): Seq[String] =
      changes.map: change =>
        val removed = source.substring(change.start, change.end)
        if removed.isEmpty then s"${change.start}: add `${change.text}`"
        else if change.text.isEmpty then s"${change.start}–${change.end}: remove `$removed`"
        else s"${change.start}–${change.end}: replace `$removed` with `${change.text}`"

  /** Edit utilities. */
  object Edit:

    /** Returns the edit that makes the same source as the edits in turn, without what one of them adds and a later one
      * removes.
      */
    def compose(source: String, edits: Seq[Edit]): Edit =
      // A character of the source is its index, and an added one is itself.
      val chars = edits.foldLeft[IndexedSeq[Either[Int, Char]]](source.indices.map(Left(_))): (chars, edit) =>
        edit.changes.foldRight(chars): (change, chars) =>
          chars.patch(change.start, change.text.map(Right(_)), change.end - change.start)
      val kept = chars.zipWithIndex.collect { case (Left(i), j) => (i, j) }
      val changes = ((-1, -1) +: kept)
        .zip(kept :+ (source.length, chars.size))
        .map:
          case ((i, j), (nextI, nextJ)) =>
            Change(i + 1, nextI, chars.slice(j + 1, nextJ).collect { case Right(c) => c }.mkString)
        .filter(change => change.start < change.end || change.text.nonEmpty)
      Edit(changes)

  /** Change replaces the part of the source from `start` to `end` (exclusive) by the text. */
  final case class Change(start: Int, end: Int, text: String)

  /** ComparisonKind is how the matches of a repaired RegExp compare with the original ones in the kept captures. */
  enum ComparisonKind:

    /** Same is the comparison of the RegExps that match the same on every input, with the same kept captures. */
    case Same

    /** Different has an input on which the RegExps do not match the same, which is the shortest one unless a kept
      * capture may keep its value over backtracking (e.g. in Java), or is in an iteration that may be empty in Ruby.
      */
    case Different(counterexample: Counterexample)

    /** Unknown is the comparison that is not supported (e.g. for a back-reference), or that does not finish. */
    case Unknown

  /** Comparison has the kind, `requested` the indices of the captures to keep, and `kept` the ones of them that the
    * repair keeps, where `0` is the match. The kind tells only of `kept`.
    */
  final case class Comparison(kind: ComparisonKind, requested: Seq[Int], kept: Seq[Int]):

    /** Returns the string representation of this with a line for each requested capture and the input in the style. */
    def toString(usage: UsageKind, style: AttackPatternStyle): String =
      // Without the kept captures, only whether the RegExps match is compared even for a repeated search.
      val noMatch = usage match
        case UsageKind.MatchLoop | UsageKind.ContiguousMatchLoop if kept.nonEmpty => "no more matches"
        case _                                                                    => "no match"
      val summary = kind match
        case ComparisonKind.Same               => s"same ($summaryOfKept)"
        case ComparisonKind.Different(example) => s"different on ${style.literal(example.input)}"
        // The repair takes only the edits that keep the examples.
        case ComparisonKind.Unknown => "unknown (same on the examples)"
      val matches = kind match
        case ComparisonKind.Different(example) => Option.when(!kept.contains(0))(example.showMatches(noMatch))
        case _                                 => Some("same")
      val captures = (0 +: (requested ++ kept)).distinct.sorted.map: index =>
        val value = (kept.indexOf(index), kind) match
          case (-1, _)                                => "not kept"
          case (i, ComparisonKind.Different(example)) => example.showCapture(i, noMatch, style)
          case _                                      => "same"
        (if index == 0 then "Match" else s"Capture $index", value)
      val rows = matches.map(("Matches or not", _)) ++: captures
      val width = rows.map(_._1.length).max
      (summary +: rows.map((title, value) => s"  ${title.padTo(width, ' ')}: $value")).mkString("\n")

    private def summaryOfKept: String =
      val captures = if requested.forall(i => i == 0 || kept.contains(i)) then "captures" else "some captures"
      (kept.contains(0), kept.exists(_ != 0)) match
        case (true, true)   => s"match + $captures"
        case (true, false)  => "match"
        case (false, true)  => s"$captures only"
        case (false, false) => "matches or not only"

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

    /** Returns whether each of the RegExps matches. */
    private[Rx] def showMatches(noMatch: String): String = show(noMatch)(_ => "match")

    /** Returns the `i`-th kept capture of each of the RegExps in the style. */
    private[Rx] def showCapture(i: Int, noMatch: String, style: AttackPatternStyle): String =
      show(noMatch):
        _(i).fold("unset")((start, end) => s"${style.literal(input.slice(start, end))} at $start–$end")

    private def show(noMatch: String)(showMatch: Seq[Option[(Int, Int)]] => String): String =
      Seq(original, repaired).map(_.fold(noMatch)(showMatch)).mkString(" -> ")
