package codes.quine.labs.resyntax.parser

import codes.quine.labs.resyntax.ast.Trivia

/** Rewritten is a text that Perl's lexer rewrote from the source, where each code unit keeps the range of the source
  * that it comes from.
  *
  * `commands` are the case and quoting commands that the lexer removed, as trivia at their ranges in the source, in the
  * order of the source.
  */
private[parser] final class Rewritten(
    val text: String,
    starts: Array[Int],
    ends: Array[Int],
    val source: String,
    val commands: Seq[(Int, Int, Trivia)]
):

  /** Returns the source position of a position in the text, which is the start of the code unit there. */
  def sourceStart(pos: Int): Int = if pos >= text.length then source.length else starts(pos)

  /** Returns the source position of the end of the code unit before a position in the text. */
  def sourceEnd(pos: Int): Int = if pos <= 0 then 0 else ends(pos - 1)

  /** Tests whether the code unit at the position comes from the same character of the source as the one before it (e.g.
    * the second `S` of `SS` from Perl's `\Uß`).
    */
  def continues(pos: Int): Boolean = pos > 0 && pos < text.length && starts(pos) == starts(pos - 1)
