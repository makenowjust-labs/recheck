package codes.quine.labs.recheck
package diagnostics

import scala.io.AnsiColor.RESET

/** SourceHighlighter highlights parts of a source by escape sequences. */
private[recheck] object SourceHighlighter:

  /** Returns the source with the parts from a start to an end (exclusive) in the colors, whose lone surrogates are
    * escaped as [[LoneSurrogate.escape]] does, where a surrogate pair split by a part becomes two of them.
    */
  def highlight(source: String, parts: Seq[(Int, Int, String)]): String =
    val escapes = LoneSurrogate.escapesOf(source).toMap

    def splitsPair(i: Int): Boolean =
      0 < i && i < source.length && Character.isSurrogatePair(source(i - 1), source(i))

    def slice(start: Int, end: Int): String =
      val chars = (start until end).map: i =>
        val isSplit = i == start && splitsPair(start) || i == end - 1 && splitsPair(end)
        if isSplit then f"\\u${source(i).toInt}%04X" else escapes.getOrElse(i, source(i).toString)
      chars.mkString

    val (str, i) = parts.foldLeft(("", 0)):
      case ((acc, i), (start, end, color)) => (acc + slice(i, start) + color + slice(start, end) + RESET, end)
    str + slice(i, source.length)
