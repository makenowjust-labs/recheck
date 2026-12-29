package codes.quine.labs.recheck
package automaton

/** CaptureMark is a mark on the way of a match, which sets or unsets a capture at the position. */
enum CaptureMark:

  /** Begin sets the begin of the capture. */
  case Begin(index: Int)

  /** End sets the end of the capture. */
  case End(index: Int)

  /** Unset unsets the capture, as each iteration of a repetition does in some dialects. */
  case Unset(index: Int)

  /** The index of the capture, where the 0th is the whole match. */
  def index: Int

/** CaptureMark utilities. */
object CaptureMark:

  /** Appends the mark, and drops the marks before it on the same begin or end of a capture. */
  def append(marks: Seq[CaptureMark], mark: CaptureMark): Seq[CaptureMark] =
    val kept = mark match
      case Unset(index) => marks.filter(_.index != index)
      case _            => marks.filter(_ != mark)
    kept :+ mark
