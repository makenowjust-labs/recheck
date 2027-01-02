package codes.quine.labs.resyntax.ir

import scala.annotation.tailrec

import codes.quine.labs.resyntax.charset.CharSet
import codes.quine.labs.resyntax.charset.UChar
import codes.quine.labs.resyntax.charset.UString
import codes.quine.labs.resyntax.ir.IRRequiredLiterals.*

/** IRRequiredLiterals is the runs of literal characters that every match reads in order, followed by `rest` or more
  * characters.
  */
final case class IRRequiredLiterals(runs: Seq[Run], rest: Int):

  /** The least number of the characters that a match reads. */
  def size: Int = sizeOf(runs.map(run => run.before.toLong + run.chars.size).sum + rest)

  /** Whether a match may read no character. */
  def isEmpty: Boolean = size == 0

  /** A string of the characters of the runs without the ones around them. */
  def literals: UString = UString.from(runs.flatMap(_.chars.map(_.head)))

  /** Returns the ones of a match that reads the ones of this and then the ones of the other. */
  def ++(that: IRRequiredLiterals): IRRequiredLiterals = that.runs match
    case head +: tail =>
      val run = head.copy(before = sizeOf(rest.toLong + head.before))
      IRRequiredLiterals(runs ++ (run +: tail), that.rest)
    case _ => copy(rest = sizeOf(rest.toLong + that.rest))

  /** Returns the ones to add to the end of the string for it to have all of them. */
  def missingFrom(str: UString): IRRequiredLiterals =
    @tailrec
    def loop(runs: Seq[Run], pos: Int): IRRequiredLiterals = runs match
      case run +: tail =>
        val starts = (pos.toLong + run.before).min(str.length).toInt to str.length - run.chars.size
        starts.find(start => run.chars.indices.forall(i => run.chars(i).contains(str(start + i)))) match
          case Some(start) => loop(tail, start + run.chars.size)
          case None        => copy(runs = runs)
      case _ => IRRequiredLiterals(Seq.empty, (rest - (str.length - pos)).max(0))

    loop(runs, 0)

  /** Returns a string of the runs, where the characters around them are `c`. */
  def toUString(c: UChar): UString =
    def fill(size: Int): Seq[UChar] = Seq.fill(size)(c)

    UString.from(runs.flatMap(run => fill(run.before) ++ run.chars.map(_.head)) ++ fill(rest))

object IRRequiredLiterals:

  /** Run is a run of literal characters after `before` or more characters, as the sets of the characters. */
  final case class Run(before: Int, chars: Seq[CharSet])

  /** The ones of a match that may read no character. */
  val empty: IRRequiredLiterals = ofSize(0)

  /** Returns the ones of a match that reads the run. */
  def of(chars: Seq[CharSet]): IRRequiredLiterals = IRRequiredLiterals(Seq(Run(0, chars)), 0)

  /** Returns the ones of a match that reads `size` or more characters without literals. */
  def ofSize(size: Long): IRRequiredLiterals = IRRequiredLiterals(Seq.empty, sizeOf(size))

  /** Returns the size up to a limit, so that the sums of the sizes do not overflow. */
  private def sizeOf(size: Long): Int = size.min(Int.MaxValue / 4).toInt
