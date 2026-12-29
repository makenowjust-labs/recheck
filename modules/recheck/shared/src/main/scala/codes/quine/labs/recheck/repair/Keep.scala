package codes.quine.labs.recheck
package repair

import codes.quine.labs.recheck.exception.InvalidKeepException
import codes.quine.labs.resyntax.ir.IRPattern

/** Keep is what a repair keeps of a RegExp, besides whether it matches. */
enum Keep:

  /** All keeps the range of the match and every capture. */
  case All

  /** Named keeps the range of the match and the named captures. */
  case Named

  /** MatchRange keeps the range of the match. */
  case MatchRange

  /** Captures keeps the range of the match and the captures of the numbers and the names. */
  case Captures(refs: Seq[Int | String])

  /** Match keeps only whether it matches. */
  case Match

  /** Returns the indices of the captures to keep, where `0` is the match, adding the captures that the pattern refers
    * to (e.g. by a back-reference).
    *
    * It throws [[common.InvalidKeepException]] when a number or a name refers to no capture.
    */
  def captureIndices(ir: IRPattern): Seq[Int] =
    val groups = ir.captureGroups
    val kept = this match
      case All            => 0 +: groups.map(_.index)
      case Named          => 0 +: groups.filter(_.name.nonEmpty).map(_.index)
      case MatchRange     => Seq(0)
      case Captures(refs) =>
        0 +: refs.flatMap: ref =>
          val indices = ref match
            case 0            => Seq(0)
            case index: Int   => groups.map(_.index).filter(_ == index)
            case name: String => groups.filter(_.name.contains(name)).map(_.index)
          if indices.isEmpty then throw new InvalidKeepException(s"no capture of $ref")
          indices
      case Match => Seq.empty
    (kept ++ ir.referredCaptures).distinct.sorted

/** Keep utilities. */
object Keep:

  /** Returns the keep of the name in the interfaces, which `Captures` does not have. */
  def fromName(name: String): Option[Keep] = name match
    case "all"         => Some(All)
    case "named"       => Some(Named)
    case "match-range" => Some(MatchRange)
    case "match"       => Some(Match)
    case _             => None
