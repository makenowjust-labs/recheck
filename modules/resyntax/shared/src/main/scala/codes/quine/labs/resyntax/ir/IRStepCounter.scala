package codes.quine.labs.resyntax.ir

import scala.collection.mutable

import codes.quine.labs.resyntax.charset.CharSet
import codes.quine.labs.resyntax.charset.FullCaseFolding
import codes.quine.labs.resyntax.ir.IRNodeData.*
import codes.quine.labs.resyntax.ir.IRStepCounter.Count

/** IRStepCounter counts the steps that a backtracking matcher takes at most to try every path of a node, where an
  * unbounded repetition iterates the least times, or once.
  */
private[ir] final class IRStepCounter(root: IRNode, choice: IRBackReferenceChoice):

  /** The nodes of the captures by the indices, which a branch reset gives to more than one group. */
  private val captures: Map[Int, Seq[IRNode]] = root.collect { case Capture(i, _, n) => i -> n }.groupMap(_._1)(_._2)

  /** The widths of the captures by the indices and whether they are of the full case foldings, where one being computed
    * is the largest for a reference in the group itself.
    */
  private val captureWidths: mutable.Map[(Int, Boolean), Double] = mutable.Map.empty

  /** Returns the steps to try every path from a position. */
  def steps: Double = stepsOf(root)

  /** Returns the steps to try every path of the node in the root, which is not in a look-behind, from a position. */
  def stepsOf(node: IRNode): Double = count(node, false).steps

  /** Returns the largest number of the characters that a path reads, including the ones in look-arounds. */
  def width: Double = widthOf(root, false)

  private def count(node: IRNode, isBackward: Boolean): Count = node.data match
    case Chars(_)        => Count(1, 1)
    case Strings(set)    => Count(set.strings.size + 1, set.strings.iterator.map(_.length.toDouble).sum + 1)
    case Disjunction(ns) => ns.map(count(_, isBackward)).foldLeft(Count(0, 0))(_.or(_))
    case Sequence(ns)    =>
      val counts = ns.map(count(_, isBackward))
      (if isBackward then counts.reverse else counts).foldLeft(Count(1, 0))(_.andThen(_))
    case Repeat(n, q)                     => count(n, isBackward).repeat(leastOf(q), mostOf(q))
    case Capture(_, _, n)                 => count(n, isBackward)
    case Atomic(n)                        => count(n, isBackward).once
    case LookAhead(_, n)                  => count(n, false).once
    case LookBehind(_, n, matching)       => countLookBehind(n, matching).once
    case NonAtomicLookAhead(n)            => count(n, false)
    case NonAtomicLookBehind(n, matching) => countLookBehind(n, matching)
    case Conditional(condition, yes, no)  =>
      val test = condition match
        case IRCondition.LookAhead(_, n)            => count(n, false).once
        case IRCondition.LookBehind(_, n, matching) => countLookBehind(n, matching).once
        case IRCondition.Captured(_)                => Count(1, 0)
      test.andThen(count(yes, isBackward).max(count(no, isBackward)))
    case BackReference(indices, _, folding) =>
      val widths = indices.map(captureWidth(_, folding != IRBackReferenceFolding.Simple))
      val steps = choice match
        case IRBackReferenceChoice.FirstSet => widths.maxOption.getOrElse(0.0)
        // The captures that do not match are compared too.
        case IRBackReferenceChoice.LastMatching => IRStepCounter.saturate(widths.sum)
      Count(1, steps)
    case _ => Count(1, 0)

  /** Returns the count of the inner expression of a look-behind on trying its starts in turn. */
  private def countLookBehind(node: IRNode, matching: IRLookBehindMatch): Count =
    count(node, matching == IRLookBehindMatch.Backward).from(startCountOf(matching))

  /** Returns the largest width of a path, which is the one of its full case folding if `folded`. */
  private def widthOf(node: IRNode, folded: Boolean): Double = node.data match
    case Chars(set) => if folded then IRStepCounter.foldedWidthOf(set) else 1
    // Only JavaScript has strings in a class, and its references do not use the full case folding.
    case Strings(set)    => set.strings.iterator.map(_.length.toDouble).maxOption.getOrElse(0.0).max(1)
    case Disjunction(ns) => ns.map(widthOf(_, folded)).maxOption.getOrElse(0)
    case Repeat(n, q)    => IRStepCounter.saturate(widthOf(n, folded) * mostOf(q))
    case BackReference(indices, _, folding) =>
      indices.map(captureWidth(_, folded || folding != IRBackReferenceFolding.Simple)).maxOption.getOrElse(0)
    case Conditional(condition, yes, no) =>
      val test = condition match
        case IRCondition.LookAhead(_, n)     => widthOf(n, folded)
        case IRCondition.LookBehind(_, n, _) => widthOf(n, folded)
        case IRCondition.Captured(_)         => 0
      IRStepCounter.saturate(test + widthOf(yes, folded).max(widthOf(no, folded)))
    case _ => IRStepCounter.saturate(node.children.map(widthOf(_, folded)).sum)

  private def captureWidth(index: Int, folded: Boolean): Double =
    captureWidths.getOrElse(
      (index, folded), {
        captureWidths((index, folded)) = Double.MaxValue
        val width = captures.getOrElse(index, Seq.empty).map(widthOf(_, folded)).maxOption.getOrElse(0.0)
        captureWidths((index, folded)) = width
        width
      }
    )

  private def leastOf(q: IRQuantifier): Int = q match
    case IRQuantifier.Exact(n)           => n
    case IRQuantifier.Bounded(min, _, _) => min
    case IRQuantifier.Unbounded(min, _)  => min.max(1)

  private def mostOf(q: IRQuantifier): Int = q match
    case IRQuantifier.Bounded(_, max, _) => max
    case _                               => leastOf(q)

  private def startCountOf(matching: IRLookBehindMatch): Double = matching match
    case IRLookBehindMatch.Backward           => 1
    case IRLookBehindMatch.Forward(starts, _) => starts.map(s => s.max.toDouble - s.min + 1).sum

private[ir] object IRStepCounter:

  /** Returns the number, or the largest one instead of the infinity, whose product with `0` is not a number. */
  private def saturate(x: Double): Double = x.min(Double.MaxValue)

  /** The widths of the full case foldings to several characters, with the characters folded to them. */
  private lazy val foldedWidths: Map[Int, CharSet] =
    FullCaseFolding.multiCodePointFoldings.toSeq.groupMap(_._1.length)(_._2).view.mapValues(CharSet.union).toMap

  /** Returns the largest width of the full case foldings of the characters. */
  private def foldedWidthOf(set: CharSet): Double =
    foldedWidths.collect { case (width, chars) if chars.intersect(set).nonEmpty => width }.maxOption.getOrElse(1)

  /** Returns `1 + base + base^2 + ...` of `size` terms. */
  private def geometricSum(base: Double, size: Double): Double =
    if base == 1 then size else saturate((Math.pow(base, size) - 1) / (base - 1))

  /** Count is the number of the paths that go on after a node, and the steps to try all of them. */
  private final case class Count(paths: Double, steps: Double):

    def or(that: Count): Count = Count(saturate(paths + that.paths), saturate(steps + that.steps))

    def max(that: Count): Count = Count(paths.max(that.paths), steps.max(that.steps))

    def andThen(that: Count): Count =
      Count(saturate(paths * that.paths), saturate(steps + saturate(paths * that.steps)))

    /** Returns the count of the iterations from `least` to `most` times. */
    def repeat(least: Int, most: Int): Count = Count(
      saturate(saturate(Math.pow(paths, least)) * geometricSum(paths, most.toDouble - least + 1)),
      saturate(steps * geometricSum(paths, most))
    )

    /** Returns the count on trying the starts of a look-behind in turn. */
    def from(starts: Double): Count = Count(saturate(paths * starts), saturate(steps * starts))

    /** Returns the count without entering the node again on backtracking. */
    def once: Count = Count(1, steps)
