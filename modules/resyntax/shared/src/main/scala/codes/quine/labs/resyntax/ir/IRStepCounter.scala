package codes.quine.labs.resyntax.ir

import scala.collection.mutable

import codes.quine.labs.resyntax.ir.IRNodeData.*
import codes.quine.labs.resyntax.ir.IRStepCounter.Count

/** IRStepCounter counts the steps that a backtracking matcher takes at most to try every path of a node, where an
  * unbounded repetition iterates the least times, or once.
  */
private[ir] final class IRStepCounter(root: IRNode):

  /** The nodes of the captures by the indices, which a branch reset gives to more than one group. */
  private val captures: Map[Int, Seq[IRNode]] = root.collect { case Capture(i, _, n) => i -> n }.groupMap(_._1)(_._2)

  /** The widths of the captures, where one being computed is the largest for a reference in the group itself. */
  private val captureWidths: mutable.Map[Int, Double] = mutable.Map.empty

  /** Returns the steps to try every path from a position. */
  def steps: Double = count(root).steps

  /** Returns the largest number of the characters that a path reads, including the ones in look-arounds. */
  def width: Double = widthOf(root)

  private def count(node: IRNode): Count = node.data match
    case Chars(_)                   => Count(1, 1)
    case Strings(set)               => Count(set.strings.size + 1, set.strings.iterator.map(_.length.toDouble).sum + 1)
    case Disjunction(ns)            => ns.map(count).foldLeft(Count(0, 0))(_.or(_))
    case Sequence(ns)               => ns.map(count).foldLeft(Count(1, 0))(_.andThen(_))
    case Repeat(n, q)               => count(n).repeat(leastOf(q), mostOf(q))
    case Capture(_, _, n)           => count(n)
    case Atomic(n)                  => count(n).once
    case LookAhead(_, n)            => count(n).once
    case LookBehind(_, n, matching) => count(n).from(startCountOf(matching)).once
    case NonAtomicLookAhead(n)      => count(n)
    case NonAtomicLookBehind(n, matching) => count(n).from(startCountOf(matching))
    case Conditional(condition, yes, no)  =>
      val test = condition match
        case IRCondition.LookAhead(_, n)            => count(n).once
        case IRCondition.LookBehind(_, n, matching) => count(n).from(startCountOf(matching)).once
        case IRCondition.Captured(_)                => Count(1, 0)
      test.andThen(count(yes).max(count(no)))
    case BackReference(indices, _, _) => Count(1, indices.map(captureWidth).maxOption.getOrElse(0.0))
    case _                            => Count(1, 0)

  private def widthOf(node: IRNode): Double = node.data match
    case Chars(_)                        => 1
    case Strings(set)                    => set.strings.iterator.map(_.length.toDouble).maxOption.getOrElse(0.0).max(1)
    case Disjunction(ns)                 => ns.map(widthOf).maxOption.getOrElse(0)
    case Repeat(n, q)                    => IRStepCounter.saturate(widthOf(n) * mostOf(q))
    case BackReference(indices, _, _)    => indices.map(captureWidth).maxOption.getOrElse(0)
    case Conditional(condition, yes, no) =>
      val test = condition match
        case IRCondition.LookAhead(_, n)     => widthOf(n)
        case IRCondition.LookBehind(_, n, _) => widthOf(n)
        case IRCondition.Captured(_)         => 0
      IRStepCounter.saturate(test + widthOf(yes).max(widthOf(no)))
    case _ => IRStepCounter.saturate(node.children.map(widthOf).sum)

  private def captureWidth(index: Int): Double =
    captureWidths.getOrElse(
      index, {
        captureWidths(index) = Double.MaxValue
        val width = captures.getOrElse(index, Seq.empty).map(widthOf).maxOption.getOrElse(0.0)
        captureWidths(index) = width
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
