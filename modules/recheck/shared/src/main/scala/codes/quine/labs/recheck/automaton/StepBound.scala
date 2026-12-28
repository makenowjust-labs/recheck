package codes.quine.labs.recheck
package automaton

import scala.collection.mutable

import codes.quine.labs.recheck.automaton.StepBound.*
import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.exception.UnsupportedException
import codes.quine.labs.resyntax.charset.CharSet
import codes.quine.labs.resyntax.ir.IRPattern

/** StepBound bounds the steps that a backtracking matcher takes on an input as long as a path of a pattern reads, which
  * a linear complexity does not tell (e.g. the `3^20` paths of `(?:a|a|a){20}`).
  */
object StepBound:

  /** Checks whether the steps of the pattern may reach the limit.
    *
    * [[IRPattern.stepCount]] adds the paths that no input has together (e.g. the ones of `a` and `b` for
    * `(?:a|b){30}`), so the paths on one input are counted when it reaches the limit (see [[count]]).
    */
  def reaches(
      pattern: IRPattern,
      limit: Int,
      // Parameters:
      maxNFASize: Int,
      maxRepeatCount: Int
  )(using ctx: Context): Boolean = ctx.interrupt:
    pattern.stepCount >= limit &&
    count(pattern, limit, maxNFASize = maxNFASize, maxRepeatCount = maxRepeatCount).forall(_ >= limit)

  /** Counts an upper bound of the steps by the paths on one input of the simplified automaton (see
    * [[EpsNFABuilder.buildSimplified]] and [[IRPattern.approximateRepeats]]), or stops when it reaches the limit.
    *
    * It returns `None` if it cannot tell them: the automata are larger than `maxNFASize`, the counting takes more
    * transitions than the limit, or the pattern has a look-behind, whose reads the automaton does not have.
    */
  private[automaton] def count(
      pattern: IRPattern,
      limit: Int,
      // Parameters:
      maxNFASize: Int,
      maxRepeatCount: Int
  )(using ctx: Context): Option[Double] = ctx.interrupt:
    // The automaton has the search for the start, and the matching from the last one reads as many characters too.
    val length = if pattern.startsAfterInputBegin then pattern.width * 2 else pattern.width
    val steps =
      try
        val simplified = EpsNFABuilder.buildSimplified(pattern.approximateRepeats(maxRepeatCount), false, maxNFASize)
        if !simplified.isUpperBound || simplified.orderedNFA.lookBehind.isDefined then None
        else Some(new StepBound(simplified, limit, maxNFASize).count(length))
      catch case _: UnsupportedException => None
    ctx.log(s"automaton: step bound (steps: ${steps.getOrElse("unknown")})")
    steps

  /** StateSet is a set of the states that an input reaches together, whose transitions have the indices in `states`. */
  private final class StateSet(val states: Array[Int], val readCounts: Array[Int]):
    var transitions: Option[Seq[Transitions]] = None

  /** Transitions are the transitions on a character to the states of `to`, from the `i`-th of `froms` to the `i`-th of
    * `tos`.
    */
  private final class Transitions(val to: StateSet, val froms: Array[Int], val tos: Array[Int])

  /** Counted is the largest steps before a position, and the largest numbers of the paths to the states there. */
  private final class Counted(var steps: Double, val paths: Array[Double])

/** StepBound counts the paths to each state of the automaton, for each set of the states that an input reaches
  * together.
  *
  * The counts of the states that no input reaches together must not add up, or they grow exponentially.
  */
private final class StepBound(
    simplified: EpsNFABuilder.Simplified,
    limit: Int,
    // Parameters:
    maxNFASize: Int
)(using ctx: Context):

  private val nfa = simplified.orderedNFA

  /** The target states by the states and the characters, where a state repeats as many times as the transitions. */
  private val targets: Map[Int, Seq[(CharSet, Seq[Int])]] =
    nfa.delta.toVector.groupMap(_._1._1) { case ((_, ch), branch) => ch -> branch.leaves }

  private val stateSets: mutable.Map[Set[Int], StateSet] = mutable.Map.empty

  private var size: Int = 0

  private var visits: Long = 0

  private def stateSetOf(states: Set[Int]): StateSet =
    stateSets.getOrElseUpdate(
      states, {
        val array = states.toArray
        new StateSet(array, array.map(simplified.readCounts))
      }
    )

  private def transitionsOf(from: StateSet): Seq[Transitions] =
    from.transitions.getOrElse:
      val pairs =
        for
          (q, i) <- from.states.toVector.zipWithIndex
          (ch, tos) <- targets.getOrElse(q, Vector.empty)
          to <- tos
        yield ch -> (i, to)
      val transitions = pairs
        .groupMap(_._1)(_._2)
        .values
        .toVector
        .distinct
        .map: ts =>
          val to = stateSetOf(ts.map(_._2).toSet)
          val index = to.states.zipWithIndex.toMap
          new Transitions(to, ts.map(_._1).toArray, ts.map(t => index(t._2)).toArray)
      size += transitions.size
      if size > maxNFASize then throw new UnsupportedException("step bound is too large")
      from.transitions = Some(transitions)
      transitions

  /** Returns the largest steps on an input of the length, or the ones reaching the limit first. */
  def count(length: Double): Double =
    val init = stateSetOf(nfa.inits.toSet)
    var current = Map(init -> new Counted(0, init.states.map(q => nfa.inits.count(_ == q).toDouble)))
    var most = 0.0
    var position = 0
    while current.nonEmpty && position < length && most < limit do
      val next = mutable.Map.empty[StateSet, Counted]
      for (from, counted) <- current do most = most.max(advance(from, counted, next))
      current = next.toMap
      position += 1
    most

  /** Adds the counts after each character to `next`, and returns the steps up to the character. */
  private def advance(from: StateSet, counted: Counted, next: mutable.Map[StateSet, Counted]): Double = ctx.interrupt:
    var steps = counted.steps
    for i <- from.states.indices do steps += counted.paths(i) * from.readCounts(i)
    for ts <- transitionsOf(from) do
      visits += ts.froms.length
      if visits > limit then throw new UnsupportedException("step bound takes too long")
      val paths = new Array[Double](ts.to.states.length)
      var i = 0
      while i < ts.froms.length do
        paths(ts.tos(i)) += counted.paths(ts.froms(i))
        i += 1
      val other = next.getOrElseUpdate(ts.to, new Counted(0, new Array[Double](paths.length)))
      other.steps = other.steps.max(steps)
      for i <- paths.indices do other.paths(i) = other.paths(i).max(paths(i))
    steps
