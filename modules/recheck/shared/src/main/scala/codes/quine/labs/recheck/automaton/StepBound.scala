package codes.quine.labs.recheck
package automaton

import scala.collection.mutable

import codes.quine.labs.recheck.automaton.StepBound.*
import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.exception.UnsupportedException
import codes.quine.labs.resyntax.charset.CharSet
import codes.quine.labs.resyntax.ir.IRPattern

/** StepBound bounds the steps that a backtracking matcher takes on an input up to a length, which a linear complexity
  * does not tell (e.g. the `3^20` paths of `(?:a|a|a){20}`).
  */
object StepBound:

  /** Checks whether the steps of the pattern of a linear complexity may reach an attack limit, on an input up to
    * `maxGeneStringSize` if they grow with the input.
    */
  def reaches(
      pattern: IRPattern,
      // Parameters:
      attackLimit: Int,
      exponentialAttackLimit: Int,
      maxGeneStringSize: Int,
      maxNFASize: Int,
      maxRepeatCount: Int
  )(using ctx: Context): Boolean = ctx.interrupt:
    val limit = attackLimit.min(exponentialAttackLimit)
    val tail = pattern.dropUniversalTail
    // The automaton has the search for the start, and the matching from the last one reads as many characters too.
    val length = if tail.isStepBounded then tail.width else (tail.width * 2).max(maxGeneStringSize)

    def countReaches(pattern: IRPattern): Boolean =
      count(pattern, limit, length, maxNFASize = maxNFASize).forall(_ >= limit)

    // The automaton of the approximated pattern is smaller, but its steps may grow more than linearly.
    val approximated = tail.approximateRepeats(maxRepeatCount)
    mayReach(tail, limit, maxGeneStringSize = maxGeneStringSize) && countReaches(approximated) &&
    (approximated == tail || countReaches(tail))

  /** Returns an upper bound of the steps of the pattern on an input of any length, which is infinite if they may grow
    * with the input.
    */
  def maxStepsOf(pattern: IRPattern): Double =
    if pattern.isStepBounded then pattern.stepCount else Double.PositiveInfinity

  /** Estimates whether the steps of the pattern may reach the limit from all of its paths, including the ones that no
    * input has together, where the steps grow linearly beyond the counts of its repetitions.
    */
  def mayReach(pattern: IRPattern, limit: Int, /* Parameters: */ maxGeneStringSize: Int): Boolean =
    if pattern.isStepBounded then maxStepsOf(pattern) >= limit
    else
      // The step count has the matching from each of the `width + 1` starts already.
      val starts = if pattern.startsAfterInputBegin then pattern.width + 1 else 1
      pattern.stepCount * (maxGeneStringSize / starts).max(1) >= limit

  /** Counts an upper bound of the steps on an input of the length by its paths on the simplified automaton (see
    * [[EpsNFABuilder.buildSimplified]]) up to the limit, or returns `None` if it cannot tell them.
    */
  private[automaton] def count(
      pattern: IRPattern,
      limit: Int,
      length: Double,
      // Parameters:
      maxNFASize: Int
  )(using ctx: Context): Option[Double] = ctx.interrupt:
    val steps =
      try
        val simplified = EpsNFABuilder.buildSimplified(pattern, false, maxNFASize)
        // A look-behind reads at the end of the input too, unlike the others.
        val positions = if simplified.orderedNFA.lookBehind.isDefined then length + 1 else length
        Option.when(simplified.isUpperBound)(new StepBound(simplified, limit, maxNFASize).count(positions))
      catch case _: UnsupportedException => None
    ctx.log(s"automaton: step bound (steps: ${steps.getOrElse("unknown")})")
    steps

  /** StateSet is a set of the states that an input reaches together, whose transitions have the indices in `states`. */
  private final class StateSet(val states: Array[Int], val stepCounts: Array[Double]):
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
        new StateSet(array, array.map(simplified.stepCounts))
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

  /** Returns the largest steps at the first positions of an input, or the ones reaching the limit first.
    *
    * When the paths come back to the ones on a position before, the steps on the characters repeat from it, so it stops
    * there if the steps on the rest do not reach the limit.
    */
  def count(positions: Double): Double =
    val init = stateSetOf(nfa.inits.toSet)
    var current = Map(init -> new Counted(0, init.states.map(q => nfa.inits.count(_ == q).toDouble)))
    var most = 0.0
    var position = 0
    // The paths on `savedPosition`, and an upper bound of the steps on the characters from it.
    var saved = current
    var savedPosition = 0
    var stepsFromSaved = 0.0
    while current.nonEmpty && position < positions && most < limit do
      stepsFromSaved += current.iterator.map(stepsOnCharacter(_, _)).max
      val next = mutable.Map.empty[StateSet, Counted]
      for (from, counted) <- current do most = most.max(advance(from, counted, next))
      current = next.toMap
      position += 1
      if hasSamePaths(saved, current) then
        val rest = Math.ceil((positions - position) / (position - savedPosition)) * stepsFromSaved
        if most + rest < limit then return most + rest
      // The distance to the saved position doubles, which finds a cycle of any length after any position.
      if position >= savedPosition * 2 then
        saved = current
        savedPosition = position
        stepsFromSaved = 0.0
    most

  private def hasSamePaths(x: Map[StateSet, Counted], y: Map[StateSet, Counted]): Boolean =
    x.size == y.size && x.forall: (states, counted) =>
      y.get(states).exists(other => java.util.Arrays.equals(other.paths, counted.paths))

  /** Returns the steps on the character that the states read next, and of the look-behinds before it. */
  private def stepsOnCharacter(from: StateSet, counted: Counted): Double =
    from.states.indices.iterator.map(i => counted.paths(i) * from.stepCounts(i)).sum

  /** Adds the counts after each character to `next`, and returns the steps up to the character. */
  private def advance(from: StateSet, counted: Counted, next: mutable.Map[StateSet, Counted]): Double = ctx.interrupt:
    val steps = counted.steps + stepsOnCharacter(from, counted)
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
