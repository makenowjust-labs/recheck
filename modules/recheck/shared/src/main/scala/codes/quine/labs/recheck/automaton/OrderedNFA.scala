package codes.quine.labs.recheck
package automaton

import scala.collection.mutable

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.data.Graph
import codes.quine.labs.recheck.data.MultiSet
import codes.quine.labs.recheck.exception.UnsupportedException
import codes.quine.labs.resyntax.ast.SourceLocation

/** OrderedNFA is an NFA, but its transitions have a priority in the order.
  *
  * A transition is a [[Branch]], so it can contain look-ahead assertions. A state in the inner expression of a
  * look-ahead succeeds when the inner expression succeeds from it.
  *
  * When the input cannot be any string, `inputStates` are the states accepting exactly the strings that the input can
  * be, which the initial states do not reach (see [[restrictInputs]]).
  *
  * `lookBehind` has the inner expressions of the look-behind assertions, if any.
  *
  * `markedDelta` and `markedDeltaAtEnd` are the transitions and the successes at the end of the input with the marks of
  * the captures (see [[EpsNFA.foldCaptureMarks]]), where a success regardless of the rest of the input is a
  * [[MarkedStep.End]] or a [[MarkedStep.LookBehind]] instead of `Succeed`.
  *
  * `nextSearches` has the initial states of the next search of a repeated search at the position of each state where
  * the match may end.
  */
final case class OrderedNFA[A, Q](
    alphabet: Set[A],
    stateSet: Set[Q],
    inits: Seq[Q],
    acceptSet: Set[Q],
    delta: Map[(Q, A), Branch[Q]],
    sourcemap: Map[(Q, A, Q), Seq[SourceLocation]] = Map.empty[(Q, A, Q), Seq[SourceLocation]],
    inputStates: Set[Q] = Set.empty[Q],
    lookBehind: Option[OrderedNFA.LookBehind[A, Q]] = None,
    markedDelta: Map[(Q, A), Branch[MarkedStep[Q]]] = Map.empty[(Q, A), Branch[MarkedStep[Q]]],
    markedDeltaAtEnd: Map[Q, Branch[MarkedStep[Q]]] = Map.empty[Q, Branch[MarkedStep[Q]]],
    nextSearches: Map[Q, EpsNFA.NextSearch[Q]] = Map.empty[Q, EpsNFA.NextSearch[Q]]
):

  /** Renames its states as integers. */
  def rename: OrderedNFA[A, Int] = mapState(stateSet.zipWithIndex.toMap)

  /** Renames its states by the injective function. */
  def mapState[R](f: Q => R): OrderedNFA[A, R] =
    OrderedNFA(
      alphabet,
      stateSet.map(f),
      inits.map(f),
      acceptSet.map(f),
      delta.map { case (q1, a) -> b => (f(q1), a) -> b.map(f) },
      sourcemap.map { case ((q1, a, q2), pos) => (f(q1), a, f(q2)) -> pos },
      inputStates.map(f),
      lookBehind.map(_.mapState(f)),
      markedDelta.map { case (q1, a) -> b => (f(q1), a) -> b.map(_.map(f)) },
      markedDeltaAtEnd.map((q, b) => f(q) -> b.map(_.map(f))),
      nextSearches.map((q, next) => f(q) -> next.map(f))
    )

  /** Converts this NFA's alphabet by the function. */
  def mapAlphabet[B](f: A => B): OrderedNFA[B, Q] =
    OrderedNFA(
      alphabet.map(f),
      stateSet,
      inits,
      acceptSet,
      delta.map { case ((q1, a), q2) => ((q1, f(a)), q2) },
      sourcemap.map { case ((q1, a, q2), pos) => ((q1, f(a), q2), pos) },
      inputStates,
      lookBehind.map(_.mapAlphabet(f)),
      markedDelta.map { case ((q1, a), b) => ((q1, f(a)), b) },
      markedDeltaAtEnd,
      nextSearches
    )

  /** Restricts the input to the strings in which no character of `seconds` follows one of `firsts` (e.g. a low
    * surrogate never follows a high surrogate), adding the new states `free` and `after` as [[inputStates]].
    *
    * They accept such strings, after a character not in `firsts` (or at the begin) and after one in `firsts`
    * respectively. The transitions of the other states must not let a character of `seconds` follow one of `firsts`
    * already.
    */
  def restrictInputs(firsts: Set[A], seconds: Set[A], free: Q, after: Q): OrderedNFA[A, Q] =
    def next(a: A): Q = if firsts.contains(a) then after else free

    val freeDelta = alphabet.iterator.map(a => (free, a) -> Branch.Leaf(next(a)))
    val afterDelta = alphabet.iterator.filterNot(seconds.contains).map(a => (after, a) -> Branch.Leaf(next(a)))
    copy(
      stateSet = stateSet ++ Set(free, after),
      acceptSet = acceptSet ++ Set(free, after),
      delta = delta ++ freeDelta ++ afterDelta,
      inputStates = inputStates ++ Set(free, after)
    )

  /** Exports this transition function as a graph. */
  def toGraph(using ctx: Context): Graph[Q, A] =
    ctx.interrupt:
      Graph.from(delta.iterator.flatMap { case (q1, a) -> b =>
        b.leaves.iterator.map((q1, a, _))
      }.toIndexedSeq)

  /** Builds a look-ahead DFA from this NFA.
    *
    * The DFA reads the input backward. Its state is a set of states of this NFA which succeed on the rest of the input.
    * It throws [[UnsupportedException]] when the DFA would have `maxDFASize` transitions or more, when its states would
    * have 100 times as many members or more in total, or when the NFA with it would have `maxNFASize` transitions or
    * more by their least number (see [[toNFAwLA]]).
    */
  def toLookAheadDFA( /* Parameters: */ maxDFASize: Int, maxNFASize: Int)(using ctx: Context): DFA[A, Set[Q]] =
    ctx.interrupt:
      val reverseLeaves = mutable.Map.empty[(Q, A), Set[Q]].withDefaultValue(Set.empty)
      for ((q1, a) -> b) <- delta; q2 <- b.allLeaves do
        ctx.interrupt:
          reverseLeaves((q2, a)) = reverseLeaves((q2, a)) | Set(q1)
      val unconditional = ctx.interrupt:
        delta.toSeq
          .collect { case ((q1, a), b) if b.succeeds(_ => false) => (a, q1) }
          .groupMapReduce(_._1)(p => Set(p._2))(_ | _)
          .withDefaultValue(Set.empty)
      // A branch of choices alone succeeds if one of its leaves does, as each of the states joined below does.
      def isChoices(b: Branch[Q]): Boolean = b match
        case Branch.Leaf(_) | Branch.Succeed => true
        case Branch.Choice(bs)               => bs.forall(isChoices)
        case Branch.LongestChoice(bs)        => bs.forall(isChoices)
        case _                               => false
      val tested = ctx.interrupt(delta.keysIterator.filterNot(key => isChoices(delta(key))).toSet)

      val queue = mutable.Queue.empty[Set[Q]]
      // The instance of each state, which its transitions share.
      val newStates = mutable.Map.empty[Set[Q], Set[Q]]
      var memberSize = 0L
      val newAcceptSet = Set.newBuilder[Set[Q]]
      val newDelta = Map.newBuilder[(Set[Q], A), Set[Q]]

      def add(p: Set[Q]): Unit =
        queue.enqueue(p)
        newStates(p) = p
        memberSize += p.size
        // Each state has a transition on every character.
        if newStates.size.toLong * alphabet.size >= maxDFASize || memberSize >= maxDFASize * 100L then
          ctx.log("auto: exceed maxDFASize on look-ahead DFA construction")
          throw new UnsupportedException("look-ahead DFA size is too large")

      // The least size of the NFA with the look-ahead DFA, which grows with each transition as in `toNFAwLA`.
      val least = leastTransitions(false)
      var leastNFASize = 0L

      add(acceptSet)
      while queue.nonEmpty do
        ctx.interrupt:
          val p2 = queue.dequeue()
          if inits.exists(p2.contains) then newAcceptSet.addOne(p2)
          for a <- alphabet do
            val p1 = (p2.flatMap(q2 => reverseLeaves((q2, a))) | unconditional(a))
              .filter(q1 => !tested.contains((q1, a)) || delta((q1, a)).succeeds(p2.contains))
            if !newStates.contains(p1) then add(p1)
            newDelta.addOne((p2, a) -> newStates(p1))

            if inputStates.isEmpty || p1.exists(inputStates.contains) then leastNFASize += least(a)
            if leastNFASize >= maxNFASize then
              ctx.log("auto: exceed maxNFASize on look-ahead DFA construction")
              throw new UnsupportedException("NFAwLA size is too large")

      val dfa = DFA(alphabet, newStates.keySet.toSet, acceptSet, newAcceptSet.result(), newDelta.result())
      ctx.log:
        s"""|automaton: look-ahead DFA construction
            |     state size: ${dfa.stateSet.size}
            |  alphabet size: ${dfa.alphabet.size}""".stripMargin
      dfa

  /** Returns the least number of the transitions that [[toNFAwLA]] makes from the transitions on each character, for
    * each transition of the look-ahead DFA on it.
    *
    * A transition makes the leaves that a matcher explores whichever of them succeed (see [[Branch.minExplored]]), or
    * every leaf with `isUpperBound`.
    */
  private def leastTransitions(isUpperBound: Boolean): Map[A, Long] =
    delta.toSeq
      .collect:
        case ((q1, a), b) if !inputStates.contains(q1) => a -> (if isUpperBound then b.leaves.size else b.minExplored)
      .groupMapReduce(_._1)(_._2.toLong)(_ + _)
      .withDefaultValue(0L)

  /** Converts this into [[NFAwLA]] with the look-ahead DFA, whose state `p` succeeds on the states `statesOf(p)` (see
    * [[toLookAheadDFA]]).
    *
    * With [[inputStates]], a look-ahead that none of them has is of no input, which the result does not have.
    *
    * With `isUpperBound`, the result has every leaf of the transitions, as no look-ahead prunes them, so its paths
    * include every explored path.
    *
    * It throws [[UnsupportedException]] when the result would have `maxNFASize` transitions or more, before building
    * them if their least number tells it (see [[leastTransitions]]).
    */
  def toNFAwLA[P](
      lookAheadDFA: DFA[A, P],
      statesOf: P => Set[Q],
      isUpperBound: Boolean,
      // Parameters:
      maxNFASize: Int
  )(using ctx: Context): NFAwLA[A, Q, P] =
    ctx.interrupt:
      val inputs = lookAheadDFA.stateSet.filter: p =>
        isUpperBound || inputStates.isEmpty || statesOf(p).exists(inputStates.contains)

      val reverseDelta = ctx.interrupt:
        lookAheadDFA.delta
          .filter { case (_, p1) => inputs.contains(p1) }
          .groupMap(_._1._2) { case (p2, _) -> p1 => ctx.interrupt((p1, p2)) }
          .withDefaultValue(Vector.empty)

      def exceed(): Nothing =
        ctx.log("auto: exceed maxNFASize on NFAwLA construction")
        throw new UnsupportedException("NFAwLA size is too large")

      // The size is known to exceed before building, when the least transitions do.
      val least = leastTransitions(isUpperBound)
      if reverseDelta.iterator.map((a, ps) => least(a) * ps.size).sum >= maxNFASize then exceed()

      // The maps of the transitions take most of the time, so they are built after the size is known not to exceed.
      val transitions = Vector.newBuilder[(Q, A, P, P, Seq[Q])]
      var deltaSize = 0
      for ((q1, a) -> b) <- delta if !inputStates.contains(q1) do
        ctx.interrupt:
          for (p1, p2) <- reverseDelta(a) do
            // The ordered NFA has `q1 --(a)-> b`, and the look-ahead DFA has `p1 <-(a)-- p2`.
            // So the result has `(q1, p1) --(a)-> (q2, p2)` exactly when a matcher explores `q2` in `b` while `p2` succeeds.
            val q2s = if isUpperBound then b.leaves else b.explore(statesOf(p2).contains)
            // Most pairs of the look-ahead DFA states have no transition, which the result does not keep.
            if q2s.nonEmpty then
              transitions.addOne((q1, a, p1, p2, q2s))
              deltaSize += q2s.size
              if deltaSize >= maxNFASize then exceed()

      val newAlphabet = Set.newBuilder[(A, P)]
      val newStateSet = Set.newBuilder[(Q, P)]
      val newInits = ctx.interrupt(MultiSet.from(for q <- inits; p <- inputs yield (q, p)))
      val newAcceptSet = ctx.interrupt(for q <- acceptSet yield (q, lookAheadDFA.init))
      val newSourcemap = Map.newBuilder[((Q, P), (A, P), (Q, P)), Seq[SourceLocation]]

      val newDelta = Map.newBuilder[((Q, P), (A, P)), MultiSet[(Q, P)]]
      for (q1, a, p1, p2, q2s) <- transitions.result() do
        ctx.interrupt:
          val qp1 = (q1, p1)
          val ap2 = (a, p2)
          val qp2s = q2s.map((_, p2))
          newDelta.addOne((qp1, ap2) -> MultiSet.from(qp2s))
          for qp2 <- qp2s.distinct; locs <- sourcemap.get((q1, a, qp2._1)) if locs.nonEmpty do
            newSourcemap.addOne((qp1, ap2, qp2) -> locs)

          newAlphabet.addOne(ap2)
          newStateSet.addOne(qp1).addAll(qp2s)

      val nfaWLA = NFAwLA[A, Q, P](
        newAlphabet.result(),
        newStateSet.result(),
        newInits,
        newAcceptSet,
        newDelta.result(),
        lookAheadDFA,
        newSourcemap.result()
      )
      ctx.log:
        s"""|automaton: NFAwLA construction
            |     state size: ${nfaWLA.stateSet.size}
            |  alphabet size: ${nfaWLA.alphabet.size}""".stripMargin
      nfaWLA

  /** Converts to Graphviz format text. */
  def toGraphviz: String =
    import GraphvizFormat.escape

    val sb = new mutable.StringBuilder

    sb.append("digraph {\n")
    sb.append(s"  ${escape("")} [shape=point];\n")
    for (init, i) <- inits.zipWithIndex do sb.append(s"  ${escape("")} -> ${escape(init)} [label=$i];\n")
    for q <- stateSet do sb.append(s"  ${escape(q)} [shape=${if acceptSet.contains(q) then "double" else ""}circle];\n")
    for ((q0, a), b) <- delta; (q1, i) <- b.leaves.zipWithIndex do
      sb.append(s"  ${escape(q0)} -> ${escape(q1)} [label=${escape(s"${i}, ${a}")}];\n")
    sb.append("}")

    sb.result()

/** OrderedNFA types. */
object OrderedNFA:

  /** LookBehind is what [[LookBehindProduct]] needs to count the costs of the inner expressions of look-behinds. */
  final case class LookBehind[A, Q](
      /** The ordered NFA of the inner expressions, which reads the input backward. */
      inner: OrderedNFA[A, Int],
      /** The states of `inner` that succeed on the input read so far, by the states. */
      successSets: Map[Q, Set[Int]],
      /** The initial state of `inner` that a transition into the state tries at the position before the transition. */
      attempts: Map[Q, Int],
      /** The initial states of `inner` that the state tries at the end of the input. */
      attemptsAtEnd: Map[Q, Seq[Int]]
  ):

    /** Renames the states by the injective function. */
    def mapState[R](f: Q => R): LookBehind[A, R] =
      LookBehind(
        inner,
        successSets.map((q, d) => f(q) -> d),
        attempts.map((q, b) => f(q) -> b),
        attemptsAtEnd.map((q, bs) => f(q) -> bs)
      )

    /** Converts the alphabet by the function. */
    def mapAlphabet[B](f: A => B): LookBehind[B, Q] =
      LookBehind(inner.mapAlphabet(f), successSets, attempts, attemptsAtEnd)
