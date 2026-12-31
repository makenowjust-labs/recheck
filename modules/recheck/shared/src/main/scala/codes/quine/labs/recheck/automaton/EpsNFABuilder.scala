package codes.quine.labs.recheck
package automaton

import scala.collection.mutable

import codes.quine.labs.recheck.automaton.BackReferenceExpansion.CaptureUse
import codes.quine.labs.recheck.automaton.EpsNFA.*
import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.exception.UnsupportedException
import codes.quine.labs.resyntax.ast.BacktrackStrategy
import codes.quine.labs.resyntax.ast.SourceLocation
import codes.quine.labs.resyntax.charset.CharSet
import codes.quine.labs.resyntax.charset.ClassSet
import codes.quine.labs.resyntax.charset.UString
import codes.quine.labs.resyntax.dialect.LineTerminatorSet
import codes.quine.labs.resyntax.ir.IRAssertKind
import codes.quine.labs.resyntax.ir.IRBacktrackControl
import codes.quine.labs.resyntax.ir.IRCaseEquivalence
import codes.quine.labs.resyntax.ir.IRCondition
import codes.quine.labs.resyntax.ir.IREmptyIteration
import codes.quine.labs.resyntax.ir.IRLookBehindMatch
import codes.quine.labs.resyntax.ir.IRMatchLoop
import codes.quine.labs.resyntax.ir.IRNode
import codes.quine.labs.resyntax.ir.IRNodeData
import codes.quine.labs.resyntax.ir.IRNotEmpty
import codes.quine.labs.resyntax.ir.IRPattern
import codes.quine.labs.resyntax.ir.IRQuantifier
import codes.quine.labs.resyntax.ir.alphabet.CharKind
import codes.quine.labs.resyntax.ir.alphabet.PatternAlphabet

/** RegExp IR to ε-NFA Compiler. */
object EpsNFABuilder:

  /** Compiles RegExp IR into ε-NFA, which marks the captures of `marks` (see [[CaptureMark]]). */
  def build(
      ir: IRPattern,
      marks: Set[Int],
      // Parameters:
      maxBackReferenceStrings: Int,
      maxNFASize: Int
  )(using ctx: Context): EpsNFA[Int] =
    build(ir, marks, false, maxBackReferenceStrings = maxBackReferenceStrings, maxNFASize = maxNFASize)

  /** Compiles RegExp IR into ε-NFA as [[build]] does, but into one search of a repeated search, which succeeds if it
    * finds a match, with [[EpsNFA.nextSearch]].
    */
  def buildSearch(
      ir: IRPattern,
      marks: Set[Int],
      // Parameters:
      maxBackReferenceStrings: Int,
      maxNFASize: Int
  )(using ctx: Context): EpsNFA[Int] =
    build(ir, marks, true, maxBackReferenceStrings = maxBackReferenceStrings, maxNFASize = maxNFASize)

  private def build(
      ir: IRPattern,
      marks: Set[Int],
      isOneSearch: Boolean,
      // Parameters:
      maxBackReferenceStrings: Int,
      maxNFASize: Int
  )(using ctx: Context): EpsNFA[Int] =
    ctx.interrupt:
      val expanded = BackReferenceExpansion.groups(ir, maxBackReferenceStrings)
      val referred = expanded.getOrElse(Set.empty)
      val tested = BackReferenceExpansion.testedGroups(ir)
      val groups = referred ++ tested.getOrElse(Set.empty)
      val tellsMatchEnd = marks.nonEmpty || ir.notEmpty != IRNotEmpty.Never
      val target = if tellsMatchEnd then withChompTextEndsInMiddle(ir) else ir
      val alphabet = PatternAlphabet.of(target, BackReferenceExpansion.refinements(ir, referred))
      val builder = new EpsNFABuilder(
        target,
        alphabet,
        false,
        false,
        marks ++ groups,
        expandsBackReferences = expanded.isDefined,
        expandsConditionals = tested.isDefined,
        isOneSearch = isOneSearch,
        maxNFASize
      )
      val built = run(builder)
      if builder.captureUses.isEmpty then withoutMarks(built)(builder.innerMarks.contains)
      else
        val expandedNFA = BackReferenceExpansion.expand(
          built,
          builder.captureUses.toMap,
          groups,
          marks,
          referred,
          BackReferenceExpansion.expiringGroups(ir),
          unsetMatchesEmpty = ir.backReference.unsetMatchesEmpty,
          maxNFASize
        )
        withoutMarks(expandedNFA)(s => builder.innerMarks.contains(s.q)).rename

  /** Returns the same pattern with no text end assertion before a final line terminator (e.g. Python's `$`) at an end
    * point, where the ε-NFA would consume the terminator, though the match ends before it.
    */
  private def withChompTextEndsInMiddle(ir: IRPattern): IRPattern =
    val hasChompTextEnd = ir.node.exists:
      case IRNodeData.Assert(_: IRAssertKind.ChompTextEnd) => true
      case _                                               => false
    if hasChompTextEnd then ir.copy(node = IRNode(IRNodeData.Sequence(Seq(ir.node, IRNode(IRNodeData.Empty)))))
    else ir

  /** Returns the ε-NFA without the marks of the states satisfying `p`. */
  private def withoutMarks[Q](nfa: EpsNFA[Q])(p: Q => Boolean): EpsNFA[Q] =
    def drop(tau: Map[Q, Transition[Q]]): Map[Q, Transition[Q]] = tau.map:
      case (q, MarkCapture(_, q1)) if p(q) => q -> Eps(Vector(q1))
      case t                               => t

    nfa.copy(tau = drop(nfa.tau), lookBehind = nfa.lookBehind.map(lb => lb.copy(tau = drop(lb.tau))))

  /** A simplified ε-NFA, the ordered NFA converted from it with the largest steps that a matcher takes on each state
    * for the reads and the look-behinds, and whether their cost bounds the cost of the pattern from above.
    */
  final case class Simplified(
      epsNFA: EpsNFA[Int],
      orderedNFA: OrderedNFA[CharSet, Int],
      stepCounts: Map[Int, Double],
      isUpperBound: Boolean
  )

  /** Compiles RegExp IR into a simplified ε-NFA, which approximates the constructs that `build` does not support, and
    * converts it into an ordered NFA without telling whether a look-around succeeds (see [[EpsNFA.toOrderedNFA]]).
    *
    * With `lookBehindsAsLookAheads`, a look-behind is a look-ahead of its inner expression. It throws
    * [[UnsupportedException]] when the automata would be larger than `maxNFASize`.
    */
  def buildSimplified(
      ir: IRPattern,
      lookBehindsAsLookAheads: Boolean,
      // Parameters:
      maxNFASize: Int
  )(using ctx: Context): Simplified =
    ctx.interrupt:
      val alphabet = PatternAlphabet.of(ir)
      val builder =
        new EpsNFABuilder(ir, alphabet, true, lookBehindsAsLookAheads, Set.empty, false, false, false, maxNFASize)
      val epsNFA = run(builder)
      // The DFA of the look-behinds of the simplified ε-NFA has the single state.
      val orderedNFA = epsNFA.toOrderedNFA(true, maxDFASize = Int.MaxValue, maxNFASize = maxNFASize)
      val index = orderedNFA.stateSet.zipWithIndex.toMap
      val lookBehindSteps = epsNFA.tau.collect:
        case (q, LookBehindAssert(_, init, _)) => q -> builder.lookBehindSteps(init)

      def stepsOf(stop: Stop[Int]): Double = stop match
        case Stop.Read(_, _) => 1
        // An attempt, which allows no next state, is of the look-behind that the state before it tries.
        case Stop.LookBehind(q, allowed) if allowed.nonEmpty => lookBehindSteps(q)
        case _                                               => 0

      val stepCounts = index.map { case ((_, stops, _), i) => i -> stops.leaves.map(stepsOf).sum }
      Simplified(epsNFA, orderedNFA.mapState(index), stepCounts, builder.isUpperBound)

  private def run(builder: EpsNFABuilder)(using ctx: Context): EpsNFA[Int] =
    val epsNFA = builder.build()
    ctx.log:
      s"""|automaton: EpsNFA construction
          |     state size: ${epsNFA.stateSet.size}
          |  alphabet size: ${epsNFA.alphabet.pairs.size}""".stripMargin
    epsNFA

private class EpsNFABuilder(
    private val ir: IRPattern,
    private val alphabet: PatternAlphabet,
    private val isSimplified: Boolean,
    private val lookBehindsAsLookAheads: Boolean,
    /** The indices of the captures that the ε-NFA marks (see [[CaptureMark]]), where the 0th is the whole match. The
      * captures and `\K` in a negative look-around have no marks, since they never take effect. A marked `\K` in the
      * inner expression of a positive look-around is unsupported, and so is a marked capture in a nested look-behind or
      * in a look-behind that the engine matches forward from several starts.
      */
    private val marks: Set[Int],
    private val expandsBackReferences: Boolean,
    private val expandsConditionals: Boolean,
    /** Whether the ε-NFA is of one search of a repeated search. */
    private val isOneSearch: Boolean,
    // Parameters:
    private val maxNFASize: Int
)(using ctx: Context):

  /** Whether the cost of the simplified ε-NFA bounds the cost of the pattern from above. */
  var isUpperBound = true

  /** The states of the ε-transitions standing for the back-references and the conditionals on captures, which
    * [[BackReferenceExpansion.expand]] expands.
    */
  val captureUses: mutable.Map[Int, CaptureUse] = mutable.Map.empty

  /** Whether it takes the longest match, which the simplified ε-NFA does not tell, as it explores every path. */
  private val longestMatch = ir.longestMatch && !isSimplified

  /** How the search repeats, which the simplified ε-NFA does not tell, as its one search starts a match at every
    * position.
    *
    * A repeated search tries a match at most twice at each position, so the cost of the simplified one bounds it.
    */
  private val matchLoop = ir.matchLoop.filterNot(_ => isSimplified)

  /** The loop entered at the begin of each search, for `\G`. */
  private lazy val searchLoop = nextLoop()

  /** The loop entered at the begin of a search after an empty match, for rejecting an empty match there. */
  private lazy val retryLoop = nextLoop()

  /** The loop entered at the begin of each match, for telling an empty match. */
  private lazy val attemptLoop = nextLoop()

  /** Whether a match emptied by `\K` is an empty match, which it is not for `Stop`, as the match advances. */
  private val resetsAttempt = matchLoop.exists(_ != IRMatchLoop.Stop)

  /** A cached result of `IRPattern#needsInputTerminatorDistinction`. */
  private val needsInputTerminatorDistinction = ir.needsInputTerminatorDistinction

  /** A next state counter. */
  private var counterQ = 0

  private val refineCache: mutable.Map[CharSet, Set[(CharSet, CharKind)]] = mutable.Map.empty

  /** Returns a next state number, and throws [[UnsupportedException]] if there are more than `maxNFASize` states. */
  def nextQ(): Int =
    val q = counterQ
    counterQ += 1
    if counterQ > maxNFASize then
      ctx.log("auto: exceed maxNFASize on EpsNFA construction")
      throw new UnsupportedException("EpsNFA size is too large")
    if isBackward then innerStates.add(q)
    path.addOne(q)
    q

  /** The states made on the paths of the node being built, except the inner expressions of the look-arounds and the
    * tests of the atomic groups.
    */
  private var path: mutable.ArrayBuffer[Int] = mutable.ArrayBuffer.empty

  /** Builds with `f`, and returns the states that it makes on the paths too, which are not on the current paths. */
  private def withPath[A](f: => A): (A, Seq[Int]) =
    val saved = path
    path = mutable.ArrayBuffer.empty
    val result = f
    val made = path.toVector
    path = saved
    (result, made)

  /** The largest steps to try each look-behind once, by the initial states of the inner expressions. */
  val lookBehindSteps: mutable.Map[Int, Double] = mutable.Map.empty

  /** The states of the inner expressions of the look-behinds. */
  private val innerStates: mutable.Set[Int] = mutable.Set.empty

  /** The states that the copies for `(*NOTEMPTY)` keep for the inner expressions of the look-behinds, which they share
    * instead.
    */
  private val unusedStates: mutable.Set[Int] = mutable.Set.empty

  /** A next loop counter. */
  private var counterLoop = 0

  /** Returns a next loop number. */
  def nextLoop(): Int =
    val loop = counterLoop
    counterLoop += 1
    loop

  /** A transition function. */
  private val tau: mutable.Map[Int, Transition[Int]] = mutable.Map.empty

  /** A transition function of the inner expressions of the look-behinds. */
  private val innerTau: mutable.Map[Int, Transition[Int]] = mutable.Map.empty

  /** The states of `\K`, each of which has an ε-transition. */
  private val resetMatchStarts: mutable.Set[Int] = mutable.Set.empty

  /** Emits a transition. */
  def emit(t: (Int, Transition[Int])): Unit =
    if isBackward then innerTau.addOne(t) else tau.addOne(t)

  /** Builds EpsNFA for the pattern. */
  def build(): EpsNFA[Int] =
    // The paths of a longest match do not tell where the next search begins.
    if matchLoop.isDefined && longestMatch && !isOneSearch then
      throw new UnsupportedException("longest match in repeated search")

    val start = counterQ
    val (i0, a00) = buildMarkedCapture(0)(buildNode(ir.node))
    val (first0, later0, a0) = rejectEmpty(start, i0, a00)
    val first = beginMatch(first0)
    val later = if later0 == first0 then first else beginMatch(later0)

    val search = if (if isSimplified then ir.startsAfterInputBegin else ir.needsSigmaStarAtBegin) then
      val loop = nextLoop()
      val i1 = nextQ()
      val i2 = nextQ()
      val i3 = nextQ()
      val i4 = nextQ()
      emit(i1 -> Eps(Vector(i4, i2)))
      emit(i2 -> LoopEnter(loop, i3))
      emit(i4 -> LoopExit(loop, first))
      if later == first then emit(i3 -> Consume(alphabet.any, i1))
      else
        // The search after the start enters the other copy of the pattern.
        val j1 = nextQ()
        val j4 = nextQ()
        emit(i3 -> Consume(alphabet.any, j1))
        emit(j1 -> Eps(Vector(j4, i2)))
        emit(j4 -> LoopExit(loop, later))
      i1
    else first

    val nextSearch = matchLoop.filter(_ => isOneSearch).map(buildOneSearch(_, search, first, a0))
    val init = matchLoop match
      case Some(matchLoop) => nextSearch.fold(buildMatchLoop(matchLoop, search, first, a0))(_.afterMatch)
      case None            =>
        // A match succeeds at the end of the pattern whatever follows.
        // The simplified ε-NFA, which has no priorities telling the first success, stops there instead.
        if ir.needsSigmaStarAtEnd && !isSimplified then emit(a0 -> Accept())
        search

    val lookBehind = Option.when(innerStates.nonEmpty)(LookBehind(innerStates.toSet, innerTau.toMap))
    EpsNFA(alphabet, (0 until counterQ).toSet -- innerStates -- unusedStates, init, tau.toMap, lookBehind, nextSearch)

  /** Returns the state beginning a match at the initial state `q` of the pattern. */
  private def beginMatch(q: Int): Int =
    if matchLoop.isEmpty then q
    else
      val i = nextQ()
      emit(i -> MatchBegin(attemptLoop, q))
      i

  /** Builds EpsNFA transitions repeating the search from the end `a0` of the pattern, and returns the initial state.
    *
    * `search` is the initial state of a search, and `attempt` is the one of a match at the begin of the search only.
    *
    * A search that finds no match ends the loop successfully. So nothing after a match fails, and backtracking does not
    * enter the match again.
    */
  private def buildMatchLoop(matchLoop: IRMatchLoop, search: Int, attempt: Int, a0: Int): Int =
    val exit = nextQ()
    emit(exit -> Accept())
    val NextSearch(next, afterEmpty) = buildNextSearch(matchLoop, search, attempt, Some(exit))
    emit(buildMatchEnd(matchLoop, a0) -> IterationEnd(attemptLoop, next, Some(afterEmpty.getOrElse(exit))))
    next

  /** Builds EpsNFA transitions of one search that ends at the end `a0` of the pattern, and returns the initial states,
    * where `search` and `attempt` are the ones of [[buildMatchLoop]].
    */
  private def buildOneSearch(matchLoop: IRMatchLoop, search: Int, attempt: Int, a0: Int): NextSearch[Int] =
    val next = buildNextSearch(matchLoop, search, attempt, None)
    emit(buildMatchEnd(matchLoop, a0) -> Accept())
    next

  /** Builds EpsNFA transitions beginning the next search, which goes to `exit` if it finds no match. */
  private def buildNextSearch(
      matchLoop: IRMatchLoop,
      search: Int,
      attempt: Int,
      exit: Option[Int]
  ): NextSearch[Int] =
    // A search begins with the captures unset, as they are at the begin of one search.
    val unsets = if isOneSearch then Seq.empty else marks.toSeq.sorted

    def begin(loops: Set[Int], choices: Int*): Int =
      val i = nextQ()
      val q = nextQ()
      emit(i -> SearchBegin(loops, q))
      val last = unsets.foldLeft(q): (q, k) =>
        val q1 = nextQ()
        emit(q -> MarkCapture(CaptureMark.Unset(k), q1))
        q1
      emit(last -> Eps(choices.toVector ++ exit))
      i

    def advance(to: Int): Int =
      val i = nextQ()
      emit(i -> Consume(alphabet.any, to))
      i

    val next = begin(Set(searchLoop), search)
    val afterEmpty = matchLoop match
      case IRMatchLoop.Stop                      => None
      case IRMatchLoop.Retry                     => Some(begin(Set(searchLoop, retryLoop), search))
      case IRMatchLoop.RetryAndAdvance           => Some(begin(Set(searchLoop, retryLoop), attempt, advance(next)))
      case IRMatchLoop.Advance(movesSearchStart) =>
        val i = nextQ()
        emit(i -> Eps(Vector(advance(if movesSearchStart then next else begin(Set.empty, search))) ++ exit))
        Some(i)
    NextSearch(next, afterEmpty)

  /** Builds EpsNFA transitions rejecting an empty match after another one, and returns the final state. */
  private def buildMatchEnd(matchLoop: IRMatchLoop, a0: Int): Int = matchLoop match
    case IRMatchLoop.Retry | IRMatchLoop.RetryAndAdvance =>
      val a = nextQ()
      emit(a0 -> IterationEnd(retryLoop, a, None))
      a
    case IRMatchLoop.Stop | IRMatchLoop.Advance(_) => a0

  /** Makes the pattern's states between `start` and the current counter reject an empty match, as PCRE's `(*NOTEMPTY)`
    * and `(*NOTEMPTY_ATSTART)` do, and returns the initial states of the search at the start and after it, and the
    * final state.
    */
  private def rejectEmpty(start: Int, i0: Int, a0: Int): (Int, Int, Int) =
    ir.notEmpty match
      case IRNotEmpty.Never => (i0, i0, a0)
      case notEmpty         =>
        // The states are doubled into a copy before consuming a character and one after it (a product with a 2-state
        // DFA), and only the latter accepts.
        // It keeps the order of the transitions, so the engine backtracks from an empty match as the ε-NFA does from a
        // dead state.
        val end = counterQ
        val shift = end - start
        counterQ += shift
        def moved(q: Int): Int = q + shift
        // The copies share the inner expressions of the look-behinds, which reject nothing.
        unusedStates.addAll((start until end).filter(innerStates.contains).map(moved))

        def retarget(t: Transition[Int], f: Int => Int): Transition[Int] = t match
          case Eps(qs)                             => Eps(qs.map(f))
          case LongestEps(qs)                      => LongestEps(qs.map(f))
          case Assert(kind, q)                     => Assert(kind, f(q))
          case Consume(set, q, loc)                => Consume(set, f(q), loc)
          case LoopEnter(loop, q)                  => LoopEnter(loop, f(q))
          case LoopExit(loop, q)                   => LoopExit(loop, f(q))
          case LookAheadAssert(negative, init, q)  => LookAheadAssert(negative, f(init), f(q))
          case LookBehindAssert(negative, init, q) => LookBehindAssert(negative, init, f(q))
          case AtomicEps(alternatives, last)       =>
            AtomicEps(alternatives.map((test, q) => (f(test), f(q))), f(last))
          case Accept()                     => Accept()
          case MarkCapture(mark, q)         => MarkCapture(mark, f(q))
          case IterationEnd(loop, q, empty) => IterationEnd(loop, f(q), empty.map(f))
          case _: (SearchBegin[Int] | MatchBegin[Int] | AssertSearchBegin[Int]) => t.mapState(f)

        for q <- start until end; t <- tau.get(q) do
          // `\K` returns to the first copy for `(*NOTEMPTY)`, which sees the reported match.
          val reset = notEmpty == IRNotEmpty.Anywhere && resetMatchStarts.contains(q)
          emit(moved(q) -> (if reset then t else retarget(t, moved)))
          for use <- captureUses.get(q) do captureUses(moved(q)) = use
          t match
            case c: Consume[Int] => emit(q -> retarget(c, moved))
            case _               => ()
        emit(a0 -> Eps(Vector.empty))
        // For `(*NOTEMPTY_ATSTART)`, the search after the start begins in the second copy.
        (i0, if notEmpty == IRNotEmpty.AtStart then moved(i0) else i0, moved(a0))

  private def refine(set: CharSet): Set[(CharSet, CharKind)] =
    refineCache.getOrElseUpdate(set, alphabet.refine(set))

  /** Builds a transition consuming one of the pairs. */
  private def consume(chs: Set[(CharSet, CharKind)], loc: Option[SourceLocation]): (Int, Int) =
    val i = nextQ()
    val a = nextQ()
    emit(i -> Consume(chs, a, loc))
    (i, a)

  /** Returns the ε-transition of a choice, which tries every alternative in the pattern of a longest match. */
  private def choice(qs: Seq[Int]): Transition[Int] =
    if longestMatch && !isInNegativeLookAround && !isInPositiveLookAround then LongestEps(qs) else Eps(qs)

  /** Builds an ε-NFA for a choice of the alternatives in the order. */
  private def buildChoice(alternatives: Seq[() => (Int, Int)]): (Int, Int) =
    val ss = alternatives.map(_())
    val i = nextQ()
    emit(i -> choice(ss.map(_._1)))
    val a = nextQ()
    for (_, a0) <- ss do emit(a0 -> Eps(Vector(a)))
    (i, a)

  private def buildSequence(builders: IterableOnce[() => (Int, Int)]): (Int, Int) =
    // A repetition may have so many builders that `maxNFASize` is to stop making them.
    val ss = builders.iterator.map(_()).toVector
    ss
      .reduceLeftOption[(Int, Int)]:
        case ((i1, a1), (i2, a2)) =>
          emit(a1 -> Eps(Vector(i2)))
          (i1, a2)
      .getOrElse(epsilon())

  /** Builds EpsNFA transitions for the node. The result pair is, the first is initial state, and the second is final
    * state of the node.
    */
  def buildNode(node: IRNode): (Int, Int) = ctx.interrupt:
    node.data match
      case IRNodeData.Disjunction(ns)  => buildChoice(ns.map(n => () => buildNode(n)))
      case IRNodeData.Sequence(ns)     => buildSequence(ns.map(n => () => buildNode(n)))
      case IRNodeData.Empty            => epsilon()
      case IRNodeData.Capture(i, _, n) => buildMarkedCapture(i)(buildNode(n))
      case IRNodeData.Repeat(n, q)     => buildRepeat(n, q)
      case IRNodeData.Assert(kind)     => buildAssert(node, kind)
      case IRNodeData.Chars(set)       => consume(refine(set), node.loc.toOption)
      case IRNodeData.Strings(set)     =>
        val loc = node.loc.toOption
        // The strings are tried from the longest, and then the characters.
        val strings = set.strings.toSeq
          .sortBy(-_.length)
          .map: s =>
            () => buildSequence(s.iterator.toSeq.map(c => () => consume(refine(CharSet.single(c)), loc)))
        val chars = Option.when(set.chars.nonEmpty)(() => consume(refine(set.chars), loc))
        buildChoice(strings ++ chars)
      case IRNodeData.ResetMatchStart if ignoresAssertions || isInNegativeLookAround =>
        epsilon()
      case IRNodeData.ResetMatchStart if (marks.contains(0) || resetsAttempt) && isInPositiveLookAround =>
        throw new UnsupportedException("\\K in positive look-around assertion")
      // The marks do not tell a match emptied by `\K` from an empty one, which only ends the repetition.
      case IRNodeData.ResetMatchStart if isOneSearch && matchLoop.contains(IRMatchLoop.Stop) =>
        throw new UnsupportedException("\\K in contiguous repeated search")
      case IRNodeData.ResetMatchStart =>
        val (i, a0) = (nextQ(), nextQ())
        // `\K` begins the reported match again.
        emit(i -> (if marks.contains(0) then MarkCapture(CaptureMark.Begin(0), a0) else Eps(Vector(a0))))
        resetMatchStarts.add(i)
        if resetsAttempt then
          val a = nextQ()
          emit(a0 -> MatchBegin(attemptLoop, a))
          (i, a)
        else (i, a0)
      case IRNodeData.BacktrackControl(_: IRBacktrackControl.Mark) => epsilon()
      case IRNodeData.BacktrackControl(_) if isSimplified          => epsilon()
      case IRNodeData.BacktrackControl(_) => throw new UnsupportedException("backtracking control verb")
      case IRNodeData.Conditional(IRCondition.Captured(indices), yes, no) if expandsConditionals =>
        val (i, a) = buildChoice(Seq(() => buildNode(yes), () => buildNode(no)))
        captureUses(i) = CaptureUse.Test(indices)
        (i, a)
      case IRNodeData.Conditional(condition, yes, no) => buildNode(conditionalChoice(condition, yes, no))
      case IRNodeData.LookAhead(negative, n)          =>
        // In the inner expression of a look-behind, this is a nested look-behind of the reversed inner expression.
        val wasInNestedLookBehind = isInNestedLookBehind
        isInNestedLookBehind = isBackward
        val ((i0, a0), _) = withPath(buildInLookAround(negative)(buildNode(n)))
        isInNestedLookBehind = wasInNestedLookBehind
        val i = nextQ()
        val a = nextQ()
        emit(i -> LookAheadAssert(negative, i0, a))
        emit(a0 -> Accept())
        (i, a)
      case IRNodeData.NonAtomicLookAhead(n) if isSimplified =>
        // Backtracking into it tries the continuation again for each match of the inner expression, which the cost of
        // the atomic one does not count.
        isUpperBound = false
        buildNode(node.copy(data = IRNodeData.LookAhead(false, n)))
      case IRNodeData.NonAtomicLookAhead(_) => throw new UnsupportedException("look-ahead assertion")
      case IRNodeData.LookBehind(negative, n, _) if lookBehindsAsLookAheads =>
        // It reads the input after the position instead of the one before.
        isUpperBound = false
        buildNode(node.copy(data = IRNodeData.LookAhead(negative, n)))
      case IRNodeData.LookBehind(negative, n, matching) =>
        validateLookBehindInner(n, matching)
        // Matching forward from several starts may find another first success than matching backward, which sets other
        // captures (e.g. after `aa`, Java's `(?<=(a??)(a|aa))` sets the second to `aa`, not `a`).
        val isMarked = n.captureRange.exists((min, max) => (min to max).exists(marks.contains))
        val hasSeveralStarts = matching match
          case IRLookBehindMatch.Forward(starts, _) => starts.exists(r => r.min != r.max)
          case IRLookBehindMatch.Backward           => false
        if !negative && isMarked && hasSeveralStarts then
          throw new UnsupportedException("capture in look-behind assertion matched forward")
        val wasBackward = isBackward
        isBackward = true
        val ((i0, a0), _) = withPath(buildInLookAround(negative)(buildNode(reverseLookBehindInner(n))))
        emit(a0 -> Accept())
        isBackward = wasBackward
        if isSimplified then lookBehindSteps(i0) = ir.lookBehindStepCount(node)
        val i = nextQ()
        val a = nextQ()
        emit(i -> LookBehindAssert(negative, i0, a))
        (i, a)
      case IRNodeData.NonAtomicLookBehind(n, matching) if isSimplified =>
        isUpperBound = false
        buildNode(node.copy(data = IRNodeData.LookBehind(false, n, matching)))
      case IRNodeData.NonAtomicLookBehind(_, _) => throw new UnsupportedException("look-behind assertion")
      case IRNodeData.Atomic(n)                 => buildAtomic(n)
      case IRNodeData.BackReference(indices, eq, _) if expandsBackReferences =>
        val i = nextQ()
        val a = nextQ()
        emit(i -> Eps(Vector(a)))
        captureUses(i) = CaptureUse.Reference(indices, eq)
        (i, a)
      case IRNodeData.BackReference(indices, equivalence, _) if isSimplified =>
        // It matches the strings equivalent to what the groups matched, which their bodies need not match.
        if equivalence != IRCaseEquivalence.Identity then isUpperBound = false
        buildBackReference(indices)
      case IRNodeData.BackReference(_, _, _)                         => throw new UnsupportedException("back-reference")
      case IRNodeData.Unsupported(_) | IRNodeData.UnsupportedFlag(_) =>
        throw new UnsupportedException(node.unsupportedMessage)

  /** Returns the choice that a conditional is: the assertion followed by the yes-branch and its negation followed by
    * the no-branch, or the two branches for a conditional on a capture in the simplified ε-NFA.
    */
  private def conditionalChoice(condition: IRCondition, yes: IRNode, no: IRNode): IRNode =
    def choice(assertion: Boolean => IRNodeData): IRNode =
      def branch(negated: Boolean, n: IRNode): IRNode =
        IRNode(IRNodeData.Sequence(Vector(IRNode(assertion(negated)), n)))
      IRNode(IRNodeData.Disjunction(Vector(branch(false, yes), branch(true, no))))
    condition match
      case IRCondition.LookAhead(negative, n) => choice(negated => IRNodeData.LookAhead(negative != negated, n))
      case IRCondition.LookBehind(negative, n, matching) =>
        choice(negated => IRNodeData.LookBehind(negative != negated, n, matching))
      case IRCondition.Captured(_) if isSimplified => IRNode(IRNodeData.Disjunction(Vector(yes, no)))
      case IRCondition.Captured(_)                 => throw new UnsupportedException("conditional")

  /** The bodies of the capture groups by the indices. */
  private lazy val captureBodies: Map[Int, Seq[IRNode]] =
    ir.node.collect { case IRNodeData.Capture(index, _, n) => (index, n) }.groupMap(_._1)(_._2)

  /** The indices of the groups whose bodies are being built for a back-reference. */
  private var referredIndices: Set[Int] = Set.empty

  /** Whether the builder builds the assertions and `\K` as ε, in a referred group for a back-reference. */
  private var ignoresAssertions = false

  /** Builds EpsNFA transitions for a back-reference to the indices in the simplified ε-NFA, which is a choice of the
    * groups' bodies without assertions and the empty string.
    */
  private def buildBackReference(indices: Seq[Int]): (Int, Int) =
    // A back-reference in the group it refers to would copy the group endlessly.
    if indices.exists(referredIndices.contains) then
      isUpperBound = false
      epsilon()
    else
      // A back-reference matches a string that one of the groups matched, or the empty string for an unset group.
      // The assertions in the group held where it matched, but they need not hold here.
      // The IR has no body for a group in a skipped branch (e.g. PCRE's `(?(DEFINE)(a))`), which is always unset.
      val bodies = for index <- indices; n <- captureBodies.getOrElse(index, Seq.empty) yield () =>
        val (oldReferred, oldIgnores) = (referredIndices, ignoresAssertions)
        referredIndices = referredIndices ++ indices
        ignoresAssertions = true
        val built = buildNode(if isBackward then reverseLookBehindInner(n) else n)
        referredIndices = oldReferred
        ignoresAssertions = oldIgnores
        built
      buildChoice(bodies :+ (() => epsilon()))

  /** Whether the builder builds the inner expression of a negative look-around, which may be in a positive one. */
  private var isInNegativeLookAround = false

  /** Whether the builder builds the inner expression of a positive look-around, which may be in a negative one. */
  private var isInPositiveLookAround = false

  /** Whether the builder builds the inner expression of a look-behind in that of another look-behind. */
  private var isInNestedLookBehind = false

  /** The marked captures that hold the node being built. */
  private var openCaptures = Set.empty[Int]

  /** The states marking a capture in another one of the same index (e.g. .NET's `(?<x>a(?<x>b)c)`), which sets it again
    * at its end. Only [[BackReferenceExpansion.expand]] reads the inner one.
    */
  val innerMarks: mutable.Set[Int] = mutable.Set.empty

  /** Builds EpsNFA transitions marking the begin and the end of the `i`-th capture around `build`, if it is marked. */
  private def buildMarkedCapture(i: Int)(build: => (Int, Int)): (Int, Int) =
    // A negative look-around succeeds only when its inner expression fails, which leaves no capture set.
    if !marks.contains(i) || isInNegativeLookAround then build
    else if isInNestedLookBehind then throw new UnsupportedException("capture in nested look-behind assertion")
    else
      // The inner expression of a look-behind reads the input backward, so it meets the end of a capture first.
      val (first, last) =
        if isBackward then (CaptureMark.End(i), CaptureMark.Begin(i)) else (CaptureMark.Begin(i), CaptureMark.End(i))
      val before = nextQ()
      val outerCaptures = openCaptures
      openCaptures += i
      val (i0, a0) = build
      openCaptures = outerCaptures
      if outerCaptures.contains(i) then innerMarks ++= Seq(before, a0)
      val after = nextQ()
      emit(before -> MarkCapture(first, i0))
      emit(a0 -> MarkCapture(last, after))
      (before, after)

  /** Builds the inner expression of a look-around, which is negative with `negative`. */
  private def buildInLookAround(negative: Boolean)(build: => (Int, Int)): (Int, Int) =
    val (wasInNegative, wasInPositive) = (isInNegativeLookAround, isInPositiveLookAround)
    if negative then isInNegativeLookAround = true else isInPositiveLookAround = true
    val built = build
    isInNegativeLookAround = wasInNegative
    isInPositiveLookAround = wasInPositive
    built

  /** Builds EpsNFA transitions for an atomic group.
    *
    * A choice of the group tries the alternatives in order, and commits to the first one that reaches the end of the
    * group ([[AtomicEps]]). The test of an alternative is its state in a copy of the paths of the group, which ends
    * with an [[Accept]] at the end of the group, and which only the [[AtomicEps]] refer to. The last alternative has no
    * test, since it fails within the group anyway if it does not reach the end.
    */
  private def buildAtomic(n: IRNode): (Int, Int) =
    val ((i0, a0), groupPath) = withPath(buildNode(n))
    path.addAll(groupPath)
    val transitions = if isBackward then innerTau else tau
    val (test, _) = withPath(groupPath.map(q => q -> nextQ()).toMap)
    for q <- groupPath do
      // The copy of `\K` resets the reported match too (see `rejectEmpty`).
      if resetMatchStarts.contains(q) then resetMatchStarts.add(test(q))
      for use <- captureUses.get(q) do captureUses(test(q)) = use
      // The copy shares the inner expressions of the look-arounds and the tests of the nested atomic groups.
      val t = transitions.get(q) match
        case Some(Eps(qs))                              => Eps(qs.map(test))
        case Some(Assert(kind, q1))                     => Assert(kind, test(q1))
        case Some(Consume(set, q1, loc))                => Consume(set, test(q1), loc)
        case Some(LoopEnter(loop, q1))                  => LoopEnter(loop, test(q1))
        case Some(LoopExit(loop, q1))                   => LoopExit(loop, test(q1))
        case Some(LookAheadAssert(negative, init, q1))  => LookAheadAssert(negative, init, test(q1))
        case Some(LookBehindAssert(negative, init, q1)) => LookBehindAssert(negative, init, test(q1))
        case Some(AtomicEps(alternatives, last))        =>
          AtomicEps(alternatives.map((t, q1) => (t, test(q1))), test(last))
        // A test only tells whether the group ends, so it stops at its first success.
        case Some(LongestEps(qs)) => Eps(qs.map(test))
        // The tests set no captures, which the alternatives set.
        case Some(MarkCapture(_, q1))            => Eps(Vector(test(q1)))
        case Some(IterationEnd(loop, q1, empty)) => IterationEnd(loop, test(q1), empty.map(test))
        case Some(t: (SearchBegin[Int] | MatchBegin[Int] | AssertSearchBegin[Int])) => t.mapState(test)
        // `a0` is the end of the group, which has no transition yet.
        case Some(Accept()) | None => Accept()
      emit(test(q) -> t)
    for q <- groupPath do
      val alternatives = transitions.get(q) match
        // The captures decide the branch of a conditional, so it has no alternative.
        case _ if captureUses.contains(q) => Seq.empty
        case Some(Eps(qs))                => qs
        case Some(LongestEps(qs))         => qs
        case _                            => Seq.empty
      if alternatives.size > 1 then emit(q -> AtomicEps(alternatives.init.map(q1 => (test(q1), q1)), alternatives.last))
    (i0, a0)

  /** Builds EpsNFA transitions for a repetition.
    *
    * `x{n,}` is built as `n - 1` copies of `x` and `x+`, and `x{n,m}` as `n` copies of `x` and `m - n` optional ones,
    * where skipping one skips the rest.
    *
    * An iteration matching the empty string fails or ends the repetition as the dialect tells (see
    * [[IREmptyIteration]]). The ε-loop of an unbounded repetition fails without a check.
    */
  private def buildRepeat(n: IRNode, q: IRQuantifier): (Int, Int) =
    val empty =
      if !n.canMatchEmpty then IREmptyIteration.Ignore
      else
        q match
          case _: IRQuantifier.Unbounded => ir.emptyIteration.unbounded
          case _                         => ir.emptyIteration.bounded
    // An empty iteration ending the repetition goes to `exit`.
    val exit = empty match
      case IREmptyIteration.ExitOptional | IREmptyIteration.ExitFromMin | IREmptyIteration.ExitAll => Some(nextQ())
      case IREmptyIteration.Ignore | IREmptyIteration.Reject                                       => None
    // Where the `k`-th of the `min` mandatory iterations goes if it is empty, if it ends the repetition.
    def mandatoryEnd(k: Int, min: Int, exact: Boolean): Option[Int] =
      empty match
        case IREmptyIteration.ExitAll                               => exit
        case IREmptyIteration.ExitFromMin if !exact && k == min - 1 => exit
        case _                                                      => None

    def mandatory(min: Int, count: Int, exact: Boolean): Iterator[() => (Int, Int)] =
      Iterator.range(0, count).map(k => () => buildIteration(n, mandatoryEnd(k, min, exact).map(Some(_))))

    val (i, a) = q match
      case IRQuantifier.Unbounded(0, strategy)   => buildStar(n, strategy, exit)
      case IRQuantifier.Unbounded(min, strategy) =>
        buildSequence(
          mandatory(min, min - 1, false) ++
            Iterator(() => buildPlus(n, strategy, mandatoryEnd(min - 1, min, false), exit))
        )
      case IRQuantifier.Exact(m)                    => buildSequence(mandatory(m, m, true))
      case IRQuantifier.Bounded(min, max, strategy) =>
        val optionalEnd = empty match
          case IREmptyIteration.Ignore => None
          case IREmptyIteration.Reject => Some(None)
          case _                       => Some(exit)
        buildSequence(
          mandatory(min, min, false) ++ Iterator(() => buildOptionalIterations(n, max - min, strategy, optionalEnd))
        )
    exit match
      case Some(e) =>
        emit(a -> Eps(Vector(e)))
        (i, e)
      case None => (i, a)

  /** Builds EpsNFA transitions for an iteration of a repetition, which unsets the marked captures in it first if each
    * iteration resets them.
    *
    * With `empty`, the iteration is checked: if it is empty, it goes to the state of `empty`, or fails without one.
    */
  private def buildIteration(n: IRNode, empty: Option[Option[Int]]): (Int, Int) =
    val unsets =
      if !ir.captures.resetsEachIteration || isInNegativeLookAround then Seq.empty
      else n.captureRange.toSeq.flatMap((min, max) => (min to max).filter(marks.contains))
    val (i0, a0) =
      if unsets.isEmpty then buildNode(n)
      else
        val i = nextQ()
        val (i0, a0) = buildNode(n)
        val last = unsets.init.foldLeft(i): (q, k) =>
          val q1 = nextQ()
          emit(q -> MarkCapture(CaptureMark.Unset(k), q1))
          q1
        emit(last -> MarkCapture(CaptureMark.Unset(unsets.last), i0))
        (i, a0)
    empty match
      case None        => (i0, a0)
      case Some(empty) =>
        val loop = nextLoop()
        val i = nextQ()
        val a = nextQ()
        emit(i -> LoopEnter(loop, i0))
        emit(a0 -> IterationEnd(loop, a, empty))
        (i, a)

  /** Builds EpsNFA transitions for `x*`, whose empty iteration goes to `end` if it is given. */
  private def buildStar(n: IRNode, strategy: BacktrackStrategy, end: Option[Int]): (Int, Int) =
    //      +---------------------+
    //      |                     |
    //  (i)-+->(i2)->[i0-->a0]-+  +->(a1)->(a)
    //   ^                     |
    //   +---------------------+
    val (i0, a0) = buildIteration(n, None)
    val loop = nextLoop()
    val i = nextQ()
    val i2 = nextQ()
    val a1 = nextQ()
    val a = nextQ()
    val t = if strategy == BacktrackStrategy.Lazy then Vector(a1, i2) else Vector(i2, a1)
    emit(i -> choice(t))
    emit(i2 -> LoopEnter(loop, i0))
    emit(a0 -> end.fold(Eps(Vector(i)))(e => IterationEnd(loop, i, Some(e))))
    emit(a1 -> LoopExit(loop, a))
    (i, a)

  /** Builds EpsNFA transitions for `x+`, whose empty first iteration goes to `first` and empty later one goes to
    * `later` if they are given.
    */
  private def buildPlus(n: IRNode, strategy: BacktrackStrategy, first: Option[Int], later: Option[Int]): (Int, Int) =
    // +----(i1)---+
    // |           |
    // +->[i-->a0]-+->(a1)->(a)
    val (i, a0) = buildIteration(n, None)
    val loop = nextLoop()
    val i1 = nextQ()
    val a1 = nextQ()
    val a = nextQ()
    val t = if strategy == BacktrackStrategy.Lazy then Vector(a1, i1) else Vector(i1, a1)
    val (entry, checked) = first match
      case None    => (i, a0)
      case Some(e) =>
        val firstLoop = nextLoop()
        val entry = nextQ()
        val checked = nextQ()
        emit(entry -> LoopEnter(firstLoop, i))
        emit(a0 -> IterationEnd(firstLoop, checked, Some(e)))
        (entry, checked)
    later match
      case None    => emit(checked -> choice(t))
      case Some(e) =>
        val next = nextQ()
        emit(checked -> IterationEnd(loop, next, Some(e)))
        emit(next -> choice(t))
    emit(i1 -> LoopEnter(loop, i))
    emit(a1 -> LoopExit(loop, a))
    (entry, a)

  /** Builds EpsNFA transitions for `count` optional iterations, each checked with `empty` (see [[buildIteration]]). */
  private def buildOptionalIterations(
      n: IRNode,
      count: Int,
      strategy: BacktrackStrategy,
      empty: Option[Option[Int]]
  ): (Int, Int) =
    //     +----------------------+
    //     |        v
    // (i)-+->[i0-->a0]->[rest]->(a)
    val iterations = Iterator.fill(count)(buildIteration(n, empty)).toVector
    val (last, a) = iterations.last
    def optional(i0: Int): Int =
      val i = nextQ()
      val t = if strategy == BacktrackStrategy.Lazy then Vector(a, i0) else Vector(i0, a)
      emit(i -> choice(t))
      i

    val i = iterations.init.foldRight(optional(last)):
      case ((i0, a0), ri) =>
        emit(a0 -> Eps(Vector(ri)))
        optional(i0)
    (i, a)

  /** The line terminator sets that the character kinds tell, in the order of the bits. */
  private val kindLineTerminators = PatternAlphabet.kindLineTerminators(ir)

  /** The word sets that the character kinds tell, in the order of the bits. */
  private val wordSets = PatternAlphabet.wordSets(ir)

  /** The word marks that the character kinds tell, in the order of the bits. */
  private val wordMarks = PatternAlphabet.wordMarks(ir)

  /** The text end assertions before a final line terminator that are not at an end point. */
  private val chompTextEndsInMiddle = ir.chompTextEndsInMiddle.toSet

  private def buildAssert(node: IRNode, kind: IRAssertKind): (Int, Int) =
    def atomic(t: LineTerminatorSet): Boolean = t.crlf == LineTerminatorSet.CRLF.Atomic

    def plain(t: LineTerminatorSet): Boolean = t.crlf == LineTerminatorSet.CRLF.Ignored

    def boundary(kind: AssertKind): (Int, Int) = if needsInputTerminatorDistinction then assert(kind) else epsilon()

    kind match
      case IRAssertKind.LineBegin(t, atEnd) =>
        assert(AssertKind.LineBegin(kindLineTerminators.indexOf(t), atEnd, !plain(t) && !t.chars(0x0a), atomic(t)))
      case IRAssertKind.LineEnd(t) =>
        assert(AssertKind.LineEnd(kindLineTerminators.indexOf(t), !plain(t) && !t.chars(0x0d), atomic(t)))
      case IRAssertKind.TextBegin                                               => boundary(AssertKind.TextBegin)
      case IRAssertKind.TextEnd                                                 => boundary(AssertKind.TextEnd)
      case IRAssertKind.ChompTextEnd(t) if chompTextEndsInMiddle.contains(node) =>
        assert(AssertKind.ChompTextEnd(kindLineTerminators.indexOf(t), !plain(t), atomic(t)))
      case IRAssertKind.ChompTextEnd(t) =>
        // At an end point, it is the end after an optional line terminator.
        val chars = CharSet.of(t.chars.toSeq*)
        val single = Option.when(chars.nonEmpty)(() => consume(refine(chars), None))
        val crlf = Option.when(!plain(t)): () =>
          buildSequence(
            Seq(() => consume(refine(CharSet.single(0x0d)), None), () => consume(refine(CharSet.single(0x0a)), None))
          )
        val terminator = buildChoice(Seq(() => epsilon()) ++ single ++ crlf)
        val end = boundary(AssertKind.TextEnd)
        emit(terminator._2 -> Eps(Vector(end._1)))
        if atomic(t) then
          val guard = assert(AssertKind.NotBetweenCRLF)
          emit(guard._2 -> Eps(Vector(terminator._1)))
          (guard._1, end._2)
        else (terminator._1, end._2)
      case IRAssertKind.WordBoundary(w)        => assert(AssertKind.WordBoundary(wordSets.indexOf(w)))
      case IRAssertKind.NotWordBoundary(w)     => assert(AssertKind.NotWordBoundary(wordSets.indexOf(w)))
      case IRAssertKind.MarkWordBoundary(w, m) =>
        assert(AssertKind.MarkWordBoundary(wordSets.indexOf(w), wordMarks.indexOf(m)))
      case IRAssertKind.NotMarkWordBoundary(w, m) =>
        assert(AssertKind.NotMarkWordBoundary(wordSets.indexOf(w), wordMarks.indexOf(m)))
      case IRAssertKind.NotBetweenCRLF                                   => assert(AssertKind.NotBetweenCRLF)
      case IRAssertKind.SearchBegin if ignoresAssertions || isSimplified => epsilon()
      case IRAssertKind.SearchBegin if isBackward                        =>
        throw new UnsupportedException("assertion in look-behind assertion")
      case IRAssertKind.SearchBegin =>
        val i = nextQ()
        val a = nextQ()
        emit(i -> AssertSearchBegin(searchLoop, a))
        (i, a)

  private def assert(kind: AssertKind): (Int, Int) =
    val inLookBehind = isBackward && !kind.looksOnlyAtKinds
    if ignoresAssertions || (inLookBehind && isSimplified) then epsilon()
    else if inLookBehind then throw new UnsupportedException("assertion in look-behind assertion")
    else
      val i = nextQ()
      val a = nextQ()
      emit(i -> Assert(kind, a))
      (i, a)

  /** Whether the builder builds the inner expression of a look-behind, which reads the input backward. */
  private var isBackward = false

  /** Reverses the inner expression of a look-behind, so that its ε-NFA reads the input backward.
    *
    * A nested look-behind assertion reads the input in the same direction as the inner expression, so it is a
    * look-ahead assertion of the reversed one.
    *
    * It throws [[UnsupportedException]] on a look-ahead assertion in the inner expression, which is ε in the simplified
    * ε-NFA.
    */
  private def reverseLookBehindInner(node: IRNode): IRNode = ctx.interrupt:
    // An engine may match the inner expression forward from its starts (Java, PCRE, Perl and Python).
    // That succeeds exactly when matching it backward does, because the starts are those of its widths.
    node.data match
      case IRNodeData.Disjunction(ns) => node.copy(data = IRNodeData.Disjunction(ns.map(reverseLookBehindInner)))
      case IRNodeData.Sequence(ns)    => node.copy(data = IRNodeData.Sequence(ns.reverse.map(reverseLookBehindInner)))
      case IRNodeData.Capture(i, name, n) => node.copy(data = IRNodeData.Capture(i, name, reverseLookBehindInner(n)))
      case IRNodeData.Atomic(n)           => node.copy(data = IRNodeData.Atomic(reverseLookBehindInner(n)))
      case IRNodeData.Repeat(n, q)        => node.copy(data = IRNodeData.Repeat(reverseLookBehindInner(n), q))
      case IRNodeData.Strings(set)        =>
        val strings = set.strings.map(s => UString.from(s.iterator.toSeq.reverse))
        node.copy(data = IRNodeData.Strings(ClassSet(set.chars, strings)))
      case IRNodeData.LookAhead(_, _) | IRNodeData.NonAtomicLookAhead(_) if isSimplified =>
        // The cost of its inner expression, which reads the input forward, is lost.
        isUpperBound = false
        node.copy(data = IRNodeData.Empty)
      case IRNodeData.LookAhead(_, _) => throw new UnsupportedException("look-ahead assertion in look-behind assertion")
      case IRNodeData.LookBehind(negative, n, matching) =>
        validateLookBehindInner(n, matching)
        node.copy(data = IRNodeData.LookAhead(negative, reverseLookBehindInner(n)))
      case IRNodeData.NonAtomicLookBehind(n, _) if isSimplified =>
        isUpperBound = false
        node.copy(data = IRNodeData.LookAhead(false, reverseLookBehindInner(n)))
      case IRNodeData.Conditional(condition, yes, no) => reverseLookBehindInner(conditionalChoice(condition, yes, no))
      case _                                          => node

  /** Throws [[UnsupportedException]] unless the automaton checker supports the inner expression of a look-behind that
    * the engine matches as `matching`.
    *
    * An inner expression matched forward with an unbounded repetition (e.g. Java's `(?<=a*b)`) or an atomic group, or
    * one that may match fewer characters than its starts tell, is unsupported, except in the simplified ε-NFA.
    */
  private def validateLookBehindInner(n: IRNode, matching: IRLookBehindMatch): Unit =
    // The engine tries it from each start in turn, which no backward path of the reversed one counts.
    // Its cost at a position is bounded if the inner expression is.
    // An atomic group finds a different first success forward than backward.
    // For example, `(?<=(?>a|ab)c)` succeeds backward after `abc`, but not forward.
    def hasUnsupported: Boolean = n.exists:
      case IRNodeData.Repeat(_, _: IRQuantifier.Unbounded) => true
      case IRNodeData.Atomic(_)                            => true
      case _                                               => false
    val unsupported = matching match
      case IRLookBehindMatch.Backward                 => false
      case IRLookBehindMatch.Forward(_, mayBeShorter) => mayBeShorter || hasUnsupported
    if unsupported then
      if isSimplified then isUpperBound = false
      else throw new UnsupportedException("look-behind assertion matched forward")

  private def epsilon(): (Int, Int) =
    val i = nextQ()
    (i, i)
