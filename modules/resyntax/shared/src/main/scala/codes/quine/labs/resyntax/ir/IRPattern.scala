package codes.quine.labs.resyntax.ir

import scala.annotation.tailrec

import codes.quine.labs.resyntax.ast.BacktrackStrategy
import codes.quine.labs.resyntax.ast.SourceLocation
import codes.quine.labs.resyntax.charset.CaseMapping
import codes.quine.labs.resyntax.charset.CharSet
import codes.quine.labs.resyntax.charset.FullCaseFolding
import codes.quine.labs.resyntax.charset.UChar
import codes.quine.labs.resyntax.charset.UString
import codes.quine.labs.resyntax.charset.UnitMode
import codes.quine.labs.resyntax.dialect.LineTerminatorSet
import codes.quine.labs.resyntax.ir.IRNodeData.*

/** IRPattern is a whole pattern in the internal representation. */
final case class IRPattern(
    /** The root node. */
    node: IRNode,
    /** The largest capture index, or `0` without captures. */
    captureCount: Int,
    /** The groups that capture, in the order of the source, with the ones that never run, which the node lacks (e.g. in
      * PCRE's `(?(DEFINE)...)`).
      */
    captureGroups: Seq[IRCaptureGroup],
    /** The indices of the captures that the back-references, the calls and the tests in the source refer to, with the
      * ones that the node lacks (e.g. of `(?=(a))\1`, which is an atomic group).
      */
    referredCaptures: Seq[Int],
    /** How back-references behave in the dialect. */
    backReference: IRBackReferenceSemantics,
    /** How backtracking treats the captures in the dialect. */
    captures: IRCaptureSemantics,
    /** How repetitions handle an iteration matching the empty string in the dialect. */
    emptyIteration: IREmptyIterationSemantics,
    /** Where the backtracking control verbs act in the dialect. */
    backtrackControl: IRBacktrackControlSemantics,
    /** Whether a match starts only at the starting position (JavaScript `y`, PCRE `A`, and the usages `PrefixMatch`,
      * `FullMatch` and `ContiguousMatchLoop`).
      */
    anchored: Boolean,
    /** Whether a search takes the longest match at a start position, as POSIX does, instead of the first one
      * (Boost.Regex's and python-regex's `p`).
      *
      * The engine still tries every path at the position, and returns the first of the longest matches. A look-around
      * and an atomic group still take the first match of their body.
      */
    longestMatch: Boolean,
    /** The unit of the input, which the character sets of the nodes consist of. */
    unitMode: UnitMode,
    /** Where an empty match is rejected (PCRE's `(*NOTEMPTY)` and `(*NOTEMPTY_ATSTART)`). */
    notEmpty: IRNotEmpty,
    /** How the search repeats from the end of the last match (the usages `MatchLoop` and `ContiguousMatchLoop`), or
      * `None` for one search.
      */
    matchLoop: Option[IRMatchLoop]
):

  /** The characters of the input, which the character sets of the nodes are subsets of. */
  def universe: CharSet = unitMode.universe

  /** Returns the size of the pattern, which counts a repetition as its copies (e.g. `a{2,3}` is `4`). */
  def size: Int =
    def loop(node: IRNode): Int = node.data match
      case Disjunction(ns)                          => ns.map(loop).sum + ns.size - 1
      case Sequence(ns)                             => ns.map(loop).sum
      case Empty                                    => 0
      case Capture(_, _, n)                         => loop(n)
      case Atomic(n)                                => loop(n)
      case Repeat(n, IRQuantifier.Exact(m))         => loop(n) * m
      case Repeat(n, IRQuantifier.Unbounded(m, _))  => loop(n) * Math.max(m, 1) + 1
      case Repeat(n, IRQuantifier.Bounded(m, l, _)) => loop(n) * l + (l - m)
      case LookAhead(_, n)                          => loop(n) + 1
      case LookBehind(_, n, _)                      => loop(n) + 1
      case NonAtomicLookAhead(n)                    => loop(n) + 1
      case NonAtomicLookBehind(n, _)                => loop(n) + 1
      case Conditional(_, _, _)                     => node.children.map(loop).sum + 1
      case _                                        => 1

    loop(node)

  /** Returns the sum of the counts of the repetitions other than `*`, `+` and `?` (e.g. `{2,3}` counts `3`). */
  def repeatCount: Int = node.collect { case Repeat(_, q) => IRPattern.countOf(q) }.sum

  /** Returns an upper bound of the steps to match the pattern on an input as long as a path of it reads, where an
    * unbounded repetition iterates the least times, or once.
    */
  def stepCount: Double =
    val steps = newStepCounter().stepsOf(node)
    if startsAfterInputBegin then steps * (width + 1) else steps

  /** Returns an upper bound of the steps to match the look-behind of the pattern from a position, which is infinite if
    * they may grow with the input.
    */
  def lookBehindStepCount(lookBehind: IRNode): Double =
    if IRPattern.mayReadAnyLength(lookBehind) then Double.PositiveInfinity else newStepCounter().stepsOf(lookBehind)

  private lazy val captureNodes: Map[Int, Seq[IRNode]] =
    node.collect { case Capture(i, _, n) => i -> n }.groupMap(_._1)(_._2)

  /** Returns a new counter, whose cache threads must not share. */
  private def newStepCounter(): IRStepCounter = new IRStepCounter(captureNodes, backReference.choice)

  /** Returns the largest number of the characters that a path of the pattern reads, including the ones in look-arounds,
    * where an unbounded repetition iterates the least times, or once.
    */
  def width: Double = newStepCounter().widthOf(node)

  /** Returns the pattern where repetitions become `*` or `+` from the largest count (the later first on a tie), until
    * the sum of the counts of the rest is below `maxCount`, which has every path of this pattern.
    */
  def approximateRepeats(maxCount: Int): IRPattern = replaceRepeats(maxCount)((_, q, _) => IRPattern.approximate(q))

  /** Returns the pattern where the repetitions that [[approximateRepeats]] changes iterate once instead (or at most
    * once), when they are in no unbounded repetition and their bodies have none nor a back-reference.
    */
  def flattenRepeats(maxCount: Int): IRPattern = replaceRepeats(maxCount): (n, q, inLoop) =>
    // An unbounded repetition enters a repetition in it again and again, so its counts count on a string of any length.
    val loops = inLoop || IRPattern.mayReadAnyLength(n)
    if loops then IRPattern.approximate(q) else IRPattern.once(q)

  /** Returns the pattern without the repetition of any character at its end, and the end assertions after it (e.g.
    * `.*$` with the `s` flag).
    *
    * A longest-match pattern keeps its tail, since the matching tries every path of it.
    */
  def dropUniversalTail: IRPattern =
    def isEnd(node: IRNode): Boolean = node.data match
      case Assert(IRAssertKind.TextEnd | _: IRAssertKind.LineEnd | _: IRAssertKind.ChompTextEnd) => true
      case _                                                                                     => false
    // The node without the tail on every path to its end, or `None` if a path has none.
    def drop(node: IRNode): Option[IRNode] = node.data match
      case Repeat(IRNode(Chars(set), _), IRQuantifier.Unbounded(0, _)) if set == universe =>
        Some(node.copy(data = Empty))
      case Capture(i, name, n) =>
        drop(n).map(n => node.copy(data = Capture(i, name, n)))
      case Sequence(ns) =>
        val rest = ns.reverse.dropWhile(isEnd).reverse
        rest.lastOption.flatMap(drop).map(last => node.copy(data = Sequence(rest.init :+ last)))
      case Disjunction(ns) =>
        val dropped = ns.map(drop)
        Option.when(dropped.nonEmpty && dropped.forall(_.isDefined))(node.copy(data = Disjunction(dropped.flatten)))
      case _ => None

    if longestMatch then this else drop(node).fold(this)(node => copy(node = node))

  /** Returns the pattern where the quantifiers of repetitions are replaced from the largest count (the later first on a
    * tie), until the sum of the counts of the rest is below `maxCount`.
    */
  private def replaceRepeats(maxCount: Int)(replace: (IRNode, IRQuantifier, Boolean) => IRQuantifier): IRPattern =
    // The counts of the repetitions in the pre-order, with whether each stays.
    // A repetition whose body can match the empty string stays, since an empty iteration of `+` ends it.
    // A repetition in a look-behind stays, since a look-behind matched forward starts where the counts tell.
    def repeats(node: IRNode, inLookBehind: Boolean): Seq[(Int, Boolean)] =
      val here = node.data match
        case Repeat(n, q) => Seq((IRPattern.countOf(q), inLookBehind || n.canMatchEmpty))
        case _            => Seq.empty
      val children = node.data match
        case LookBehind(_, n, _)                                   => Seq((n, true))
        case NonAtomicLookBehind(n, _)                             => Seq((n, true))
        case Conditional(IRCondition.LookBehind(_, n, _), yes, no) =>
          Seq((n, true), (yes, inLookBehind), (no, inLookBehind))
        case _ => node.children.map((_, inLookBehind))
      here ++ children.flatMap((n, inLookBehind) => repeats(n, inLookBehind))

    val counts = repeats(node, false).toIndexedSeq
    val stays = counts.collect { case (count, true) => count }.sum
    val order = counts.indices.filter(i => !counts(i)._2 && counts(i)._1 > 0).sortBy(i => (counts(i)._1, i))
    val sums = order.scanLeft(stays)((sum, i) => sum + counts(i)._1).tail
    val approximated = order.zip(sums).dropWhile(_._2 < maxCount).map(_._1).toSet

    var index = -1
    // `inLoop` tells whether the node is in an unbounded repetition, which `replace` takes with a repetition.
    def loop(node: IRNode, inLoop: Boolean): IRNode =
      val data = node.data match
        case Repeat(n, q) =>
          index += 1
          val q1 = if approximated.contains(index) then replace(n, q, inLoop) else q
          Repeat(loop(n, inLoop || q.isInstanceOf[IRQuantifier.Unbounded]), q1)
        case Disjunction(ns)                   => Disjunction(ns.map(loop(_, inLoop)))
        case Sequence(ns)                      => Sequence(ns.map(loop(_, inLoop)))
        case Atomic(n)                         => Atomic(loop(n, inLoop))
        case LookAhead(negative, n)            => LookAhead(negative, loop(n, inLoop))
        case LookBehind(negative, n, matching) => LookBehind(negative, loop(n, inLoop), matching)
        case Capture(i, name, n)               => Capture(i, name, loop(n, inLoop))
        case NonAtomicLookAhead(n)             => NonAtomicLookAhead(loop(n, inLoop))
        case NonAtomicLookBehind(n, matching)  => NonAtomicLookBehind(loop(n, inLoop), matching)
        case Conditional(condition, yes, no)   =>
          val c = condition match
            case IRCondition.LookAhead(negative, n)            => IRCondition.LookAhead(negative, loop(n, inLoop))
            case IRCondition.LookBehind(negative, n, matching) =>
              IRCondition.LookBehind(negative, loop(n, inLoop), matching)
            case captured: IRCondition.Captured => captured
          Conditional(c, loop(yes, inLoop), loop(no, inLoop))
        case data => data
      node.copy(data = data)

    copy(node = loop(node, false))

  /** Checks whether the pattern has no unbounded repetition, nor an unsupported node, which may be a recursion. */
  def isBounded: Boolean =
    !node.exists:
      case Repeat(_, _: IRQuantifier.Unbounded) => true
      case _: Unsupported                       => true
      case _                                    => false

  /** Checks whether the steps to match the pattern are bounded on the strings of any length. */
  def isStepBounded: Boolean = isBounded && !startsAfterInputBegin

  /** Checks whether the pattern has a begin or end assertion (e.g. `^`, `$` or `\A`). */
  def existsLineAssertion: Boolean =
    node.exists:
      case Assert(kind) => kind.isBegin || kind.isEnd
      case _            => false

  /** Checks whether a begin assertion (resp. an end assertion) is placed not at a begin point (resp. an end point).
    *
    * The end of an atomic group is not an end point, since the group takes its first path that succeeds, and an end
    * assertion in it decides which path that is.
    */
  def existsLineAssertionInMiddle: Boolean =
    def loop(isBegin: Boolean, isEnd: Boolean, node: IRNode): Boolean =
      node.data match
        case Disjunction(ns) => ns.exists(loop(isBegin, isEnd, _))
        case Sequence(ns)    =>
          ns.indices.exists(i => loop(isBegin && i == 0, isEnd && i == ns.size - 1, ns(i)))
        case Capture(_, _, n)       => loop(isBegin, isEnd, n)
        case Atomic(n)              => loop(isBegin, false, n)
        case Repeat(n, _)           => loop(false, false, n)
        case Assert(k) if k.isBegin => !isBegin
        case Assert(k) if k.isEnd   => !isEnd
        case _                      => node.children.exists(loop(false, false, _))

    loop(true, true, node)

  /** Checks whether a begin assertion is placed at every begin point. */
  def everyBeginPointIsLineBegin: Boolean = everyBeginPointIs(_.isBegin)

  /** Checks whether no begin assertion is placed at every begin point. */
  def everyBeginPointIsNotLineBegin: Boolean = everyBeginPointIs(!_.isBegin, true)

  /** Checks whether an end assertion is placed at every end point. */
  def everyEndPointIsLineEnd: Boolean = everyEndPointIs(_.isEnd)

  /** Checks whether no end assertion is placed at every end point. */
  def everyEndPointIsNotLineEnd: Boolean = everyEndPointIs(!_.isEnd, true)

  /** Checks whether an assertion satisfying `p` is placed at every begin point.
    *
    * A node other than an assertion is regarded as `otherwise`.
    */
  def everyBeginPointIs(p: IRAssertKind => Boolean, otherwise: Boolean = false): Boolean =
    def loop(node: IRNode): Boolean = node.data match
      case Disjunction(ns)  => ns.forall(loop)
      case Sequence(ns)     => ns.headOption.exists(loop)
      case Capture(_, _, n) => loop(n)
      case Atomic(n)        => loop(n)
      case Assert(k)        => p(k)
      case _                => otherwise

    loop(node)

  /** Checks whether an assertion satisfying `p` is placed at every end point.
    *
    * A node other than an assertion, which an atomic group is too, is regarded as `otherwise`.
    */
  def everyEndPointIs(p: IRAssertKind => Boolean, otherwise: Boolean = false): Boolean =
    def loop(node: IRNode): Boolean = node.data match
      case Disjunction(ns)  => ns.forall(loop)
      case Sequence(ns)     => ns.lastOption.exists(loop)
      case Capture(_, _, n) => loop(n)
      case Assert(k)        => p(k)
      case _                => otherwise

    loop(node)

  /** Returns the distinct line terminators of the line assertions and the text end assertions. */
  def assertionLineTerminators: Seq[LineTerminatorSet] =
    node
      .collect:
        case Assert(IRAssertKind.LineBegin(t, _)) => t
        case Assert(IRAssertKind.LineEnd(t))      => t
        case Assert(IRAssertKind.ChompTextEnd(t)) => t
      .distinct

  /** Returns the text end assertions before a final line terminator (e.g. Python's `$`) not at an end point.
    *
    * No end point of a repeated search is at the end of the matching, and the end of an atomic group is not an end
    * point (see [[existsLineAssertionInMiddle]]).
    */
  def chompTextEndsInMiddle: Seq[IRNode] =
    def loop(isEnd: Boolean, node: IRNode): Seq[IRNode] =
      node.data match
        case Disjunction(ns) => ns.flatMap(loop(isEnd, _))
        case Sequence(ns)    =>
          val last = ns.size - 1
          ns.zipWithIndex.flatMap((n, i) => loop(isEnd && i == last, n))
        case Capture(_, _, n)                     => loop(isEnd, n)
        case Assert(_: IRAssertKind.ChompTextEnd) => if isEnd then Seq.empty else Seq(node)
        case _                                    => node.children.flatMap(loop(false, _))

    loop(matchLoop.isEmpty, node)

  /** Checks whether the pattern has a line assertion (`^` or `$` with `m`), which tells line terminators. */
  def needsLineTerminatorDistinction: Boolean =
    node.exists:
      case Assert(_: IRAssertKind.LineBegin | _: IRAssertKind.LineEnd) => true
      case _                                                           => false

  /** Checks whether the begin and the end of the input need to be told from the other positions. */
  def needsInputTerminatorDistinction: Boolean =
    // When `^` or `$` exists and `m` flags is enabled, then the pattern needs input terminator distinction too.
    if needsLineTerminatorDistinction then return true
    // When there is no line assertion, then the pattern does not need input terminator distinction.
    if !existsLineAssertion then return false
    // When the search repeats, then a begin point (resp. an end point) may not be at the begin (resp. the end) of the input.
    if matchLoop.isDefined then return true
    // When line assertion appears in middle part of the pattern, then the pattern needs input terminator distinction.
    if existsLineAssertionInMiddle then return true

    // When line begin (resp. end) assertion appears at every begin (resp. end) point with consistency, then the pattern needs input terminator distinction.
    (!everyBeginPointIsLineBegin && !everyBeginPointIsNotLineBegin) || (!everyEndPointIsLineEnd && !everyEndPointIsNotLineEnd)

  /** Checks whether a match may start after the begin of the search, as if the pattern began with `.*?`. */
  def needsSigmaStarAtBegin: Boolean =
    !anchored && !everyBeginPointIs(kind => kind == IRAssertKind.TextBegin || kind == IRAssertKind.SearchBegin)

  /** Checks whether a match may start after the begin of the input, by one search or by a repeated one. */
  def startsAfterInputBegin: Boolean =
    needsSigmaStarAtBegin || matchLoop.isDefined && !everyBeginPointIs(_ == IRAssertKind.TextBegin)

  /** Checks whether a match may end before the end of the input, as if the pattern ended with `.*?`. */
  def needsSigmaStarAtEnd: Boolean =
    matchLoop.isDefined || !everyEndPointIs:
      case IRAssertKind.TextEnd | _: IRAssertKind.ChompTextEnd => true
      case _                                                   => false

  /** Returns the parts of the pattern, which are the strings of two or more literal characters in a row.
    *
    * A literal character is a set of one character or of the case variants of one character, and stands for its first
    * character.
    */
  def parts: Set[UString] =
    @tailrec
    def extract(ns: Seq[IRNode], parts: Set[UString] = Set.empty): Set[UString] =
      if ns.isEmpty then parts
      else
        val (literals, rest) = ns.span(IRPattern.literalOf(_).isDefined)
        val part = UString.from(literals.flatMap(IRPattern.literalOf).map(_.head))
        val newParts = parts ++ (if part.length > 1 then Set(part) else Set.empty)
        extract(rest.dropWhile(IRPattern.literalOf(_).isEmpty), newParts)

    def loop(node: IRNode): Set[UString] = node.data match
      case Sequence(ns) => extract(ns) ++ ns.flatMap(loop).toSet
      case _            => node.children.flatMap(loop).toSet

    loop(node)

  /** Returns the locations where the engine starts to read the pattern: the ones of the nodes that read characters,
    * with a run of literal characters in a sequence (see [[parts]]) as the ones of its `partSize` characters read
    * first.
    *
    * The engine reads such a run from its first character, or from its last one in a look-behind matched backward.
    */
  def readStartLocations(partSize: Int): Set[SourceLocation] =
    def isBackward(matching: IRLookBehindMatch): Boolean = matching == IRLookBehindMatch.Backward

    @tailrec
    def extract(ns: Seq[IRNode], back: Boolean, starts: Set[SourceLocation] = Set.empty): Set[SourceLocation] =
      if ns.isEmpty then starts
      else
        val (literals, rest) = ns.span(IRPattern.literalOf(_).isDefined)
        val firsts = if back then literals.takeRight(partSize) else literals.take(partSize)
        val (others, next) = rest.span(IRPattern.literalOf(_).isEmpty)
        extract(next, back, starts ++ firsts.flatMap(_.loc.toOption) ++ others.flatMap(loop(_, back)))

    def loop(node: IRNode, back: Boolean): Set[SourceLocation] = node.data match
      case Sequence(ns)                                   => extract(ns, back)
      case Chars(_) | Strings(_) | BackReference(_, _, _) => node.loc.toOption.toSet
      case LookAhead(_, n)                                => loop(n, false)
      case NonAtomicLookAhead(n)                          => loop(n, false)
      case LookBehind(_, n, matching)                     => loop(n, isBackward(matching))
      case NonAtomicLookBehind(n, matching)               => loop(n, isBackward(matching))
      case Conditional(condition, yes, no)                =>
        val inCondition = condition match
          case IRCondition.LookAhead(_, n)            => loop(n, false)
          case IRCondition.LookBehind(_, n, matching) => loop(n, isBackward(matching))
          case IRCondition.Captured(_)                => Set.empty[SourceLocation]
        inCondition ++ loop(yes, back) ++ loop(no, back)
      case _ => node.children.flatMap(loop(_, back)).toSet

    loop(node, false)

  /** Returns the locations of the nodes that read characters in an unbounded repeat nested in another one (e.g. the one
    * of `a` in `(?:a*b)*`, but not the one of `b`).
    */
  def nestedRepeatLocations: Set[SourceLocation] =
    def loop(node: IRNode, depth: Int): Set[SourceLocation] = node.data match
      case Chars(_) | Strings(_) | BackReference(_, _, _) => if depth >= 2 then node.loc.toOption.toSet else Set.empty
      case Repeat(n, IRQuantifier.Unbounded(_, _))        => loop(n, depth + 1)
      case _                                              => node.children.flatMap(loop(_, depth)).toSet

    loop(node, 0)

  /** Returns the sets of the literal characters, each of which is one character or the case variants of one. */
  def literalSets: Set[CharSet] =
    node.collect { case Chars(set) if IRPattern.isOneCharUpToCase(set) => set }.toSet

  /** Returns the runs of literal characters (see [[literalSets]]) that every match reads, with the least number of the
    * characters that it reads around them.
    */
  def requiredLiterals: IRRequiredLiterals =
    @tailrec
    def sequence(ns: Seq[IRNode], literals: IRRequiredLiterals = IRRequiredLiterals.empty): IRRequiredLiterals =
      if ns.isEmpty then literals
      else
        val (run, rest) = ns.span(IRPattern.literalOf(_).isDefined)
        if run.isEmpty then sequence(ns.tail, literals ++ loop(ns.head))
        else sequence(rest, literals ++ IRRequiredLiterals.of(run.flatMap(IRPattern.literalOf)))

    def repeat(node: IRNode, count: Int): IRRequiredLiterals =
      if count <= 0 then IRRequiredLiterals.empty
      else
        val literals = loop(node)
        literals ++ IRRequiredLiterals.ofSize(literals.size * (count - 1L))

    def shortest(sizes: Seq[Int]): IRRequiredLiterals =
      IRRequiredLiterals.ofSize(sizes.minOption.getOrElse(0).toLong)

    def loop(node: IRNode): IRRequiredLiterals = node.data match
      case Sequence(ns)            => sequence(ns)
      case Disjunction(ns)         => shortest(ns.map(loop(_).size))
      case Conditional(_, yes, no) => shortest(Seq(yes, no).map(loop(_).size))
      case Strings(set)            =>
        shortest(set.strings.toSeq.map(_.length) ++ Option.when(!set.chars.isEmpty)(1))
      case Chars(_) =>
        IRPattern.literalOf(node).fold(IRRequiredLiterals.ofSize(1))(set => IRRequiredLiterals.of(Seq(set)))
      case Capture(_, _, n)                         => loop(n)
      case Atomic(n)                                => loop(n)
      case Repeat(n, IRQuantifier.Exact(m))         => repeat(n, m)
      case Repeat(n, IRQuantifier.Unbounded(m, _))  => repeat(n, m)
      case Repeat(n, IRQuantifier.Bounded(m, _, _)) => repeat(n, m)
      case _                                        => IRRequiredLiterals.empty

    val accepts = node.exists:
      case BacktrackControl(IRBacktrackControl.Accept) => true
      case _                                           => false
    if accepts then IRRequiredLiterals.empty else loop(node)

object IRPattern:

  /** Checks whether the node has an unbounded repetition, a back-reference or an unsupported node. */
  private def mayReadAnyLength(node: IRNode): Boolean =
    node.exists:
      case Repeat(_, _: IRQuantifier.Unbounded) => true
      case _: BackReference                     => true
      case _: Unsupported                       => true
      case _                                    => false

  /** Returns the count of a repetition other than `*`, `+` and `?`, or `0` for them. */
  private def countOf(q: IRQuantifier): Int = q match
    case IRQuantifier.Exact(m)            => m
    case IRQuantifier.Unbounded(0 | 1, _) => 0
    case IRQuantifier.Unbounded(min, _)   => min
    case IRQuantifier.Bounded(0, 1, _)    => 0
    case IRQuantifier.Bounded(_, max, _)  => max

  /** Returns `*` for a repetition that may be skipped, and `+` for the others. */
  private def approximate(q: IRQuantifier): IRQuantifier = q match
    case IRQuantifier.Exact(_)                  => IRQuantifier.Unbounded(1, BacktrackStrategy.Greedy)
    case IRQuantifier.Unbounded(_, strategy)    => IRQuantifier.Unbounded(1, strategy)
    case IRQuantifier.Bounded(min, _, strategy) => IRQuantifier.Unbounded(min.min(1), strategy)

  /** Returns the quantifier of one iteration, or of at most one for a repetition that may be skipped, where the
    * iterations above a least count stay as `+`.
    */
  private def once(q: IRQuantifier): IRQuantifier = q match
    case IRQuantifier.Exact(_)                => IRQuantifier.Exact(1)
    case IRQuantifier.Unbounded(_, strategy)  => IRQuantifier.Unbounded(1, strategy)
    case IRQuantifier.Bounded(0, _, strategy) => IRQuantifier.Bounded(0, 1, strategy)
    case IRQuantifier.Bounded(_, _, _)        => IRQuantifier.Exact(1)

  /** Returns the set of the node if it is a literal character (see [[IRPattern.literalSets]]). */
  private def literalOf(node: IRNode): Option[CharSet] = node.data match
    case Chars(set) if isOneCharUpToCase(set) => Some(set)
    case _                                    => None

  /** Checks whether the set is one character or the case variants of one character, as a literal is. */
  private def isOneCharUpToCase(set: CharSet): Boolean =
    set.nonEmpty && (set.size == 1 || {
      val c = CharSet.single(set.head)
      val variants = CaseMapping.SimpleFold.closure(c) union CaseMapping.SimpleUpper.closure(c) union
        CaseMapping.SimpleLower.closure(c)
      set.subsetOf(variants)
    })

/** IRNotEmpty is where an empty match is rejected, which makes the engine backtrack further.
  *
  * The match is the reported one, which starts at the last `\K`.
  */
sealed abstract class IRNotEmpty extends Product with Serializable

object IRNotEmpty:

  /** Never rejects no match. */
  case object Never extends IRNotEmpty

  /** Anywhere rejects an empty match at any position (PCRE's `(*NOTEMPTY)`, Boost.Regex's `match_not_null`). */
  case object Anywhere extends IRNotEmpty

  /** AtStart rejects an empty match at the start of the search (PCRE's `(*NOTEMPTY_ATSTART)`, Boost.Regex's
    * `match_not_initial_null`).
    */
  case object AtStart extends IRNotEmpty

/** IRMatchLoop is how a repeated search goes on after an empty match, which differs among dialects.
  *
  * After a match that is not empty, the next search starts at the end of the match.
  */
enum IRMatchLoop:

  /** Stop ends the loop (the usage `ContiguousMatchLoop`). */
  case Stop

  /** Retry searches from the same position for a match that is not empty there (Boost.Regex, Perl, Python and
    * python-regex).
    */
  case Retry

  /** RetryAndAdvance tries a match that is not empty only at the same position, and then searches from the next
    * character (PHP).
    */
  case RetryAndAdvance

  /** Advance searches from the next character, where `\G` matches only with `movesSearchStart` (JavaScript and Ruby
    * move it, and .NET, ICU and Java do not).
    */
  case Advance(movesSearchStart: Boolean)

/** IRBackReferenceSemantics is how back-references behave, which differs among dialects.
  *
  * With `unsetMatchesEmpty`, a reference to a capture that is not set matches the empty string (JavaScript); otherwise,
  * it fails (the others). `choice` is how a reference with more than one index chooses the capture.
  */
final case class IRBackReferenceSemantics(unsetMatchesEmpty: Boolean, choice: IRBackReferenceChoice)

/** IRCaptureSemantics is how backtracking treats the captures, which differs among dialects. */
final case class IRCaptureSemantics(
    /** Whether each iteration of a repetition resets the captures in it (JavaScript). */
    resetsEachIteration: Boolean,
    /** Whether backtracking keeps the captures of the failed matching instead of restoring them (Perl). */
    keptOnBacktracking: Boolean,
    /** Whether the captures in an atomic group or a look-around keep their values over backtracking once it matches
      * (Boost.Regex and Java).
      */
    heldAfterAtomicMatch: Boolean,
    /** Whether the captures in an iteration that has nothing to backtrack to also do so (Java). */
    heldAfterIteration: Boolean,
    /** Whether the captures that keep their values also do so in the matching at the later start positions (Java). */
    heldOverStarts: Boolean,
    /** Whether a negative look-around condition restores the captures in it, as a negative look-around does (.NET). */
    restoredByNegativeCondition: Boolean,
    /** The value of a capture from where it opens until it closes, which back-references and capture tests in it see.
      */
    open: IROpenCapture,
    /** Whether a capture test before the end of the tested capture in the pattern is approximate, as the engine sees
      * the end of the capture of the failed matching there (Ruby).
      */
    approximatesUnclosedTest: Boolean,
    /** Whether a capture test in the tested capture is approximate out of repetitions, for the same reason (Python). */
    approximatesUnrepeatedOpenTest: Boolean,
    /** Whether `\K` in a look-behind before the position where the match is tried sets the start of the match to that
      * position (Ruby).
      */
    startsFromAttempt: Boolean
)

/** IROpenCapture is the value of a capture while it is open. */
enum IROpenCapture:

  /** Previous is the value before it opens. */
  case Previous

  /** PreviousNotBefore is the value before it opens, unless the value ends before the position where it opens (Python).
    */
  case PreviousNotBefore

  /** Unset is no value (Ruby). */
  case Unset

/** IREmptyIterationSemantics is how repetitions handle an iteration matching the empty string, which differs among
  * dialects.
  */
final case class IREmptyIterationSemantics(
    /** The handling in an unbounded repetition (e.g. `*`). */
    unbounded: IREmptyIteration,
    /** The handling in a bounded repetition, including an exact one (e.g. `?` and `{2}`). */
    bounded: IREmptyIteration,
    /** Whether an optional iteration that changes a capture that a back-reference refers to is not empty, even if it
      * does not advance (python-regex). An unbounded repetition counts it only if its body has a back-reference.
      */
    countsReferencedCaptures: Boolean,
    /** Whether the handling of an iteration that has a capture is approximate, as whether it is empty depends on the
      * capture (Ruby).
      */
    approximatesCaptures: Boolean
):

  /** Checks whether an optional iteration of the repetition of `body` that changes a referenced capture is not empty.
    */
  def countsCaptures(body: IRNode, quantifier: IRQuantifier): Boolean =
    countsReferencedCaptures && (quantifier match
      case _: IRQuantifier.Unbounded =>
        body.exists:
          case _: IRNodeData.BackReference => true
          case _                           => false
      case _ => true)

/** IREmptyIteration is how a repetition handles an iteration matching the empty string. */
enum IREmptyIteration:

  /** Ignore handles it as the others (PCRE's bounded repetition, which repeats copies of the node). */
  case Ignore

  /** Reject fails an optional one (JavaScript). */
  case Reject

  /** ExitOptional ends the repetition with an optional one (Python, python-regex and Ruby). */
  case ExitOptional

  /** ExitFromMin ends the repetition with the last mandatory one or an optional one (.NET, PCRE and Perl). */
  case ExitFromMin

  /** ExitAll ends the repetition with any one, even before the minimum (Boost.Regex, and Java's `Loop`). */
  case ExitAll

/** IRBacktrackControlSemantics is where the backtracking control verbs act, which differs among dialects. */
final case class IRBacktrackControlSemantics(
    /** Whether `(*THEN)` in a look-around or a condition takes the alternation outside it, instead of ending at it
      * (Perl).
      */
    thenPassesAssertions: Boolean,
    /** Whether `(*ACCEPT)` in an atomic group ends only the group, which the engine runs as a sub-match (Perl). */
    acceptEndsAtomic: Boolean
)

/** IRBackReferenceChoice is how a back-reference with more than one index chooses the capture. */
sealed abstract class IRBackReferenceChoice extends Product with Serializable

object IRBackReferenceChoice:

  /** FirstSet uses the first index whose capture is set (JavaScript, PCRE, Perl). */
  case object FirstSet extends IRBackReferenceChoice

  /** LastMatching tries the indices from the last, and uses the first one whose capture is set and matches, without
    * backtracking to the others (Ruby).
    */
  case object LastMatching extends IRBackReferenceChoice

/** IRBackReferenceFolding is how a case-insensitive back-reference compares the capture with the input. */
sealed abstract class IRBackReferenceFolding extends Product with Serializable

object IRBackReferenceFolding:

  /** Simple compares the capture and the input character by character with the case equivalence. */
  case object Simple extends IRBackReferenceFolding

  /** Full compares the full case foldings of the capture and the input, which must end at the end of a character of
    * both (Perl and Ruby, e.g. `(ß)\1` matches `"ßss"`, but `(s)\1` does not match `"sß"`).
    *
    * A folding of a character to several characters counts only if all its code values are `minFoldedValue` or more;
    * otherwise, the character keeps its other folding (`minFoldedValue` is `0x80` under `aa`, and `0x100` under `l`).
    * Without `foldsDottedCapitalI`, `İ` (U+0130) keeps its other folding too (python-regex).
    */
  final case class Full(minFoldedValue: Int, foldsDottedCapitalI: Boolean) extends IRBackReferenceFolding:

    /** Returns the folding of a character to several characters, if any. */
    def fold(c: UChar): Option[UString] =
      Some(FullCaseFolding(c)).filter: key =>
        key.length >= 2 && key.iterator.forall(_ >= minFoldedValue) && (foldsDottedCapitalI || c != 0x130)
