package codes.quine.labs.recheck
package automaton

import scala.collection.mutable

import codes.quine.labs.recheck.automaton.EpsNFA.*
import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.exception.UnsupportedException
import codes.quine.labs.recheck.vm.HeldCaptureAnalyzer
import codes.quine.labs.resyntax.charset.CharSet
import codes.quine.labs.resyntax.ir.IRBackReferenceChoice
import codes.quine.labs.resyntax.ir.IRBackReferenceFolding
import codes.quine.labs.resyntax.ir.IRCaseEquivalence
import codes.quine.labs.resyntax.ir.IRCondition
import codes.quine.labs.resyntax.ir.IRNode
import codes.quine.labs.resyntax.ir.IRNodeData
import codes.quine.labs.resyntax.ir.IRNotEmpty
import codes.quine.labs.resyntax.ir.IROpenCapture
import codes.quine.labs.resyntax.ir.IRPattern
import codes.quine.labs.resyntax.ir.IRQuantifier

/** BackReferenceExpansion expands the back-references to the groups of finite languages and the conditionals on
  * captures into an exact ε-NFA, whose states record what the groups captured.
  *
  * The referred groups' characters are the atoms of the alphabet by themselves (see [[refinements]]), so the captured
  * value is the characters themselves, and a back-reference reads the same characters up to its case equivalence.
  */
object BackReferenceExpansion:

  /** CaptureUse is how a state of the ε-NFA uses the captures. */
  enum CaptureUse:

    /** Reference reads what the first set one of the groups captured, up to the case equivalence. */
    case Reference(indices: Seq[Int], equivalence: IRCaseEquivalence)

    /** Test goes to the first state of its choice if one of the groups is set, or to the second one. */
    case Test(indices: Seq[Int])

  /** Returns the groups that the back-references of the pattern refer to, if every back-reference is expanded, or
    * `None`.
    *
    * A back-reference is expanded if the referred groups match at most `maxBackReferenceStrings` strings together, and
    * neither look-arounds nor atomic groups hold them, which would carry the captures to where the states do not.
    * Neither does the pattern have a look-behind, nor `(*NOTEMPTY)`, and the dialect restores the captures on
    * backtracking (not Perl, nor the ones that Java holds after an iteration), chooses the first set group of a name
    * (not Ruby), and compares character by character (not the full case folding). Where whether an iteration is empty
    * depends on the groups in it (python-regex and Ruby), which the states do not tell, no repetition that may match
    * the empty string holds the groups.
    */
  def groups(ir: IRPattern, /* Parameters: */ maxBackReferenceStrings: Int): Option[Set[Int]] =
    val refs = ir.node.collect { case IRNodeData.BackReference(indices, eq, folding) => (indices, eq, folding) }
    if refs.isEmpty then return Some(Set.empty)
    val unsupported = ir.node.exists:
      case _: IRNodeData.LookBehind | _: IRNodeData.NonAtomicLookBehind => true
      case IRNodeData.Conditional(_: IRCondition.LookBehind, _, _)      => true
      case _                                                            => false
    if unsupported || ir.captures.keptOnBacktracking || ir.notEmpty != IRNotEmpty.Never then return None
    val choosesFirst = ir.backReference.choice == IRBackReferenceChoice.FirstSet
    if refs.exists((indices, _, folding) =>
        folding != IRBackReferenceFolding.Simple || (indices.distinct.size > 1 && !choosesFirst)
      )
    then return None

    val groups = refs.flatMap(_._1).toSet
    val bodies = plainCaptures(ir.node)
    if !groups.forall(bodies.contains) || !arePlain(ir.node, groups) then return None
    if HeldCaptureAnalyzer.onMatch(ir).exists(groups.contains) then return None
    val dependsOnCaptures =
      ir.emptyIteration.countsReferencedCaptures || ir.emptyIteration.approximatesCaptures
    if dependsOnCaptures && hasEmptyRepeatedGroup(ir.node, groups) then return None
    val sizes = for g <- groups.toSeq yield
      val eq = equivalenceOf(ir, g)
      bodies(g)
        .map(sizeOf(_, eq, maxBackReferenceStrings))
        .foldLeft(Option(1.0)): (acc, size) =>
          for a <- acc; s <- size yield a + s
    val total = sizes.foldLeft(Option(1.0))((acc, size) => for a <- acc; s <- size yield a * s)
    Option.when(total.exists(_ <= maxBackReferenceStrings))(groups)

  /** Returns the groups that the conditionals of the pattern test, if every one of them is expanded, or `None`.
    *
    * A conditional is expanded if no look-behind holds it, neither look-arounds nor atomic groups hold the tested
    * groups, and the dialect restores the captures on backtracking (not Perl). Where a test before the end of the
    * tested group and an empty iteration with the group are approximate (Ruby), no conditional is in or before the
    * group that it tests, and no repetition that may match the empty string holds the groups. Where a test in the
    * tested group is approximate out of repetitions (Python), a repetition holds every group that has a conditional on
    * itself.
    */
  def testedGroups(ir: IRPattern): Option[Set[Int]] =
    val groups = tests(ir.node).toSet
    if groups.isEmpty then return Some(groups)
    val lookBehinds = ir.node.collect:
      case IRNodeData.LookBehind(_, n, _)                                => n
      case IRNodeData.NonAtomicLookBehind(n, _)                          => n
      case IRNodeData.Conditional(IRCondition.LookBehind(_, n, _), _, _) => n
    def hasForwardTest: Boolean =
      val capturesAndTests = ir.node.collect:
        case IRNodeData.Capture(i, _, _)                                 => Left(i)
        case IRNodeData.Conditional(IRCondition.Captured(indices), _, _) => Right(indices)
      val following = mutable.Set.empty[Int]
      capturesAndTests.reverseIterator.exists:
        case Left(i) =>
          following.add(i)
          false
        case Right(indices) => indices.exists(following.contains)

    def hasUnrepeatedOpenTest: Boolean =
      val repeated = ir.node.collect { case IRNodeData.Repeat(n, _) => openTests(n) }.flatten.toSet
      !openTests(ir.node).subsetOf(repeated)

    val unsupported = ir.captures.keptOnBacktracking || lookBehinds.exists(tests(_).nonEmpty) ||
      (ir.captures.approximatesUnclosedTest && (openTests(ir.node).nonEmpty || hasForwardTest)) ||
      (ir.captures.approximatesUnrepeatedOpenTest && hasUnrepeatedOpenTest) ||
      (ir.emptyIteration.approximatesCaptures && hasEmptyRepeatedGroup(ir.node, groups))
    Option.when(!unsupported && arePlain(ir.node, groups))(groups)

  /** Returns the groups that expire where they open, if they end before there: the ones having a conditional on
    * themselves, which only sees it (Python).
    */
  def expiringGroups(ir: IRPattern): Set[Int] =
    if ir.captures.open == IROpenCapture.PreviousNotBefore then openTests(ir.node) else Set.empty

  /** The groups that the conditionals in the node test. */
  private def tests(node: IRNode): Seq[Int] =
    node.collect { case IRNodeData.Conditional(IRCondition.Captured(indices), _, _) => indices }.flatten

  /** The groups that have a conditional on themselves. */
  private def openTests(node: IRNode): Set[Int] =
    node.collect { case IRNodeData.Capture(i, _, n) if tests(n).contains(i) => i }.toSet

  /** Tests whether no look-around or atomic group holds a capture of the groups, which may share an index. */
  private def arePlain(node: IRNode, groups: Set[Int]): Boolean =
    val plain = plainCaptures(node)
    val captures = node.collect { case IRNodeData.Capture(i, _, _) => i }.groupBy(identity)
    groups.forall(g => plain.get(g).fold(0)(_.size) == captures.get(g).fold(0)(_.size))

  /** Tests whether a repetition of two or more iterations that may match the empty string holds one of the groups. */
  private def hasEmptyRepeatedGroup(node: IRNode, groups: Set[Int]): Boolean = node.exists:
    case IRNodeData.Repeat(_, IRQuantifier.Bounded(_, 0 | 1, _)) => false
    case IRNodeData.Repeat(n, _)                                 =>
      n.canMatchEmpty && n.exists:
        case IRNodeData.Capture(i, _, _) => groups.contains(i)
        case _                           => false
    case _ => false

  /** The bodies of the capture groups that no look-around or atomic group holds, by the indices. */
  private def plainCaptures(node: IRNode): Map[Int, Seq[IRNode]] =
    def loop(node: IRNode): Seq[(Int, IRNode)] = node.data match
      case IRNodeData.Capture(i, _, n)                                  => (i, n) +: loop(n)
      case IRNodeData.Conditional(_, yes, no)                           => loop(yes) ++ loop(no)
      case _: IRNodeData.LookAhead | _: IRNodeData.NonAtomicLookAhead   => Seq.empty
      case _: IRNodeData.LookBehind | _: IRNodeData.NonAtomicLookBehind => Seq.empty
      case _: IRNodeData.Atomic                                         => Seq.empty
      case _                                                            => node.children.flatMap(loop)
    loop(node).groupMap(_._1)(_._2)

  /** The case equivalence of the back-references to the group, where the identity is the finest. */
  private def equivalenceOf(ir: IRPattern, group: Int): IRCaseEquivalence =
    val eqs = ir.node.collect { case IRNodeData.BackReference(indices, eq, _) if indices.contains(group) => eq }
    if eqs.contains(IRCaseEquivalence.Identity) then IRCaseEquivalence.Identity else eqs.head

  /** The number of the characters of the set up to the case equivalence, or more than `max`. */
  private def countChars(set: CharSet, eq: IRCaseEquivalence, max: Int): Int =
    if eq == IRCaseEquivalence.Identity || set.size > max * 4 then set.size
    else set.iterator.map(c => eq.closure(CharSet.single(c)).head).toSet.size

  /** The number of the derivations of the node, which bounds the number of its strings from above, or `None` if it is
    * unbounded or has a node that the expansion does not handle in a group.
    */
  private def sizeOf(node: IRNode, eq: IRCaseEquivalence, max: Int): Option[Double] =
    // The sum of the powers of `x` from `min` to `max`.
    def power(x: Double, min: Int, max: Int): Double =
      val count = max.toDouble - min + 1
      if x == 1 then count else Math.pow(x, min) * (Math.pow(x, count) - 1) / (x - 1)
    node.data match
      case IRNodeData.Empty | IRNodeData.Assert(_) => Some(1)
      case IRNodeData.Chars(set)                   => Some(countChars(set, eq, max).toDouble)
      case IRNodeData.Strings(set)                 => Some(countChars(set.chars, eq, max).toDouble + set.strings.size)
      case IRNodeData.Capture(_, _, n)             => sizeOf(n, eq, max)
      case IRNodeData.Sequence(ns)                 =>
        ns.map(sizeOf(_, eq, max)).foldLeft(Option(1.0))((acc, s) => for a <- acc; x <- s yield a * x)
      case IRNodeData.Disjunction(ns) =>
        ns.map(sizeOf(_, eq, max)).foldLeft(Option(0.0))((acc, s) => for a <- acc; x <- s yield a + x)
      case IRNodeData.Repeat(n, q) =>
        q match
          case IRQuantifier.Exact(k)           => sizeOf(n, eq, max).map(Math.pow(_, k))
          case IRQuantifier.Bounded(min, m, _) => sizeOf(n, eq, max).map(power(_, min, m))
          case IRQuantifier.Unbounded(_, _)    => None
      case _ => None

  /** The sets that refine the alphabet so that each character of the groups is an atom, and so is the rest of its case
    * equivalents.
    */
  def refinements(ir: IRPattern, groups: Set[Int]): Seq[CharSet] =
    val bodies = plainCaptures(ir.node)
    val sets = for
      g <- groups.toSeq
      eq = equivalenceOf(ir, g)
      body <- bodies(g)
      set <- body.collect:
        case IRNodeData.Chars(set)   => set
        case IRNodeData.Strings(set) => set.chars union CharSet.of(set.strings.toSeq.flatMap(_.iterator)*)
      c <- set.iterator
      s <- Seq(CharSet.single(c), eq.closure(CharSet.single(c)))
    yield s
    sets.distinct

  /** What a state records of the groups: the values of the captured ones, and the open ones with the characters read in
    * them, the innermost first, and the `expiring` groups that end at the current position.
    *
    * A group that only conditionals use has the empty value, and it is not in `open`.
    */
  final case class CaptureRecord(
      closed: Map[Int, Vector[CharSet]],
      open: List[(Int, Vector[CharSet])],
      endsHere: Set[Int]
  ):

    def update(mark: CaptureMark, referred: Set[Int], expiring: Set[Int]): CaptureRecord = mark match
      case CaptureMark.Begin(i) =>
        CaptureRecord(
          if expiring.contains(i) && !endsHere.contains(i) then closed - i else closed,
          if referred.contains(i) then (i, Vector.empty) :: open else open,
          endsHere - i
        )
      case CaptureMark.End(i) =>
        val (value, rest) = if referred.contains(i) then (open.head._2, open.tail) else (Vector.empty, open)
        CaptureRecord(closed.updated(i, value), rest, if expiring.contains(i) then endsHere + i else endsHere)
      case CaptureMark.Unset(i) => CaptureRecord(closed - i, open, endsHere - i)

    def read(c: CharSet): CaptureRecord = CaptureRecord(closed, open.map((i, value) => (i, value :+ c)), Set.empty)

    /** Reads a character out of the open groups. */
    def advance: CaptureRecord = if endsHere.isEmpty then this else copy(endsHere = Set.empty)

  /** State is a state of the expanded ε-NFA: a state `q` of the ε-NFA with the captures, and the position in a step of
    * `q`, which is the next character of a back-reference from 1, or the pair of the alphabet that a reading in an open
    * group takes from -1.
    */
  final case class State(q: Int, captures: CaptureRecord, step: Int)

  /** Expands the ε-transitions of the states of `uses` in the ε-NFA into the transitions by what the groups captured.
    *
    * The marks of `groups` are folded into the states, which record the values of the `referred` ones, and the marks of
    * `marks` stay. The `expiring` groups are unset where they open if they end before there. A reference to the groups
    * none of which is set matches the empty string with `unsetMatchesEmpty`, or fails.
    */
  def expand(
      nfa: EpsNFA[Int],
      uses: Map[Int, CaptureUse],
      groups: Set[Int],
      marks: Set[Int],
      referred: Set[Int],
      expiring: Set[Int],
      unsetMatchesEmpty: Boolean,
      // Parameters:
      maxNFASize: Int
  )(using ctx: Context): EpsNFA[State] =
    ctx.interrupt:
      val alphabet = nfa.alphabet
      val stateSet = mutable.Set.empty[State]
      val queue = mutable.Queue.empty[State]
      val tau = mutable.Map.empty[State, Transition[State]]

      def visit(s: State): State =
        if stateSet.add(s) then
          if stateSet.size > maxNFASize then
            ctx.log("auto: exceed maxNFASize on back-reference expansion")
            throw new UnsupportedException("EpsNFA size is too large")
          queue.enqueue(s)
        s

      def same(captures: CaptureRecord)(q: Int): State = visit(State(q, captures, 0))

      def withoutCaptures(q: Int): State = State(q, CaptureRecord(Map.empty, Nil, Set.empty), 0)

      val init = visit(withoutCaptures(nfa.init))
      val nextSearch = nfa.nextSearch.map(_.map(q => visit(withoutCaptures(q))))
      while queue.nonEmpty do
        ctx.interrupt:
          val from @ State(q, captures, k) = queue.dequeue()
          uses.get(q) match
            case Some(CaptureUse.Test(indices)) =>
              val Eps(Seq(yes, no)) = nfa.tau(q): @unchecked
              tau(from) = Eps(Vector(same(captures)(if indices.exists(captures.closed.contains) then yes else no)))
            case Some(CaptureUse.Reference(indices, eq)) =>
              val Eps(Seq(to)) = nfa.tau(q): @unchecked
              indices.iterator.flatMap(captures.closed.get).nextOption() match
                case None => tau(from) = Eps(if unsetMatchesEmpty then Vector(same(captures)(to)) else Vector.empty)
                case Some(value) if k == value.size => tau(from) = Eps(Vector(same(captures)(to)))
                case Some(value)                    =>
                  val advanced = captures.advance
                  val next = if k + 1 == value.size then same(advanced)(to) else visit(State(q, advanced, k + 1))
                  tau(from) = Consume(alphabet.refine(eq.closure(value(k))), next)
            case None =>
              nfa.tau.get(q) match
                case Some(Consume(chs, q1, loc)) if captures.open.nonEmpty =>
                  if k < 0 then
                    val pair = alphabet.pairs(-k - 1)
                    tau(from) = Consume(Set(pair), same(captures.read(pair._1))(q1), loc)
                  else
                    val pairs = chs.toVector.map(alphabet.pairs.indexOf).sorted
                    tau(from) = Eps(pairs.map(i => visit(State(q, captures, -i - 1))))
                case Some(Consume(chs, q1, loc)) => tau(from) = Consume(chs, same(captures.advance)(q1), loc)
                case Some(MarkCapture(mark, q1)) =>
                  val updated =
                    if groups.contains(mark.index) then captures.update(mark, referred, expiring) else captures
                  val next = same(updated)(q1)
                  tau(from) = if marks.contains(mark.index) then MarkCapture(mark, next) else Eps(Vector(next))
                // The inner expression of a look-behind uses no capture.
                case Some(LookBehindAssert(negative, init, q1)) =>
                  tau(from) = LookBehindAssert(negative, withoutCaptures(init), same(captures)(q1))
                case Some(t) => tau(from) = t.mapState(same(captures))
                case None    => ()

      val lookBehind = nfa.lookBehind.map(_.mapState(withoutCaptures))
      val expanded = EpsNFA(alphabet, stateSet.toSet, init, tau.toMap, lookBehind, nextSearch)
      ctx.log:
        s"""|automaton: back-reference expansion
            |     state size: ${expanded.stateSet.size}""".stripMargin
      expanded
