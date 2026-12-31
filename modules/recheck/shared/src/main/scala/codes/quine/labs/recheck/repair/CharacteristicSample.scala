package codes.quine.labs.recheck
package repair

import scala.collection.immutable.BitSet
import scala.collection.mutable

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.exception.UnsupportedException
import codes.quine.labs.recheck.repair.Equivalence.ComparedPattern
import codes.quine.labs.recheck.repair.ExampleInput.MaxInputs
import codes.quine.labs.recheck.repair.ExampleInput.characterOf
import codes.quine.labs.resyntax.charset.UChar
import codes.quine.labs.resyntax.charset.UString
import codes.quine.labs.resyntax.ir.IRCondition
import codes.quine.labs.resyntax.ir.IRNode
import codes.quine.labs.resyntax.ir.IRNodeData.*
import codes.quine.labs.resyntax.ir.IRPattern

/** CharacteristicSample is the characteristic sample of the inputs that a pattern matches, from which passive learning
  * (RPNI) finds their minimal DFA.
  *
  * It has the shortest string to each state and the ones longer by a character, each followed by the shortest string to
  * an accept state and by the ones that tell the states apart. A pattern whose minimal DFA has no more states matches
  * the same inputs if it does on all of them.
  */
private[repair] object CharacteristicSample:

  /** The states of the minimal DFA at most that it reads, from the nearest to the initial one. */
  val MaxStates = 64

  /** The depth of an approximated pattern at most, with which the recursions on it do not overflow the stack. */
  val MaxDepth = 200

  /** Returns the sample of the pattern, or `None` if the pattern has no DFA within the limits.
    *
    * A pattern with back-references or conditionals on captures that has no DFA has the sample of the one by
    * [[approximate]], which the pattern may not match.
    */
  def of(
      ir: IRPattern,
      // Parameters:
      maxBackReferenceStrings: Int,
      maxDFASize: Int,
      maxNFASize: Int
  )(using ctx: Context): Option[Seq[UString]] =
    def inputsOf(ir: => IRPattern): Option[Seq[UString]] =
      try
        val compared = ComparedPattern(
          // Perl keeps the captures on backtracking, which has no DFA, but few patterns match differently by it.
          ir.copy(captures = ir.captures.copy(keptOnBacktracking = false)),
          Seq.empty,
          repeats = false,
          maxBackReferenceStrings = maxBackReferenceStrings,
          maxDFASize = maxDFASize,
          maxNFASize = maxNFASize
        )
        Some(ctx.interrupt(sample(compared)))
      catch case _: UnsupportedException => None

    val hasBackReference = ir.node.exists(_.isInstanceOf[BackReference])
    val hasTest = ir.node.exists:
      case Conditional(_: IRCondition.Captured, _, _) => true
      case _                                          => false

    def approximated(keepsTests: Boolean): Option[Seq[UString]] =
      // The shortest strings have no strings of the back-references if they may be empty, so both are necessary.
      val inputs = for
        allowsUnset <- Seq(false, true)
        if !allowsUnset || (hasBackReference && ir.backReference.unsetMatchesEmpty)
        inputs <- inputsOf(approximate(ir, allowsUnset, keepsTests, maxNFASize))
      yield inputs
      inputs.reduceOption(_ ++ _).map(_.distinct)

    inputsOf(ir)
      .orElse(if hasBackReference then approximated(keepsTests = true) else None)
      .orElse(if hasTest then approximated(keepsTests = false) else None)

  /** Returns the pattern where each back-reference is the bodies of the groups that it refers to, which may match other
    * strings than the groups did. With `allowsUnset`, it may be empty too, as the groups may not be set. Without
    * `keepsTests`, each conditional on captures is a choice of its branches.
    *
    * It throws [[UnsupportedException]] when the pattern would have more than `maxSize` nodes, or be deeper than
    * [[MaxDepth]] as back-references refer to groups with other ones in turn.
    */
  private def approximate(ir: IRPattern, allowsUnset: Boolean, keepsTests: Boolean, maxSize: Int)(using
      ctx: Context
  ): IRPattern =
    val bodies = ir.node.collect { case Capture(i, _, n) => (i, n) }.groupMap(_._1)(_._2)
    var size = 0

    // A back-reference in the groups of `opened` to one of them has no strings to read.
    def loop(node: IRNode, opened: Set[Int], depth: Int): IRNode = ctx.interrupt:
      size += 1
      if size > maxSize || depth > MaxDepth then throw new UnsupportedException("the approximated pattern is too large")

      def inside(n: IRNode): IRNode = loop(n, opened, depth + 1)

      val data = node.data match
        case BackReference(indices, _, _) =>
          val read = indices.distinct.filterNot(opened).flatMap(i => bodies.getOrElse(i, Seq.empty).map((i, _)))
          val strings = read.map((i, n) => loop(n, opened + i, depth + 1))
          val isUnset = ir.backReference.unsetMatchesEmpty && (allowsUnset || strings.isEmpty)
          Disjunction(strings ++ Option.when(isUnset)(IRNode(Empty)))
        case Disjunction(ns)                   => Disjunction(ns.map(inside))
        case Sequence(ns)                      => Sequence(ns.map(inside))
        case Repeat(n, q)                      => Repeat(inside(n), q)
        case Capture(i, name, n)               => Capture(i, name, loop(n, opened + i, depth + 1))
        case Atomic(n)                         => Atomic(inside(n))
        case LookAhead(negative, n)            => LookAhead(negative, inside(n))
        case LookBehind(negative, n, matching) => LookBehind(negative, inside(n), matching)
        case Conditional(condition, yes, no)   =>
          val branches = Seq(inside(yes), inside(no))
          condition match
            case _: IRCondition.Captured if !keepsTests => Disjunction(branches)
            case _: IRCondition.Captured                => Conditional(condition, branches(0), branches(1))
            case IRCondition.LookAhead(negative, n)     =>
              Conditional(IRCondition.LookAhead(negative, inside(n)), branches(0), branches(1))
            case IRCondition.LookBehind(negative, n, matching) =>
              Conditional(IRCondition.LookBehind(negative, inside(n), matching), branches(0), branches(1))
        case data => data
      node.copy(data = data)

    ir.copy(node = loop(ir.node, Set.empty, 1))

  private def sample(compared: ComparedPattern)(using ctx: Context): Seq[UString] =
    val dfa = compared.lookAhead
    val atoms = compared.alphabet.pairs.collect { case (atom, kind) if !kind.high && !kind.low => atom }

    // The look-ahead DFA reads an input backward, so its states are the classes of the rests, here with the shortest one.
    val rests = mutable.LinkedHashMap(dfa.init -> Vector.empty[UChar])
    val restQueue = mutable.Queue(dfa.init)
    while restQueue.nonEmpty do
      ctx.interrupt:
        val p = restQueue.dequeue()
        for atom <- atoms do
          val p1 = dfa.delta((p, atom))
          if !rests.contains(p1) then
            rests(p1) = characterOf(atom) +: rests(p)
            restQueue.enqueue(p1)
    val classes = rests.keys.toIndexedSeq
    val restOf = rests.values.toIndexedSeq
    val indexOf = classes.zipWithIndex.toMap
    val delta = atoms.map(atom => classes.map(p => indexOf(dfa.delta((p, atom)))))

    // A state of the minimal DFA is the classes of the rests accepted after it, as in Brzozowski's construction.
    val init = BitSet.fromSpecific(classes.indices.filter(p => dfa.acceptSet.contains(classes(p))))
    val states = mutable.LinkedHashSet(init)
    val stateQueue = mutable.Queue((init, Vector.empty[UChar]))
    val prefixes = mutable.ArrayBuffer((init, Vector.empty[UChar]))
    while stateQueue.nonEmpty do
      ctx.interrupt:
        val (state, prefix) = stateQueue.dequeue()
        for (atom, next) <- atoms.zip(delta) do
          val state1 = BitSet.fromSpecific(classes.indices.filter(p => state.contains(next(p))))
          val prefix1 = prefix :+ characterOf(atom)
          prefixes.addOne((state1, prefix1))
          if states.size < MaxStates && states.add(state1) then stateQueue.enqueue((state1, prefix1))

    val (_, suffixes) = classes.indices.foldLeft((Seq(states.toSeq), Vector.empty[Int])):
      case ((groups, suffixes), p) =>
        val split = groups.flatMap: group =>
          val (accepted, rejected) = group.partition(_.contains(p))
          Seq(accepted, rejected).filter(_.nonEmpty)
        if split.size > groups.size then (split, suffixes :+ p) else (groups, suffixes)

    val accepted = for (state, prefix) <- prefixes.toSeq; p <- state.headOption yield prefix ++ restOf(p)
    // From the shortest one, since all of them are too many.
    val suffixesOf = suffixes.groupBy(restOf(_).size)
    val telling =
      for
        size <- Iterator.range(0, prefixes.map(_._2.size).max + suffixesOf.keysIterator.maxOption.getOrElse(0) + 1)
        (_, prefix) <- prefixes.iterator
        p <- suffixesOf.getOrElse(size - prefix.size, Seq.empty)
      yield prefix ++ restOf(p)
    (accepted.distinct.sortBy(_.size).take(MaxInputs / 2) ++ telling.distinct.take(MaxInputs / 2)).map(UString.from)
