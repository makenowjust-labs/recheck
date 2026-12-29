package codes.quine.labs.recheck.vm

import codes.quine.labs.resyntax.ast.BacktrackStrategy
import codes.quine.labs.resyntax.ir.IRCondition
import codes.quine.labs.resyntax.ir.IRNode
import codes.quine.labs.resyntax.ir.IRNodeData.*
import codes.quine.labs.resyntax.ir.IRPattern
import codes.quine.labs.resyntax.ir.IRQuantifier

/** HeldCaptures finds the captures that the engine may hold, where backtracking would restore them, or an empty
  * iteration would set them in Ruby.
  */
private[recheck] object HeldCaptures:

  /** Returns the indices of the captures whose values may be other than the last ones set on the path of the match. */
  def of(ir: IRPattern): Set[Int] =
    Seq(
      Some(onMatch(ir)),
      Option.when(ir.captures.keptOnBacktracking)(keptOnFailure(ir.node, inRepeat = false)),
      Option.when(ir.emptyIteration.approximatesCaptures)(inEmptyIteration(ir.node))
    ).flatten.flatten.toSet

  /** Checks whether the pattern has captures in an atomic group or a look-around. */
  def hasAtomicCapture(ir: IRPattern): Boolean = ir.node.exists:
    case Atomic(child)           => child.captureRange.isDefined
    case LookAhead(_, child)     => child.captureRange.isDefined
    case LookBehind(_, child, _) => child.captureRange.isDefined
    case _                       => false

  /** Returns the smallest and the largest indices of the captures that are held once an iteration of the repeat matches
    * in Java, if any.
    *
    * Java matches each iteration as an atomic group does if it finds nothing to backtrack to in the group, and restores
    * only the capture of the group itself.
    */
  def ofIteration(repeat: IRNode): Option[(Int, Int)] = repeat.data match
    case Repeat(_, IRQuantifier.Exact(0) | IRQuantifier.Bounded(0, 1, _)) => None
    case Repeat(child, _) if mayBacktrack(child)                          => None
    case Repeat(child, _)                                                 =>
      child.data match
        // The locations tell `(a)*` from `(?:(a))*`, whose group is not the capture.
        case Capture(_, _, body) if child.loc.start == repeat.loc.start => body.captureRange
        case _                                                          => child.captureRange
    case _ => None

  /** Checks whether Java finds something to backtrack to in the node, for which it does not look into an assertion. */
  private def mayBacktrack(node: IRNode): Boolean = node.data match
    // Java finds nothing in `\R`, whose alternatives have no locations.
    case Disjunction(children)                => children.exists(_.loc.toOption.isDefined)
    case Repeat(child, IRQuantifier.Exact(_)) => mayBacktrack(child)
    case _: Repeat                            => true
    case _: LookAhead | _: LookBehind         => false
    // Java finds something in `\X`, whose body has no location.
    case Atomic(child) => child.loc.toOption.isEmpty || mayBacktrack(child)
    case _             => node.children.exists(mayBacktrack)

  /** Returns the captures that Boost.Regex and Java hold once a part of the pattern matches.
    *
    * For Java, they are also the ones held once an iteration matches, and the ones set again to the value of an earlier
    * iteration of the outer repeat after the later ones match (e.g. `(?:(a)+){2}`).
    */
  def onMatch(ir: IRPattern): Set[Int] =
    // `retries` is whether the pattern may still match after the matching following the node fails.
    def go(node: IRNode, retries: Boolean, inRepeat: Boolean): Set[Int] = node.data match
      case _: Atomic | _: LookAhead | _: LookBehind if retries => indicesIn(node)
      // The iterations in an atomic group are not given back.
      case Atomic(IRNode(Repeat(child, _), _)) => go(child, retries = true, inRepeat = true)
      case Repeat(child, quantifier)           =>
        val retriesChild = retries || !isExact(quantifier) || hasChoice(child)
        val held =
          if !ir.captures.heldAfterIteration then Set.empty
          else if inRepeat && isGreedy(quantifier) && !mayBacktrack(child) then indicesIn(node)
          else if retries || !isExact(quantifier) then
            ofIteration(node).fold(Set.empty)((from, to) => (from to to).toSet)
          else Set.empty
        held ++ go(child, retriesChild, inRepeat = true)
      case Sequence(children) =>
        val precedes = children.scanLeft(retries)((retries, child) => retries || hasChoice(child))
        children.zip(precedes).flatMap((child, retries) => go(child, retries, inRepeat)).toSet
      case Disjunction(children) =>
        children.init.flatMap(go(_, retries = true, inRepeat)).toSet ++ go(children.last, retries, inRepeat)
      case _: Atomic | _: Capture | LookAhead(false, _) => node.children.flatMap(go(_, retries, inRepeat)).toSet
      case _                                            => node.children.flatMap(go(_, retries = true, inRepeat)).toSet

    if !ir.captures.heldAfterAtomicMatch then Set.empty
    else go(ir.node, retries = ir.needsSigmaStarAtBegin && ir.captures.heldOverStarts, inRepeat = false)

  /** Checks whether the node leaves something to backtrack to once it matches. */
  private def hasChoice(node: IRNode): Boolean = node.data match
    case _: Atomic | _: LookAhead | _: LookBehind                        => false
    case _: Disjunction | _: Strings                                     => true
    case Repeat(child, quantifier)                                       => !isExact(quantifier) || hasChoice(child)
    case _: Conditional | _: NonAtomicLookAhead | _: NonAtomicLookBehind => true
    case _                                                               => node.children.exists(hasChoice)

  private def isExact(quantifier: IRQuantifier): Boolean = quantifier match
    case _: IRQuantifier.Exact => true
    case _                     => false

  private def isGreedy(quantifier: IRQuantifier): Boolean = quantifier match
    case IRQuantifier.Exact(_)                => false
    case IRQuantifier.Bounded(_, _, strategy) => strategy == BacktrackStrategy.Greedy
    case IRQuantifier.Unbounded(_, strategy)  => strategy == BacktrackStrategy.Greedy

  /** Returns the captures that Perl keeps after a negative look-around assertion fails to match, or unsets on an
    * iteration that does not set them.
    */
  private def keptOnFailure(node: IRNode, inRepeat: Boolean): Set[Int] = node.data match
    case LookAhead(true, _) | LookBehind(true, _, _)                                            => indicesIn(node)
    case _: Disjunction | _: Conditional if inRepeat                                            => indicesIn(node)
    case Repeat(_, q) if inRepeat && isOptional(q)                                              => indicesIn(node)
    case Conditional(IRCondition.LookAhead(true, _) | IRCondition.LookBehind(true, _, _), _, _) => indicesIn(node)
    case _: Repeat => node.children.flatMap(keptOnFailure(_, inRepeat = true)).toSet
    case _         => node.children.flatMap(keptOnFailure(_, inRepeat)).toSet

  /** Returns the captures in the iterations that may be empty, on which Ruby decides whether to go on. */
  private def inEmptyIteration(node: IRNode): Set[Int] = node.data match
    case Repeat(child, _) if child.canMatchEmpty => indicesIn(node)
    case _                                       => node.children.flatMap(inEmptyIteration).toSet

  private def isOptional(quantifier: IRQuantifier): Boolean = quantifier match
    case IRQuantifier.Exact(_)         => false
    case IRQuantifier.Bounded(n, _, _) => n == 0
    case IRQuantifier.Unbounded(n, _)  => n == 0

  private def indicesIn(node: IRNode): Set[Int] = node.collect { case Capture(index, _, _) => index }.toSet
