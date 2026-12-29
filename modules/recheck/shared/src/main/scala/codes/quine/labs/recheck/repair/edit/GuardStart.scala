package codes.quine.labs.recheck
package repair
package edit

import codes.quine.labs.resyntax.ast.BacktrackStrategy
import codes.quine.labs.resyntax.ast.GroupKind
import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.Quantifier
import codes.quine.labs.resyntax.ast.SourceLocation
import codes.quine.labs.resyntax.ast.SyntaxNode
import codes.quine.labs.resyntax.charset.CharSet
import codes.quine.labs.resyntax.ir.IRNode
import codes.quine.labs.resyntax.ir.IRNodeData

/** GuardStart puts a negative look-behind of `E` before each alternative at the start of the search with a repetition
  * of a fixed-width `E` at its start (e.g. `\s*$` to `(?<!\s)\s*$`, and `^\s+|\s+$` to `^\s+|(?<!\s)\s+$`).
  *
  * An alternative that matches after `E` matches from the start of that `E` too, so it does not move the start of a
  * match. The search after a match may start in the middle of what `E` reads though, where a repetition that reads
  * nothing matches, so the look-behind is also in the optional part (e.g. `\s*$` to `(?:(?<!\s)\s+)?$`), or an
  * alternative of `\G` if the dialect has it (e.g. `\w+;a` to `(?:(?<!\w)|\G)\w+;a`, which matches `a;aa;a` twice).
  * Without `\G`, the look-behind does not have the characters that a match may end with (e.g. `[a-z/]+[a-z]` to
  * `(?<![\/])[a-z/]+[a-z]`).
  */
private[repair] final class GuardStart(nodes: StartNodeReader, hot: SourceLocation => Boolean):

  import nodes.*
  import nodes.tree.*
  import nodes.tree.writer.*

  /** Start is an alternative at the start of the search, the outermost repetition around that of `E` that may iterate
    * zero times, `E`, and the look-behind of it.
    */
  private final case class Start(
      alternative: SyntaxNode,
      optional: Option[SyntaxNode],
      body: SyntaxNode,
      lookBehind: NodeData
  )

  private val starts: Seq[Start] =
    for
      n <- alternatives(root)
      repeated <- startingRepetition(n)
      if hot(repeated.loc)
      body = plain(repeated.child(0))
    yield Start(n, optionalAround(n, repeated), body, negativeLookBehind(inLookAround(uncaptured(body))))

  def candidates: Seq[Candidate] =
    Seq(guarded, guardedInside, guardedAfterMatch).filter(_.nonEmpty).map(edits => Candidate(edit(edits*)))

  private def guarded: Seq[Replacement] = starts.map(s => s.alternative -> Seq(s.lookBehind, s.alternative.data))

  /** The edits by which the start in the middle of what `E` reads stays where the repetition reads nothing. */
  private def guardedInside: Seq[Replacement] =
    if starts.forall(_.optional.isEmpty) then Seq.empty
    else
      starts.map: s =>
        s.optional.fold(s.alternative -> Seq(s.lookBehind, s.alternative.data)): repeated =>
          val strategy = quantifierOf(repeated).get.strategy
          repeated -> Seq(repeat(group(s.lookBehind, atLeastOnce(repeated)), Quantifier.Question(strategy)))

  /** The edits by which a match right after another one stays, which starts in the middle of what `E` reads too. */
  private def guardedAfterMatch: Seq[Replacement] =
    if !kept.contains(0) then Seq.empty
    else if features.hasBackslashStickyAssert then
      starts.map(s => s.alternative -> Seq(group(disjunction(Seq(s.lookBehind, searchBegin))), s.alternative.data))
    else if hasReference || ir.node.canMatchEmpty then Seq.empty
    else
      val end = endSet(ir.node)
      val edits = starts.map: s =>
        val lookBehind = atoms(s.body).map(atom => (atom, setOf(atom))) match
          case Seq((atom, Some(set))) if set.intersect(end).nonEmpty =>
            Option.when(set.diff(end).nonEmpty)(negativeLookBehind(without(atom, set, end)))
          case _ => Some(s.lookBehind)
        s.alternative -> (lookBehind.toSeq :+ s.alternative.data)
      // Without a character that both `E` and the end of a match read, it is the same as `guarded`.
      if edits == guarded || edits.forall(_._2.size == 1) then Seq.empty else edits

  /** The alternatives at the start of the node. */
  private def alternatives(n: SyntaxNode): Seq[SyntaxNode] = open(items(n)).headOption.flatMap(disjunctionIn) match
    case Some(d) => d.dataChildren.flatMap(alternatives)
    case None    => Seq(n)

  /** The repetition of `E` at the start of the node, which may be after some atoms the same as `E` (e.g. `\s\s*`). */
  private def startingRepetition(n: SyntaxNode): Option[SyntaxNode] =
    val ns = open(items(n))
    ns.headOption.map(_.data) match
      // A repetition at the start of a look-ahead reads in turn too, and its look-behind keeps the start of a match.
      case Some(NodeData.Group(_: GroupKind.PositiveLookAhead, _)) => startingRepetition(ns.head.child(0))
      case _                                                       =>
        val (before, rest) = ns.span(_.data.isAtom)
        rest.headOption.flatMap(repetition).filter(r => before.forall(a => setOf(a).map(Seq(_)) == wordIn(r)))

  /** The repetition of `E` that is the node, where one more `E` before a match is in a match too. `(E+)?` has one. */
  private def repetition(n: SyntaxNode): Option[SyntaxNode] = n.data match
    case NodeData.Repeat(_, q) if q.strategy != BacktrackStrategy.Possessive =>
      if q.maxCount.isEmpty && wordIn(n).nonEmpty then Some(n)
      else if q.minCount > 1 then None
      else repetition(n.child(0)).filter(r => quantifierOf(r).exists(_.minCount <= 1))
    case NodeData.Group(kind, _) if kind.isTransparent => repetition(n.child(0))
    case _                                             => None

  /** What the body of the repetition reads. A fixed width is what a look-behind of any dialect may have. */
  private def wordIn(repeated: SyntaxNode): Option[Seq[CharSet]] =
    fixedWord(plain(repeated.child(0))).filter(_.nonEmpty)

  /** The outermost repetition in the node around the one, or that one, that may iterate zero times. */
  private def optionalAround(n: SyntaxNode, repeated: SyntaxNode): Option[SyntaxNode] =
    val around = repeated +: repeated.ancestors.toSeq
    around.take(around.indexWhere(_ eq n) + 1).filter(quantifierOf(_).exists(_.minCount == 0)).lastOption

  /** The characters that the node may read last, out of what back-references read. */
  private def endSet(node: IRNode): CharSet = node.data match
    case IRNodeData.Chars(set)   => set
    case IRNodeData.Sequence(ns) =>
      val (empty, rest) = ns.reverse.span(_.canMatchEmpty)
      CharSet.union((empty ++ rest.take(1)).map(endSet))
    case IRNodeData.Disjunction(ns)  => CharSet.union(ns.map(endSet))
    case IRNodeData.Repeat(n, _)     => endSet(n)
    case IRNodeData.Atomic(n)        => endSet(n)
    case IRNodeData.Capture(_, _, n) => endSet(n)
    case _                           => CharSet.empty
