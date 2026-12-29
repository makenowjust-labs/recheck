package codes.quine.labs.recheck
package repair
package edit

import codes.quine.labs.resyntax.ast.GroupKind
import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.Quantifier
import codes.quine.labs.resyntax.ast.SourceLocation
import codes.quine.labs.resyntax.ast.SyntaxNode
import codes.quine.labs.resyntax.charset.CharSet

/** StopAtStart makes the repetitions after `P` stop at the next `P`, whatever is kept (e.g. `\[\[([^\]]+)\]\]` to
  * `\[\[((?:(?!\[\[)[^\]])+)\]\]`), where a match from the next one reads the rest in turn.
  *
  * `P` is the one of [[StartFinder]]. The edits are of the hot repetitions, of all the repetitions after `P`, or of
  * only one, and each may leave the minimum of the repetitions as it is, since `P` often follows itself there (e.g.
  * `<[^>]+>` to `<[^>][^<>]*>`).
  *
  * A match starts at the last `P`, so it is a fallback.
  */
private[repair] final class StopAtStart(nodes: StartNodeReader, hot: SourceLocation => Boolean):

  import nodes.*
  import nodes.tree.*
  import nodes.tree.writer.*

  /** Target is a repetition that reads some of the starts `ps`. */
  private final case class Target(node: SyntaxNode, ps: Seq[Seq[SyntaxNode]])

  def candidates: Seq[Candidate] =
    if hasReference then Seq.empty
    else
      for
        (starts, depth) <- StartFinder(nodes).find(items(root)).zipWithIndex
        targets = targetsOf(starts)
        heated = targets.filter(t => (t.node +: t.ps.flatten).exists(n => hot(n.loc)))
        single = if depth == 0 then heated.filter(t => hot(t.node.loc)).map(Seq(_)) else Seq.empty
        chosen <- (Seq(heated.filter(t => hot(t.node.loc)), targets) ++ single).distinct
        if heated.nonEmpty && chosen.nonEmpty
        whole = edit(chosen.map(stopped)*)
        afterMinimum = edit(chosen.map(stoppedAfterMinimum)*)
        candidate <- Seq(
          Candidate(whole, isFallback = true),
          Candidate(afterMinimum, isFallback = true, insteadOf = Some(whole))
        )
      yield candidate

  /** Returns the edits of all the repetitions after the starts of the items, each of which starts with a character of
    * `before`.
    */
  def editsAfter(before: CharSet, ns: Seq[SyntaxNode]): Seq[Seq[Replacement]] =
    if hasReference then Seq.empty
    else
      for
        starts <- StartFinder(nodes).find(ns)
        if starts.forall(start => readSet(start.items).intersect(before).nonEmpty)
        targets = targetsOf(starts)
        if targets.nonEmpty
        write <- Seq(stopped, stoppedAfterMinimum)
      yield targets.map(write)

  /** Returns the repetitions after the starts, each with the starts that it is after. */
  private def targetsOf(starts: Seq[Start]): Seq[Target] =
    val found = for start <- starts; n <- start.after; target <- repetitions(n, start.items) yield (target, start.items)
    found.map(_._1).distinct.map(n => Target(n, found.filter(_._1 eq n).map(_._2).distinctBy(_.map(_.data))))

  /** The innermost repetitions in the node that read a character that `p` starts with. */
  private def repetitions(n: SyntaxNode, p: Seq[SyntaxNode]): Seq[SyntaxNode] = n.data match
    case NodeData.Group(kind, _) if !kind.isTransparent => Seq.empty
    case NodeData.Repeat(_, q)                          =>
      val inner = repetitions(n.child(0), p)
      def readsStart: Boolean = atoms(n).flatMap(setOf).exists(_.intersect(readSet(p)).nonEmpty)
      if inner.nonEmpty || q.maxCount.nonEmpty || isStopped(n.child(0), p) || !readsStart then inner else Seq(n)
    case _ => children(n).flatMap(repetitions(_, p))

  /** Whether the body of a repetition already stops at `p` or at some items that `p` starts with. */
  private def isStopped(body: SyntaxNode, p: Seq[SyntaxNode]): Boolean =
    val stops = body.data match
      case NodeData.Group(GroupKind.NonCapture, _) =>
        items(body.child(0)).takeWhile: n =>
          n.data match
            case NodeData.Group(_: GroupKind.NegativeLookAhead, _) => true
            case _                                                 => false
      case _ => Seq.empty
    val alternatives = stops.flatMap(n => disjunctionIn(n.child(0))).flatMap(_.dataChildren).map(_.data)
    p.inits
      .filter(_.exists(!assertsOnly(_)))
      .exists(q => stops.exists(_.data == unless(q)) || alternatives.contains(sequence(q.map(uncaptured))))

  private def stopped(target: Target): Replacement =
    target.node -> Seq(repeat(bodyOf(target), quantifierOf(target.node).get))

  private def stoppedAfterMinimum(target: Target): Replacement =
    val (body, q) = (target.node.child(0), quantifierOf(target.node).get)
    // Reading the minimum first would copy a capture in it.
    if q.minCount == 0 || hasCapture(body) then stopped(target)
    else target.node -> Seq(times(body.data, q.minCount), repeat(bodyOf(target), Quantifier.Star(q.strategy)))

  private def bodyOf(target: Target): NodeData =
    val body = target.node.child(0)
    target.ps match
      case Seq(p) if disjunctionIn(body).isEmpty => upTo(p, body)
      case ps                                    =>
        val stop = ps match
          case Seq(p) => unless(p)
          case _      => negativeLookAhead(disjunction(ps.map(p => sequence(p.map(uncaptured)))))
        group(stop, if disjunctionIn(body).isEmpty then inLookAround(body.data) else body.data)
