package codes.quine.labs.recheck
package repair
package edit

import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.SyntaxNode

/** StartAtLast makes the repetitions after `P`, up to the next item that reads something, not read `P`, so that a match
  * starts at the last `P` (e.g. `foo.*bar` to `foo(?:(?!foo).)*bar`), if only whether it matches is kept.
  *
  * It is a fallback if a repetition after that item reads the other `P` anyway (e.g. `foo.*bar.*baz`).
  */
private[repair] final class StartAtLast(nodes: StartNodeReader):

  import nodes.*
  import nodes.tree.*
  import nodes.tree.writer.*

  def candidates(prefixes: Seq[StartPrefix]): Seq[Candidate] =
    if kept.nonEmpty || hasReference then Seq.empty else prefixes.flatMap(startAtLast)

  private def startAtLast(prefix: StartPrefix): Option[Candidate] =
    import prefix.*
    // A repetition of `P` starts at the last one too.
    val once = Option.when(prefix.items.head ne stop.head)(prefix.items.head -> stop.map(_.data))
    val repetitions = skipped(prefix.items.drop(stop.size) ++ (repeated +: after(repeated)))
    // Every `P` reads the ones after it anyway if a later repetition does, unless nothing after that fails.
    val later = after(repeated).flatMap(loops).filterNot(n => (n +: n.ancestors.toSeq).exists(repetitions.contains))
    val isFallback = !later.forall(n => readsNoStart(n, stop) || after(n).forall(isSkippable))
    val edits = repetitions.flatMap: n =>
      val body = excluding(n.child(0), stop)
      Option.when(!body.contains(n.child(0).data))(n -> body.map(repeat(_, quantifierOf(n).get)).toSeq)
    Option.when(edits.nonEmpty)(Candidate(edit(once.toSeq ++ edits*), isFallback = isFallback))

  /** The repetitions of the items up to the first one that reads something, which a match may skip after `P`. */
  private def skipped(ns: Seq[SyntaxNode]): Seq[SyntaxNode] =
    val (skippable, rest) = ns.span(isSkippable)

    def repetitions(n: SyntaxNode): Seq[SyntaxNode] = n.data match
      case NodeData.Repeat(_, q) if q.maxCount.isEmpty   => Seq(n)
      case NodeData.Sequence(_)                          => n.dataChildren.flatMap(repetitions)
      case NodeData.Group(kind, _) if kind.isTransparent => repetitions(n.child(0))
      case _                                             => Seq.empty

    skippable.flatMap(repetitions) ++ rest.headOption.toSeq.flatMap: n =>
      n.data match
        case NodeData.Sequence(_)                          => skipped(n.dataChildren)
        case NodeData.Group(kind, _) if kind.isTransparent => skipped(Seq(n.child(0)))
        case _                                             => Seq.empty

  /** The items after the node, out of the groups around it. */
  private def after(n: SyntaxNode): Seq[SyntaxNode] =
    val siblings = n.parent.map(_.data) match
      case Some(NodeData.Disjunction(_) | NodeData.Command(_)) => Seq.empty
      case _                                                   => n.nextSiblings
    siblings ++ n.parent.toSeq.flatMap(after)

  /** The repetitions without a maximum in the node. */
  private def loops(n: SyntaxNode): Seq[SyntaxNode] =
    Option.when(quantifierOf(n).exists(_.maxCount.isEmpty))(n).toSeq ++ children(n).flatMap(loops)

  /** Whether every character that the node reads is none of the ones that `P` starts with. */
  private def readsNoStart(n: SyntaxNode, stop: Seq[SyntaxNode]): Boolean =
    val start = startSet(stop)
    atoms(n).forall(setOf(_).exists(_.intersect(start).isEmpty))

  /** Returns the body of a repetition that does not read `P`, or `None` if it reads nothing then. */
  private def excluding(body: SyntaxNode, stop: Seq[SyntaxNode]): Option[NodeData] =
    val stopWords = wordsOf(stop).getOrElse(Seq.empty)

    // Whether the alternative has `P` in it.
    def hasStop(n: SyntaxNode): Boolean = setWord(n).exists: word =>
      !hasCapture(n) && stopWords.exists: stop =>
        word.indices.exists(i => i + stop.size <= word.size && word.drop(i).zip(stop).forall(_.subsetOf(_)))

    val isExcluded = (plain(body) ne body) && items(body.child(0)).head.data == unless(stop)
    if isExcluded || readsNoStart(body, stop) then Some(body.data)
    else
      disjunctionIn(body) match
        case Some(d) if d.dataChildren.exists(hasStop) =>
          d.dataChildren.filterNot(hasStop).map(_.data) match
            case Seq() => None
            case rest  => Some(group(disjunction(rest)))
        case Some(_) => Some(group(unless(stop), body.data))
        case None    => Some(upTo(stop, body))
