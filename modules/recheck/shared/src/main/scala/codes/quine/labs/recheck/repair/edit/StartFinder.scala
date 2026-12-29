package codes.quine.labs.recheck
package repair
package edit

import codes.quine.labs.resyntax.ast.GroupKind
import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.SyntaxNode

/** Start is the fixed items `P` at a start of some items, and the items that the matching reads after them. */
private[repair] final case class Start(items: Seq[SyntaxNode], after: Seq[SyntaxNode])

/** StartFinder finds the starts of items, where each alternative with a repetition at the start has its own. */
private[repair] final class StartFinder(nodes: StartNodeReader):

  import nodes.*
  import nodes.tree.*

  /** Returns the starts of the items in the ways that `P` goes on over a repetition of an atom or into alternatives
    * (e.g. `; *Pixel` of `; *(?:Pixel.*|Nexus)`), from the shortest `P`.
    */
  def find(ns: Seq[SyntaxNode]): Seq[Seq[Start]] =
    (0 to StartFinder.MaxExtensions).map(starts(ns, _)).distinct

  private def starts(ns: Seq[SyntaxNode], extensions: Int): Seq[Start] =
    val start = startOf(ns, Seq.empty)
    val found = extended(start, extensions)
    if found.forall(_.items.exists(!assertsOnly(_))) then found
    else alternatives(start.after).flatMap(starts(_, extensions))

  /** Returns the items for each alternative of the first one, if it has alternatives. */
  private def alternatives(ns: Seq[SyntaxNode]): Seq[Seq[SyntaxNode]] =
    for
      n <- ns.headOption.toSeq
      d <- disjunctionIn(n).toSeq
      a <- d.dataChildren
    yield items(a) ++ ns.tail

  /** Returns the start of the fixed items after `before`, which has nothing before the first item that is not
    * skippable.
    */
  private def startOf(ns: Seq[SyntaxNode], before: Seq[SyntaxNode]): Start = open(ns) match
    case n +: rest if isSkippable(n) && before.forall(assertsOnly) => startOf(rest, Seq.empty)
    case n +: rest if isFixed(n)                                   => startOf(rest, before :+ n)
    case rest                                                      => Start(before, rest)

  private def extended(start: Start, extensions: Int): Seq[Start] =
    val Start(p, after) = start
    val (loop, rest) = after.splitAt(if after.headOption.exists(isAtomLoop) then 1 else 0)
    val over = startOf(rest, p ++ loop)

    def goesOn(next: Start): Boolean = next.items.drop(p.size + loop.size).exists(!assertsOnly(_))

    if extensions == 0 || p.isEmpty then Seq(start)
    else if goesOn(over) then extended(over, extensions - 1)
    else
      alternatives(over.after) match
        case Seq() => Seq(start)
        case nss   =>
          nss.flatMap: ns =>
            val next = startOf(ns, over.items)
            if goesOn(next) then extended(next, extensions - 1) else Seq(Start(p, ns))

  private def isAtomLoop(n: SyntaxNode): Boolean = quantifierOf(n).nonEmpty && setOf(n.child(0)).nonEmpty

  /** Whether the node has no repetition without a maximum, and only what a look-ahead may repeat. */
  private def isFixed(n: SyntaxNode): Boolean = n.data match
    case NodeData.Sequence(_) | NodeData.Disjunction(_) => n.dataChildren.forall(isFixed)
    case NodeData.Repeat(_, q)                          => q.maxCount.nonEmpty && isFixed(n.child(0))
    case NodeData.Group(kind, _)                        =>
      (kind.isTransparent || kind.isInstanceOf[GroupKind.LookAround]) && isFixed(n.child(0))
    case _ => assertsOnly(n) || setOf(n).nonEmpty

private[repair] object StartFinder:

  /** The repetitions of an atom that `P` goes on over at most. */
  val MaxExtensions = 2
