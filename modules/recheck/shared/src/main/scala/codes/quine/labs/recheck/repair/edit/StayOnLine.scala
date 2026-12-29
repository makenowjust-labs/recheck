package codes.quine.labs.recheck
package repair
package edit

import scala.annotation.tailrec

import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.Quantifier
import codes.quine.labs.resyntax.ast.SyntaxNode

/** StayOnLine removes the line terminators from a repetition at the start of a line (e.g. `^\s*x` to `^[^\S\n]*x` with
  * `m`), since a match over lines has another one from the last of the lines that the repetition reads.
  */
private[repair] object StayOnLine extends RepetitionRule:

  val keepsIterations: Boolean = false

  def candidates(tree: EditTree, site: Site, q: Quantifier): Seq[Candidate] =
    import tree.*
    import tree.writer.*
    val atom = site.node.child(0)
    for
      set <- setOf(atom).toSeq
      if q.minCount == 0
      terminators <- previous(site.node).flatMap(lineTerminatorsOf).toSeq
      if set.intersect(terminators).nonEmpty && set.diff(terminators).nonEmpty
    yield Candidate.of(tree, Seq(site.node -> Seq(repeat(without(atom, set, terminators), q))))

  /** Returns the item before the node, out of the groups that start with it. */
  @tailrec
  private def previous(n: SyntaxNode): Option[SyntaxNode] = n.parent match
    case Some(parent) =>
      parent.data match
        case NodeData.Sequence(_) if n.previousSiblings.nonEmpty => n.previousSiblings.headOption
        case NodeData.Sequence(_)                                => previous(parent)
        case NodeData.Group(kind, _) if kind.isTransparent       => previous(parent)
        case _                                                   => None
    case None => None
