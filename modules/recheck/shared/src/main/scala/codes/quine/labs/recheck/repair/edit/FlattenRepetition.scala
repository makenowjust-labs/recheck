package codes.quine.labs.recheck
package repair
package edit

import codes.quine.labs.resyntax.ast.BacktrackStrategy
import codes.quine.labs.resyntax.ast.GroupKind
import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.Quantifier
import codes.quine.labs.resyntax.ast.SyntaxNode

/** FlattenRepetition reads a repetition of a repetition without a maximum, read at least once, as one repetition of the
  * inner body, which reads the same (e.g. `(?:a+){2,40}` to `a{2,}`).
  */
private[repair] object FlattenRepetition extends EditRule:

  val keepsIterations: Boolean = true

  def candidates(tree: EditTree, site: Site): Seq[Candidate] = site.node.data match
    case NodeData.Repeat(_, q) => flattenRepetition(tree, site.node, q).map(Candidate(_)).toSeq
    case _                     => Seq.empty

  private def flattenRepetition(tree: EditTree, n: SyntaxNode, q: Quantifier): Option[NodeData] =
    import tree.*
    def inner(c: SyntaxNode): SyntaxNode = c.data match
      case NodeData.Group(GroupKind.NonCapture, _) => inner(c.child(0))
      case _                                       => c

    val child = n.child(0)
    for
      (body, q1) <- inner(child).data match
        case NodeData.Repeat(_, q1) => Some((inner(child).child(0), q1))
        case _                      => None
      a <- min(q1)
      m = minimumCount(q) * a
      if minimumCount(q) >= 1 && !hasCapture(child)
      if q.strategy != BacktrackStrategy.Possessive && q1.strategy != BacktrackStrategy.Possessive
    yield
      val flat = m match
        case 0 => Quantifier.Star(q1.strategy)
        case 1 => Quantifier.Plus(q1.strategy)
        case _ => Quantifier.Unbounded(m, q1.strategy)
      edit(n -> Seq(repeat(body.data, flat)))
