package codes.quine.labs.recheck
package repair
package edit

import codes.quine.labs.resyntax.ast.GroupKind
import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.Quantifier
import codes.quine.labs.resyntax.ast.SyntaxNode

/** RemoveRereadOptional removes an optional atom at the end of an alternative of the last item of a repeated body, if
  * another alternative reads its characters after the nullable items before, since the next iteration reads them then
  * (e.g. `(?:.*(?:\r\n?|\n))*` to `(?:.*(?:\r|\n))*`).
  */
private[repair] object RemoveRereadOptional extends EditRule:

  val keepsIterations: Boolean = false

  def candidates(tree: EditTree, site: Site): Seq[Candidate] = site.node.data match
    case NodeData.Repeat(_, _) => removeRereadOptional(tree, site.node.child(0)).map(Candidate(_))
    case _                     => Seq.empty

  private def removeRereadOptional(tree: EditTree, child: SyntaxNode): Seq[NodeData] =
    import tree.*
    def isNullable(n: SyntaxNode): Boolean = n.data match
      case NodeData.Repeat(_, q)                   => minimumCount(q) == 0
      case NodeData.Group(GroupKind.NonCapture, _) => isNullable(n.child(0))
      case NodeData.Sequence(_)                    => n.dataChildren.forall(isNullable)
      case NodeData.Disjunction(_)                 => n.dataChildren.exists(isNullable)
      case _                                       => false

    def nonCapture(n: SyntaxNode): SyntaxNode = n.data match
      case NodeData.Group(GroupKind.NonCapture, _) => nonCapture(n.child(0))
      case _                                       => n
    val elements = items(nonCapture(child))
    for
      last <- elements.lastOption.toSeq
      if elements.init.forall(isNullable)
      disjunction <- disjunctionIn(last).toSeq
      alternatives = disjunction.dataChildren
      (alternative, k) <- alternatives.zipWithIndex
      altItems = items(alternative)
      if altItems.size >= 2
      optional = altItems.last
      word <- (optional.data match
        case NodeData.Repeat(_, Quantifier.Question(_)) => setWord(optional.child(0))
        case _                                          => None
      ).toSeq
      if alternatives.indices.exists: m =>
        m != k && setWord(alternatives(m)).exists(w => w.size == word.size && word.zip(w).forall(_.subsetOf(_)))
    yield edit(optional -> Seq.empty)
