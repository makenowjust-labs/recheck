package codes.quine.labs.recheck
package repair
package edit

import codes.quine.labs.resyntax.ast.BacktrackStrategy
import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.Quantifier
import codes.quine.labs.resyntax.ast.SyntaxNode

/** ReduceRepetition reads a repetition at most once, or exactly its minimum (e.g. `(a+)+` to `(a+)`, `(.*,)+` to
  * `(.*,)`, and `(?:a+){2,40}` to `(?:a+){2}`).
  */
private[repair] object ReduceRepetition extends EditRule:

  val keepsIterations: Boolean = true

  def candidates(tree: EditTree, site: Site): Seq[Candidate] = site.node.data match
    case NodeData.Repeat(_, q) => reduceRepetition(tree, site.node, q).map(Candidate(_))
    case _                     => Seq.empty

  private def reduceRepetition(tree: EditTree, n: SyntaxNode, q: Quantifier): Seq[NodeData] =
    import tree.*
    val m = minimumCount(q)
    val quantifiers = if maxCount(q).contains(m) then Seq.empty
    else
      m match
        case 0 => Seq(Some(Quantifier.Question(q.strategy)), None)
        case 1 => Seq(None)
        case m => Seq(Some(Quantifier.Exact(m, BacktrackStrategy.Greedy)))
    val child = n.child(0).data
    if q.strategy == BacktrackStrategy.Possessive then Seq.empty
    else quantifiers.map(q => edit(n -> Seq(q.fold(child)(repeat(child, _)))))
