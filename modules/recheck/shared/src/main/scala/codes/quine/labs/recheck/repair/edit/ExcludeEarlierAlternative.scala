package codes.quine.labs.recheck
package repair
package edit

import codes.quine.labs.resyntax.ast.BacktrackStrategy
import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.Quantifier
import codes.quine.labs.resyntax.ast.SyntaxNode

/** ExcludeEarlierAlternative puts a negative look-ahead of an earlier alternative of a repetition, or of its first
  * atom, before a later one that starts with a character of it (e.g. `(?:\{[^}]+\}|[^}])+` to
  * `(?:\{[^}]+\}|(?!\{)[^}])+`).
  */
private[repair] object ExcludeEarlierAlternative extends EditRule:

  val keepsIterations: Boolean = true

  def candidates(tree: EditTree, site: Site): Seq[Candidate] = site.node.data match
    case NodeData.Repeat(_, q) => excludeEarlierAlternative(tree, site.node.child(0), q).map(Candidate(_))
    case _                     => Seq.empty

  private def excludeEarlierAlternative(tree: EditTree, child: SyntaxNode, q: Quantifier): Seq[NodeData] =
    import tree.*
    if q.strategy == BacktrackStrategy.Possessive then Seq.empty
    else
      for
        disjunction <- disjunctionIn(child).toSeq
        alternatives = disjunction.dataChildren
        i <- alternatives.indices.drop(1)
        set <- firstAtom(alternatives(i)).flatMap(setOf).toSeq
        earlier <- alternatives.take(i)
        if !hasCapture(earlier)
        atom <- firstAtom(earlier).toSeq
        if setOf(atom).exists(_.intersect(set).nonEmpty)
        excluded <- if atom eq earlier then Seq(atom) else Seq(atom, earlier)
      yield edit(alternatives(i) -> Seq(negativeLookAhead(excluded.data), alternatives(i).data))
