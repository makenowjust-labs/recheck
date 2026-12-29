package codes.quine.labs.recheck
package repair
package edit

import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.Quantifier

/** RemoveRereadOptional removes an optional atom at the end of an alternative of the last item of a repeated body, if
  * another alternative reads its characters after the skippable items before, since the next iteration reads them then
  * (e.g. `(?:.*(?:\r\n?|\n))*` to `(?:.*(?:\r|\n))*`).
  */
private[repair] object RemoveRereadOptional extends RepetitionRule:

  val keepsIterations: Boolean = false

  def candidates(tree: EditTree, site: Site, q: Quantifier): Seq[Candidate] =
    import tree.*
    val elements = items(ungroup(site.node.child(0)))
    for
      last <- elements.lastOption.toSeq
      // The next iteration would change a capture in the items.
      if elements.init.forall(n => isSkippable(n) && !hasCapture(n))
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
    yield Candidate(edit(optional -> Seq.empty))
