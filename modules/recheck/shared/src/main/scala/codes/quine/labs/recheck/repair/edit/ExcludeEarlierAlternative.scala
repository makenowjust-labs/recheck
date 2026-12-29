package codes.quine.labs.recheck
package repair
package edit

import codes.quine.labs.resyntax.ast.BacktrackStrategy
import codes.quine.labs.resyntax.ast.Quantifier

/** ExcludeEarlierAlternative puts a negative look-ahead of an earlier alternative of a repetition, or of its first
  * atom, before a later one that starts with a character of it (e.g. `(?:\{[^}]+\}|[^}])+` to
  * `(?:\{[^}]+\}|(?!\{)[^}])+`).
  */
private[repair] object ExcludeEarlierAlternative extends RepetitionRule:

  val keepsIterations: Boolean = true

  def candidates(tree: EditTree, site: Site, q: Quantifier): Seq[Candidate] =
    import tree.*
    import tree.writer.*
    if q.strategy == BacktrackStrategy.Possessive then Seq.empty
    else
      for
        disjunction <- disjunctionIn(site.node.child(0)).toSeq
        alternatives = disjunction.dataChildren
        i <- alternatives.indices.drop(1)
        set <- firstAtom(alternatives(i)).flatMap(setOf).toSeq
        earlier <- alternatives.take(i)
        if !hasCapture(earlier)
        atom <- firstAtom(earlier).toSeq
        if setOf(atom).exists(_.intersect(set).nonEmpty)
        excluded <- if atom eq earlier then Seq(atom) else Seq(atom, earlier)
      yield Candidate(edit(alternatives(i) -> Seq(negativeLookAhead(excluded.data), alternatives(i).data)))
