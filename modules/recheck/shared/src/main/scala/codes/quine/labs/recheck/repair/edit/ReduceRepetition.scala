package codes.quine.labs.recheck
package repair
package edit

import codes.quine.labs.resyntax.ast.BacktrackStrategy
import codes.quine.labs.resyntax.ast.Quantifier

/** ReduceRepetition reads a repetition at most once, or exactly its minimum (e.g. `(a+)+` to `(a+)`, `(.*,)+` to
  * `(.*,)`, and `(?:a+){2,40}` to `(?:a+){2}`).
  */
private[repair] object ReduceRepetition extends RepetitionRule:

  val keepsIterations: Boolean = true

  def candidates(tree: EditTree, site: Site, q: Quantifier): Seq[Candidate] =
    import tree.*
    import tree.writer.*
    val m = q.minCount
    val child = site.node.child(0).data
    if q.strategy == BacktrackStrategy.Possessive || q.maxCount.contains(m) then Seq.empty
    else
      val reduced = if m == 0 then Seq(repeat(child, Quantifier.Question(q.strategy)), child) else Seq(times(child, m))
      reduced.map(node => Candidate(edit(site.node -> Seq(node))))
