package codes.quine.labs.recheck
package repair
package edit

import codes.quine.labs.resyntax.ast.BacktrackStrategy
import codes.quine.labs.resyntax.ast.Quantifier

/** FlattenRepetition reads a repetition of a repetition without a maximum, read at least once, as one repetition of the
  * inner body, which reads the same (e.g. `(?:a+){2,40}` to `a{2,}`).
  */
private[repair] object FlattenRepetition extends RepetitionRule:

  val keepsIterations: Boolean = true

  def candidates(tree: EditTree, site: Site, q: Quantifier): Seq[Candidate] =
    import tree.*
    import tree.writer.*
    val child = site.node.child(0)
    val inner = ungroup(child)
    for
      q1 <- quantifierOf(inner).toSeq
      if q1.maxCount.isEmpty && q.minCount >= 1 && !hasCapture(child)
      if q.strategy != BacktrackStrategy.Possessive && q1.strategy != BacktrackStrategy.Possessive
    yield
      val flat = q.minCount * q1.minCount match
        case 0 => Quantifier.Star(q1.strategy)
        case 1 => Quantifier.Plus(q1.strategy)
        case m => Quantifier.Unbounded(m, q1.strategy)
      Candidate(edit(site.node -> Seq(repeat(inner.child(0).data, flat))))
