package codes.quine.labs.recheck
package repair
package edit

/** FixBoundary ends a repetition only where the item after it could not start one character later, as the greedy one
  * does, by a negative look-ahead of its atom and the minimum of the item (e.g. `\d+\.?\d+` to `\d+(?!\d\d)\.?\d+`).
  *
  * It leaves the minimum of the item, which a possessive repetition would read.
  */
private[repair] object FixBoundary extends EditRule:

  val keepsIterations: Boolean = true

  def candidates(tree: EditTree, site: Site): Seq[Candidate] =
    import tree.*
    import tree.writer.*
    for
      loop <- loopOf(site.node).toSeq
      (set, minimum) <- firstMinimum(site.after).toSeq
      if loop.set.intersect(set).nonEmpty
    yield
      val boundary = negativeLookAhead(sequence(Seq(loop.atom.data, minimum)))
      Candidate.of(tree, Seq(site.node -> Seq(site.node.data, boundary)))
