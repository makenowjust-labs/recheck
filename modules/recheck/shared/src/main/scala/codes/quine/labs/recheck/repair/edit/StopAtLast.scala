package codes.quine.labs.recheck
package repair
package edit

/** StopAtLast makes the repetitions after a greedy repetition and `P` stop at the next `P`, since the greedy one reads
  * up to the last `P` (e.g. `.+(mi[a-z ]+) Build` to `.+(mi(?:(?!mi)[a-z ])+) Build`).
  *
  * `P` is the one of [[StartFinder]] in the items after the greedy one. It is a fallback, since the edits that read up
  * to an item after a repetition repair more in the next rounds.
  */
private[repair] object StopAtLast extends EditRule:

  val keepsIterations: Boolean = false

  def candidates(tree: EditTree, site: Site): Seq[Candidate] =
    for
      loop <- tree.loopOf(site.node).toSeq
      edits <- StopAtStart(StartNodeReader(tree), _ => true).editsAfter(loop.set, site.after)
    yield Candidate.of(tree, edits, isFallback = true)
