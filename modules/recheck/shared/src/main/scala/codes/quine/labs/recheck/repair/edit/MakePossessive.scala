package codes.quine.labs.recheck
package repair
package edit

import codes.quine.labs.resyntax.ast.BacktrackStrategy
import codes.quine.labs.resyntax.ast.Quantifier

/** MakePossessive makes a repetition possessive or atomic, if the dialect has it, or else, as a fallback, reads the
  * most of it as a possessive one does by a negative look-ahead after it of its atom, fixed items, or alternatives of
  * them (e.g. `[a-z]+` to `[a-z]+(?![a-z])`, and `(?:\s|-|\{\})*` to `(?:\s|-|\{\})*(?!\s|-|\{\})`).
  */
private[repair] object MakePossessive extends RepetitionRule:

  val keepsIterations: Boolean = true

  def candidates(tree: EditTree, site: Site, q: Quantifier): Seq[Candidate] =
    import tree.*
    import tree.writer.*
    val n = site.node
    val hasPossessive = q match
      case Quantifier.Star(_) | Quantifier.Plus(_) => features.hasPossessiveBacktrackStrategy
      case _                                       => features.hasPossessiveCurlyBacktrackStrategy
    if q.strategy != BacktrackStrategy.Greedy then Seq.empty
    else if hasPossessive then
      val possessive = repeat(n.child(0).data, q.withStrategy(BacktrackStrategy.Possessive))
      Seq(Candidate.of(tree, Seq(n -> Seq(possessive))))
    else if features.hasAtomicGroup then Seq(Candidate.of(tree, Seq(n -> Seq(atomic(n.data)))))
    // Unlike a possessive repetition, one of alternatives may still read the same characters in several ways.
    else
      val nodes = StartNodeReader(tree)
      val lookAhead = nodes.unless(Seq(n.child(0)))
      Option
        .when(
          q.isGreedyLoop && nodes.words(n.child(0)).isDefined && !site.after.headOption.exists(_.data == lookAhead)
        ):
          Candidate.of(tree, Seq(n -> Seq(n.data, lookAhead)), isFallback = true)
        .toSeq
