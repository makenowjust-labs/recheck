package codes.quine.labs.recheck
package repair
package edit

import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.Quantifier
import codes.quine.labs.resyntax.ast.SyntaxNode
import codes.quine.labs.resyntax.charset.CharSet

/** ExcludeLongerAlternative makes an alternative of an atom not match where a longer one of fixed items that starts
  * with it does (e.g. `(?:\r?\n|\r)` to `(?:\r?\n|\r(?!\n))`).
  */
private[repair] object ExcludeLongerAlternative extends EditRule:

  val keepsIterations: Boolean = true

  def candidates(tree: EditTree, site: Site): Seq[Candidate] = site.node.data match
    case NodeData.Disjunction(_) =>
      val alternatives = site.node.dataChildren
      val edits = alternatives.flatMap(excludeLonger(tree, _, alternatives))
      Option.when(edits.nonEmpty)(Candidate.of(tree, edits)).toSeq
    case _ => Seq.empty

  private def excludeLonger(tree: EditTree, atom: SyntaxNode, others: Seq[SyntaxNode]): Option[Replacement] =
    import tree.*
    import tree.writer.*

    // The first item may be optional, since the atom is the same as the longer one where it is there.
    def firstSetOf(n: SyntaxNode): Option[CharSet] = n.data match
      case NodeData.Repeat(_, _: Quantifier.Question) => setOf(n.child(0))
      case _                                          => setOf(n)

    def restOf(n: SyntaxNode, set: CharSet): Option[Seq[SyntaxNode]] = items(n) match
      case first +: rest
          if rest.nonEmpty && firstSetOf(first).exists(_.intersect(set).nonEmpty) && setWordOf(rest).nonEmpty =>
        Some(rest)
      case _ => None

    for
      set <- setOf(atom)
      rest <- others.iterator.flatMap(restOf(_, set)).nextOption()
    yield atom -> Seq(atom.data, negativeLookAhead(sequence(rest.map(_.data))))
