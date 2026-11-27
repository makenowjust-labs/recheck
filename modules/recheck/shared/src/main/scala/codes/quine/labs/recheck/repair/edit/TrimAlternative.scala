package codes.quine.labs.recheck
package repair
package edit

import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.SyntaxNode
import codes.quine.labs.resyntax.charset.CharSet

/** TrimAlternative removes the characters of the earlier alternatives from a later one, or removes a later alternative
  * if an earlier one is the same or covers it (e.g. `(?:\w|\d)` to `(?:\w)`).
  */
private[repair] object TrimAlternative extends EditRule:

  val keepsIterations: Boolean = true

  def candidates(tree: EditTree, site: Site): Seq[Candidate] = site.node.data match
    case NodeData.Disjunction(_) => trimAlternative(tree, site.node).map(Candidate(_))
    case _                       => Seq.empty

  private def trimAlternative(tree: EditTree, n: SyntaxNode): Seq[NodeData] =
    import tree.*
    val alternatives = n.dataChildren
    // The characters of the alternatives before each one.
    val earlierSets = alternatives.scanLeft(CharSet.empty)((earlier, a) => setOf(a).fold(earlier)(earlier.union))
    alternatives.zipWithIndex
      .drop(1)
      .zip(earlierSets.drop(1))
      .flatMap:
        case ((alternative, i), earlier) =>
          lazy val remove = removeAlternative(n, i)
          // The equality of nodes does not compare their texts.
          lazy val isRepeated = alternatives.take(i).exists(_.data == alternative.data)
          if hasCapture(alternative) then None
          else if isRepeated then Some(remove)
          else
            setOf(alternative).flatMap: set =>
              val rest = set.diff(earlier)
              if rest == set then None
              else if rest.isEmpty then Some(remove)
              else Some(edit(alternative -> Seq(ClassBuilder(rest, features))))
