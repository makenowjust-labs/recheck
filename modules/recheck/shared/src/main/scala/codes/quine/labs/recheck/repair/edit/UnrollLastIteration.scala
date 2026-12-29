package codes.quine.labs.recheck
package repair
package edit

import codes.quine.labs.resyntax.ast.GroupKind
import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.Quantifier

/** UnrollLastIteration unrolls the last iteration of a repetition of `X+Y` where `Y` reads some characters of `X` (e.g.
  * `([a-z]+.)+` to `(?:[a-z]+[^a-z])*([a-z]+.)`), since an iteration that ends with a character of `X` is one with the
  * next.
  */
private[repair] object UnrollLastIteration extends RepetitionRule:

  val keepsIterations: Boolean = false

  def candidates(tree: EditTree, site: Site, q: Quantifier): Seq[Candidate] =
    import tree.*
    import tree.writer.*
    val child = site.node.child(0)
    items(unwrap(child)) match
      case Seq(first, last) if q.isUnrollable =>
        for
          x <- loopSetOf(first).toSeq
          y <- setOf(last).toSeq
          if y.intersect(x).nonEmpty && y.diff(x).nonEmpty
        yield
          val others = group(uncaptured(first), without(last, y, x))
          val lastOne = child.data match
            case NodeData.Group(GroupKind.NonCapture, inner) => inner
            case data                                        => data
          Candidate.of(tree, Seq(site.node -> unrolled(Seq(star(others), lastOne), q)))
      case _ => Seq.empty
