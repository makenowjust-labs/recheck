package codes.quine.labs.recheck
package repair
package edit

import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.Quantifier
import codes.quine.labs.resyntax.ast.SyntaxNode

/** EditRule makes the candidates of a kind of edit at a hot node. */
private[repair] trait EditRule:

  /** Whether the edit keeps the number of the iterations of a repetition, so it applies to one with a maximum too. */
  def keepsIterations: Boolean

  /** Returns the candidates at the site. */
  def candidates(tree: EditTree, site: Site): Seq[Candidate]

/** RepetitionRule is an [[EditRule]] of the repetitions. */
private[repair] trait RepetitionRule extends EditRule:

  final def candidates(tree: EditTree, site: Site): Seq[Candidate] =
    tree.quantifierOf(site.node).toSeq.flatMap(candidates(tree, site, _))

  /** Returns the candidates at the site, whose node is a repetition of the quantifier. */
  def candidates(tree: EditTree, site: Site, q: Quantifier): Seq[Candidate]

private[repair] object EditRule:

  /** The rules in the order of their candidates, which breaks the ties of the scores. */
  val all: Seq[EditRule] = Seq(
    MakePossessive,
    ReadUntil,
    ReduceRepetition,
    FlattenRepetition,
    UnrollRepetition,
    UnrollLastIteration,
    RemoveRepeatedAlternative,
    RewritePower,
    ExcludeEarlierAlternative,
    ExcludeLongerAlternative,
    RemoveRereadOptional,
    TrimAlternative,
    SeparateAdjacent,
    FixBoundary,
    StayOnLine,
    TrimSpaces,
    StopAtLast
  )

/** Replacement is a node and the nodes that replace it. */
private[repair] type Replacement = (SyntaxNode, Seq[NodeData])

/** Site is a hot node and the items that the matching reads after it. */
private[repair] final case class Site(node: SyntaxNode, after: Seq[SyntaxNode])
