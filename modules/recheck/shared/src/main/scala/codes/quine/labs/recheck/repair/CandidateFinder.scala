package codes.quine.labs.recheck
package repair

import scala.collection.mutable

import codes.quine.labs.recheck.repair.edit.EditRule
import codes.quine.labs.recheck.repair.edit.EditTree
import codes.quine.labs.recheck.repair.edit.Replacement
import codes.quine.labs.recheck.repair.edit.RestrictStart
import codes.quine.labs.recheck.repair.edit.Site
import codes.quine.labs.recheck.repair.edit.data
import codes.quine.labs.recheck.repair.edit.isAtom
import codes.quine.labs.recheck.repair.edit.isTransparent
import codes.quine.labs.recheck.repair.edit.isWithin
import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.SourceLocation
import codes.quine.labs.resyntax.ast.SyntaxNode
import codes.quine.labs.resyntax.ir.IRPattern

/** Candidate is an edited syntax tree of a pattern, which may remove the captures of the groups at `removedCaptures`
  * (the groups no longer capture).
  *
  * An `isFallback` one comes after the others that make the pattern as good. `replacements` are the nodes that it
  * replaces, if it can be made with the same edits at other places. One with `insteadOf` is only for when the earlier
  * candidate of that node changes an example, since both repair the same.
  */
private[repair] final case class Candidate(
    node: NodeData,
    removedCaptures: Seq[SourceLocation] = Seq.empty,
    isFallback: Boolean = false,
    replacements: Seq[Replacement] = Seq.empty,
    insteadOf: Option[NodeData] = None
)

private[repair] object Candidate:

  /** Returns the candidate replacing the nodes, which can be made with the same edits at other places. */
  def of(tree: EditTree, replacements: Seq[Replacement], isFallback: Boolean = false): Candidate =
    Candidate(tree.edit(replacements*), Seq.empty, isFallback, replacements)

/** CandidateFinder lists the edits of a pattern around the atoms of a hotspot, which may remove the ambiguity there:
  * the edits of [[edit.EditRule.all]] at the hot nodes, the same edits at once at all the hot nodes that are the same
  * before the same item (e.g. `(.+),(.+),` to `(.[^,]*),(.[^,]*),`), and then [[edit.RestrictStart]].
  *
  * A repetition with a maximum has only the edits that keep the number of the iterations.
  *
  * An edit does not copy a capture, and it removes only the captures not in `kept`, which are the indices of the
  * captures that a repair keeps.
  */
private[repair] final class CandidateFinder(
    root: SyntaxNode,
    ir: IRPattern,
    features: RepairFeatureSet,
    kept: Set[Int]
):

  private val tree = EditTree(root, ir, features, kept)

  /** Lists the candidates around the atoms at the spots. */
  def find(spots: Set[SourceLocation]): Seq[Candidate] =
    val hot = mutable.LinkedHashSet.empty[SyntaxNode]

    def overlaps(loc: SourceLocation): Boolean = spots.exists(s => s.start < loc.end && loc.start < s.end)

    def walk(n: SyntaxNode): Unit =
      if n.data.isAtom && overlaps(n.loc) then hot ++= n.ancestors
      tree.children(n).foreach(walk)

    walk(root)

    // The items that the matching reads after the node, out of the groups and the alternatives that end with it.
    def after(n: SyntaxNode): LazyList[SyntaxNode] =
      n.parent match
        case None         => LazyList.empty
        case Some(parent) =>
          parent.data match
            case NodeData.Sequence(_)                          => LazyList.from(n.nextSiblings) #::: after(parent)
            case NodeData.Disjunction(_)                       => after(parent)
            case _ if tree.isBranch(n)                         => after(parent)
            case NodeData.Group(kind, _) if kind.isTransparent => after(parent)
            case _                                             => LazyList.empty

    // A repetition read at most once has no edits. A large maximum makes a repetition as slow as one without it, but
    // only the edits that keep the number of the iterations apply to it.
    def applies(rule: EditRule, n: SyntaxNode): Boolean = n.data match
      case NodeData.Repeat(_, q) => q.maxCount.forall(_ > 1 && rule.keepsIterations)
      case _                     => true

    val found = for n <- hot.toSeq; rule <- EditRule.all if applies(rule, n)
    yield
      val site = Site(n, after(n))
      // Two nodes are similar if they are the same and read up to the same item.
      val next = site.after.find(!tree.isSkippable(_)).map(_.data)
      ((rule, n.data, next), rule.candidates(tree, site))
    val candidates = found.flatMap(_._2) ++ together(found) ++ RestrictStart.candidates(tree, overlaps)
    candidates.distinctBy(c => (c.node, c.removedCaptures, c.isFallback))

  /** Returns the candidates that make the edits at all the nodes with the same key at once, the first ones of the
    * nodes, then the second ones, and so on, as a rule makes the edits in the same order.
    */
  private def together(found: Seq[((EditRule, NodeData, Option[NodeData]), Seq[Candidate])]): Seq[Candidate] =
    def overlaps(a: SyntaxNode, b: SyntaxNode): Boolean = a.isWithin(b) || b.isWithin(a)

    for
      key <- found.map(_._1).distinct
      sites = found.collect { case (`key`, candidates) if candidates.nonEmpty => candidates }
      if sites.size >= 2
      edits <- sites.map(_.take(sites.map(_.size).min)).transpose
      if edits.forall(_.replacements.nonEmpty)
      // An edit that replaces a node of an earlier one is left out.
      replacements = edits.foldLeft(Seq.empty[Replacement]): (taken, edit) =>
        if edit.replacements.exists((n, _) => taken.exists((m, _) => overlaps(n, m))) then taken
        else taken ++ edit.replacements
      if replacements.size > edits.head.replacements.size
    yield Candidate.of(tree, replacements, edits.head.isFallback)
