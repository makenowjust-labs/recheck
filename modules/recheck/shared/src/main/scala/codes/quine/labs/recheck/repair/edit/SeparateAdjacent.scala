package codes.quine.labs.recheck
package repair
package edit

import codes.quine.labs.resyntax.ast.BacktrackStrategy
import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.Quantifier
import codes.quine.labs.resyntax.ast.SyntaxNode

/** SeparateAdjacent separates adjacent repetitions (possibly with an optional part between them), removing the
  * characters of the first from the start of the next, or reading the minimum of one of them if the other reads its
  * characters (e.g. `a*[ab]*` to `[ab]*`, `\s*,?\s*` to `\s*(?:,\s*)?`, and `\d+\.?\d+` to `\d+(?:\.\d+|\d)`).
  *
  * The next one may be out of the group of the first or in another (e.g. `([^;]+).*` to `([^;]+)(?:;.*)?`), and an
  * optional group after a repetition does not start with its characters (e.g. `[a ]+(b?[^ ]*)?` to
  * `[a ]+((?!a)b?[^ ]*)?`).
  */
private[repair] object SeparateAdjacent extends EditRule:

  val keepsIterations: Boolean = true

  def candidates(tree: EditTree, site: Site): Seq[Candidate] =
    val loop = tree.loopOf(site.node).toSeq
    val edits = loop.flatMap(separateNext(tree, site, _)) ++ separateOptional(tree, site) ++
      loop.flatMap(separateGroup(tree, site, _))
    edits.map(Candidate.of(tree, _))

  private def separateNext(tree: EditTree, site: Site, loop: AtomLoop): Seq[Seq[Replacement]] =
    import tree.*
    import tree.writer.*
    for
      next <- open(site.after).headOption.toSeq
      nextLoop <- loopOf(next).toSeq
      if loop.set.intersect(nextLoop.set).nonEmpty
      edited <-
        val rest = nextLoop.set.diff(loop.set)
        val edits = Seq.newBuilder[Seq[Replacement]]
        // The next one reads the characters of this one.
        if isSibling(site.node, next) && loop.set.diff(nextLoop.set).isEmpty && loop.min == 0 then
          edits += Seq(site.node -> Seq.empty)
        if rest.isEmpty && nextLoop.min > 0 then edits += Seq(next -> Seq(times(nextLoop.atom.data, nextLoop.min)))
        if nextLoop.min == 0 then
          val head = Option.when(rest.nonEmpty)(without(nextLoop.atom, nextLoop.set, loop.set))
          edits += Seq(next -> head.map(h => optional(group(h, next.data))).toSeq)
        edits.result()
    yield edited

  /** Separates the first one, which may repeat alternatives of atoms (e.g. `(\d|,)*\.?\d*` to `(\d|,)*(?:\.\d*)?`),
    * from the next one after an optional part.
    */
  private def separateOptional(tree: EditTree, site: Site): Seq[Seq[Replacement]] =
    import tree.*
    import tree.writer.*
    for
      set <- loopSetOf(site.node).toSeq
      middle <- site.after.headOption.toSeq
      next <- site.after.lift(1).toSeq
      if isSibling(middle, next)
      nextLoop <- loopOf(next).toSeq
      if nextLoop.set.subsetOf(set)
      inner <- middle.data match
        case NodeData.Repeat(_, Quantifier.Question(BacktrackStrategy.Greedy)) => Seq(middle.child(0).data)
        case _                                                                 => Seq.empty
    yield
      // Without the optional part, the next one reads only its minimum after this one.
      val replacement =
        if nextLoop.min == 0 then optional(group(inner, next.data))
        else group(disjunction(Seq(sequence(Seq(inner, next.data)), times(nextLoop.atom.data, nextLoop.min))))
      Seq(middle -> Seq(replacement), next -> Seq.empty)

  private def separateGroup(tree: EditTree, site: Site, loop: AtomLoop): Seq[Seq[Replacement]] =
    import tree.*
    import tree.writer.*

    def alternatives(n: SyntaxNode): Seq[SyntaxNode] = disjunctionIn(n).fold(Seq(unwrap(n)))(_.dataChildren)

    def isEmpty(n: SyntaxNode): Boolean = n.data match
      case NodeData.Sequence(children) => children.isEmpty
      case _                           => false

    for
      next <- site.after.headOption.toSeq
      parts <- next.data match
        case NodeData.Repeat(NodeData.Group(_, _), Quantifier.Question(BacktrackStrategy.Greedy)) =>
          Seq(alternatives(next.child(0)))
        case NodeData.Group(_, _) => Seq(alternatives(next)).filter(_.exists(isEmpty))
        case _                    => Seq.empty
      edits =
        for
          part <- parts
          starts = startSet(Seq(part)).intersect(loop.set)
          if starts.nonEmpty
        yield part -> Seq(negativeLookAhead(ClassBuilder(starts, features)), part.data)
      if edits.nonEmpty
    yield edits

  private def isSibling(a: SyntaxNode, b: SyntaxNode): Boolean = (a.parent, b.parent) match
    case (Some(p), Some(q)) => p eq q
    case _                  => false
