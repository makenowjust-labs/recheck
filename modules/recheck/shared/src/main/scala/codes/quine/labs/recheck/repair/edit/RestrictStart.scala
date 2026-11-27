package codes.quine.labs.recheck
package repair
package edit

import codes.quine.labs.resyntax.ast.BacktrackStrategy
import codes.quine.labs.resyntax.ast.GroupKind
import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.Quantifier
import codes.quine.labs.resyntax.ast.SourceLocation
import codes.quine.labs.resyntax.ast.SyntaxNode
import codes.quine.labs.resyntax.charset.CharSet
import codes.quine.labs.resyntax.ir.IRNodeData

/** RestrictStart restricts the starts of a search whose items `P` at the start (possibly none) are followed by a
  * repetition of a fixed-width `E`, either of which is hot, by a negative look-behind of `E` and `E` read up to the
  * first `P` before it, as `(?<!E)(?:(?!P)E)*`, so a match starts only at the first `P` in what `E` reads in turn (e.g.
  * `\s*$` to `(?<!\s)\s*$`, `foo[a-z]*bar` to `(?<![a-z])(?:(?!foo)[a-z])*foo[a-z]*bar`, and `; *(Pixel.*)x` to
  * `(?<!.)(?:(?!; *Pixel).)*; *(Pixel.*)x`). `P` is the items up to the repetition in the groups around it, without the
  * captures in the look-ahead. Without `P`, it does not move the start of a match. With `P`, it does, so `\K` before
  * `P` keeps the start if the dialect has it, and else the match is not kept.
  *
  * It edits the whole pattern, so it is not an [[EditRule]] of a hot node.
  */
private[repair] object RestrictStart:

  /** Returns the candidates of the pattern, where `hot` tells whether a location is hot. */
  def candidates(tree: EditTree, hot: SourceLocation => Boolean): Seq[Candidate] =
    restrictStart(tree, hot).map(Candidate(_))

  private def restrictStart(tree: EditTree, hot: SourceLocation => Boolean): Seq[NodeData] =
    import tree.*
    def isOpened(kind: GroupKind): Boolean = kind == GroupKind.NonCapture || isCapture(kind)

    // The ways to split the items at the start into the items before a repetition and the repetition, where the groups
    // around the repetition are opened.
    def splits(ns: Seq[SyntaxNode]): LazyList[(Seq[SyntaxNode], SyntaxNode)] = ns match
      case Seq()     => LazyList.empty
      case n +: rest =>
        val inside = n.data match
          case NodeData.Repeat(_, q) if min(q).nonEmpty  => LazyList((Seq.empty, n))
          case NodeData.Sequence(_)                      => splits(n.dataChildren)
          case NodeData.Group(kind, _) if isOpened(kind) => splits(Seq(n.child(0)))
          // A repetition at the start of a look-ahead reads in turn too, and its look-behind keeps the start of a match.
          case NodeData.Group(_: GroupKind.PositiveLookAhead, _) => splits(Seq(n.child(0))).filter(_._1.isEmpty)
          case _                                                 => LazyList.empty
        inside #::: splits(rest).map((before, repeated) => (n +: before, repeated))

    // `D` of `(?:(?!X)D)`, which is read up to the first `X` (see `ReadUntil`).
    def plain(n: SyntaxNode): SyntaxNode = n.data match
      case NodeData.Group(GroupKind.NonCapture, _) =>
        items(n.child(0)).map(_.data) match
          case Seq(NodeData.Group(_: GroupKind.NegativeLookAhead, _), _) => items(n.child(0))(1)
          case _                                                         => n
      case _ => n

    // The first atoms of the node, one for each alternative, if it reads one once first in each way.
    def leading(n: SyntaxNode): Option[Seq[SyntaxNode]] = n.data match
      case NodeData.Sequence(_)    => n.dataChildren.headOption.flatMap(leading)
      case NodeData.Disjunction(_) =>
        n.dataChildren.foldLeft(Option(Seq.empty[SyntaxNode]))((firsts, a) =>
          firsts.flatMap(fs => leading(a).map(fs ++ _))
        )
      case NodeData.Group(kind, _) if isOpened(kind) => leading(n.child(0))
      case _                                         => Option.when(isAtom(n))(Seq(n))

    // The words of the alternatives of the node, if each reads a fixed number of atoms.
    def words(n: SyntaxNode): Option[Seq[Seq[CharSet]]] = n.data match
      case NodeData.Disjunction(_) =>
        n.dataChildren.foldLeft(Option(Seq.empty[Seq[CharSet]]))((ws, a) => ws.flatMap(w => words(a).map(w ++ _)))
      case NodeData.Group(kind, _) if isOpened(kind) => words(n.child(0))
      case _                                         => setWord(n).filter(_.nonEmpty).map(Seq(_))

    // The words of the alternatives of the items in turn.
    def wordsOf(ns: Seq[SyntaxNode]): Option[Seq[Seq[CharSet]]] = ns match
      case Seq(n) => words(n)
      case _      => setWordOf(ns).filter(_.nonEmpty).map(Seq(_))

    // The sets that the node reads in turn, if it reads a fixed number of atoms, out of the captures too.
    def fixedWord(n: SyntaxNode): Option[Seq[CharSet]] = n.data match
      case NodeData.Sequence(_)                      => fixedWordOf(n.dataChildren)
      case NodeData.Group(kind, _) if isOpened(kind) => fixedWord(n.child(0))
      case _                                         => setWord(n)

    def fixedWordOf(ns: Seq[SyntaxNode]): Option[Seq[CharSet]] =
      ns.foldLeft(Option(Seq.empty[CharSet]))((word, n) => word.flatMap(w => fixedWord(n).map(w ++ _)))

    // The length of the shortest matches of the node, if every match has a prefix of this length that matches too, as
    // fixed items followed by a repetition of a fixed-width body do (e.g. `version/[\w.]+`).
    def uniform(n: SyntaxNode): Option[Int] = n.data match
      case NodeData.Sequence(_)    => uniformOf(n.dataChildren)
      case NodeData.Disjunction(_) =>
        n.dataChildren.map(uniform).distinct match
          case Seq(m) => m
          case _      => None
      case NodeData.Group(kind, _) if isOpened(kind)                           => uniform(n.child(0))
      case NodeData.Repeat(_, q) if q.strategy != BacktrackStrategy.Possessive =>
        fixedWord(n.child(0)).filter(_.nonEmpty).map(_.size * minimumCount(q))
      case _ => fixedWord(n).map(_.size)

    def uniformOf(ns: Seq[SyntaxNode]): Option[Int] = ns match
      case Seq() => Some(0)
      case _     => for w <- fixedWordOf(ns.init); m <- uniform(ns.last) yield w.size + m

    def atoms(n: SyntaxNode): Seq[SyntaxNode] = if isAtom(n) then Seq(n) else children(n).flatMap(atoms)

    def union(sets: Seq[CharSet]): CharSet = sets.foldLeft(CharSet.empty)(_.union(_))

    val referred = ir.node.exists:
      case _: IRNodeData.BackReference | _: IRNodeData.Conditional => true
      case _                                                       => false

    // A later `P` in what `E` reads ends no earlier than the first one, if `P` has a fixed width, if every match of `P`
    // has a prefix of the same length that matches too, or if a later `P` starts after the shortest match of the first
    // one: no word of `P` starts in another for alternatives of words, and else the first atoms read none of the
    // characters of the rest. `E` reads the characters of `P` then, so the first one reaches what a later one does.
    def endsFirst(p: Seq[SyntaxNode], word: Seq[CharSet]): Boolean =
      setWordOf(p).nonEmpty || (!referred && (word match
        case Seq(e) if uniformOf(p).exists(_ >= 1) && union(p.flatMap(atoms).flatMap(setOf)).subsetOf(e) => true
        case Seq(e)                                                                                      =>
          wordsOf(p) match
            case Some(ws) =>
              val overlaps = ws.exists: a =>
                (1 until a.size).exists(k => ws.exists(b => a.drop(k).zip(b).forall(_.intersect(_).nonEmpty)))
              !overlaps && union(ws.flatten).subsetOf(e)
            case None =>
              p.headOption
                .flatMap(leading)
                .exists: firsts =>
                  val sets = firsts.flatMap(setOf)
                  val rest = union(p.flatMap(atoms).filterNot(a => firsts.exists(_ eq a)).flatMap(setOf))
                  sets.size == firsts.size && union(sets).intersect(rest).isEmpty && union(sets).union(rest).subsetOf(e)
        case _ => false))

    val restricted =
      for
        (prefix, repeated) <- splits(Seq(root))
        (body, q) <- repeated.data match
          case NodeData.Repeat(_, q) => Some((plain(repeated.child(0)), q))
          case _                     => None
        // A fixed width is what a look-behind of any dialect may have.
        word <- setWord(body)
        // The restarts of the search make `P` hot too.
        if ir.needsSigmaStarAtBegin && (repeated +: prefix).exists(n => hot(n.loc))
        if q.strategy != BacktrackStrategy.Possessive
        cut = prefix.nonEmpty && features.hasBackslashCut
        if prefix.isEmpty || cut || !kept.contains(0)
        if prefix.isEmpty || endsFirst(prefix, word)
      yield (prefix, body, cut)
    restricted.toList.map: (prefix, body, cut) =>
      val opened = body.data match
        case NodeData.Group(GroupKind.NonCapture, _) => body.child(0)
        case _                                       => body
      val lookBehind = negativeLookBehind(opened.data)
      if prefix.isEmpty then edit(root -> Seq(lookBehind, root.data))
      else
        val scan = (setOf(body), setWordOf(prefix)) match
          case (Some(set), Some(Seq(stop))) if set.diff(stop).nonEmpty => without(body, set, stop)
          case _                                                       =>
            // The look-ahead is a group for the alternatives of `P` already.
            val inside = sequence(prefix.map(uncaptured)) match
              case NodeData.Group(GroupKind.NonCapture, child) => child
              case p                                           => p
            group(negativeLookAhead(inside), opened.data)
        val k = Option.when(cut)(tree.cut)
        edit(root -> (Seq(lookBehind, repeat(scan, Quantifier.Star(BacktrackStrategy.Greedy))) ++ k :+ root.data))
