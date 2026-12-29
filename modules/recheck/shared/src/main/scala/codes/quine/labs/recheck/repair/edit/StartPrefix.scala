package codes.quine.labs.recheck
package repair
package edit

import codes.quine.labs.resyntax.ast.BacktrackStrategy
import codes.quine.labs.resyntax.ast.GroupKind
import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.SourceLocation
import codes.quine.labs.resyntax.ast.SyntaxNode
import codes.quine.labs.resyntax.charset.CharSet

/** StartPrefix is the items `P` at the start of a pattern before a repetition of a fixed-width `E`, where the groups
  * around the repetition are opened.
  *
  * `stop` is the items that tell the first `P`: a match from it reaches what one from a later `P` does.
  */
private[repair] final case class StartPrefix(items: Seq[SyntaxNode], repeated: SyntaxNode, stop: Seq[SyntaxNode])

/** StartPrefixFinder lists the prefixes of a pattern where the prefix or the repetition is hot. */
private[repair] final class StartPrefixFinder(nodes: StartNodeReader, hot: SourceLocation => Boolean):

  import nodes.*
  import nodes.tree.*

  def find(): LazyList[StartPrefix] =
    for
      (prefix, repeated) <- splits(Seq(root))
      if prefix.nonEmpty
      if quantifierOf(repeated).exists(_.strategy != BacktrackStrategy.Possessive)
      // A fixed width is what a look-behind of any dialect may have.
      word <- setWord(plain(repeated.child(0)))
      // The restarts of the search make `P` hot too.
      if (repeated +: prefix).exists(n => hot(n.loc))
      items <- stopOf(prefix, word)
      // A look-ahead of the skippable items at the end tells nothing.
      stop = items.take(items.lastIndexWhere(!isSkippable(_)) + 1)
      if stop.nonEmpty
    yield StartPrefix(prefix, repeated, stop)

  /** Returns the ways to split the items at the start into the items before a repetition and the repetition. */
  private def splits(ns: Seq[SyntaxNode]): LazyList[(Seq[SyntaxNode], SyntaxNode)] = ns match
    case Seq()     => LazyList.empty
    case n +: rest =>
      val inside = n.data match
        case NodeData.Repeat(_, q) if q.maxCount.isEmpty   => LazyList((Seq.empty, n))
        case NodeData.Sequence(_)                          => splits(n.dataChildren)
        case NodeData.Group(kind, _) if kind.isTransparent => splits(Seq(n.child(0)))
        // A repetition at the start of a look-ahead reads in turn too.
        case NodeData.Group(_: GroupKind.PositiveLookAhead, _) => splits(Seq(n.child(0))).filter(_._1.isEmpty)
        case _                                                 => LazyList.empty
      inside #::: splits(rest).map((before, repeated) => (n +: before, repeated))

  /** Returns the items that the first `P` starts with, which are only one iteration of the first item if it is a
    * repetition of words and the others may read nothing, as `E` reads what the others do (e.g. `(?:a|b)` of
    * `(?:a|b)+;?.*`).
    */
  private def stopOf(p: Seq[SyntaxNode], word: Seq[CharSet]): Option[Seq[SyntaxNode]] =
    if endsFirst(p, word) then Some(p)
    else
      for
        e <- Option.when(!hasReference && word.size == 1)(word.head)
        first <- p.headOption
        if p.tail.forall(isSkippable)
        once = if quantifierOf(first).exists(_.minCount == 1) then first.child(0) else first
        ws <- words(once)
        if endFirst(ws) && inLineSet(p.flatMap(atoms)).subsetOf(e)
      yield Seq(once)

  /** Whether a later `P` in what `E` reads, which is `word`, ends no earlier than the first one, so that the first one
    * reaches what a later one does if `E` reads the characters of `P`.
    *
    * It does if `P` has a fixed width, if every match of `P` has a prefix of the same length that matches too, or if a
    * later `P` starts after the shortest match of the first one: no word of `P` is inside another and ends before it
    * for alternatives of words, and else the first atoms read none of the characters of the rest.
    *
    * `P` may read a line terminator that `E` does not among others (e.g. `[^;]` and `.`), which differs only over
    * lines.
    */
  private def endsFirst(p: Seq[SyntaxNode], word: Seq[CharSet]): Boolean =
    def startsWithOthers(e: CharSet): Boolean = p.headOption
      .flatMap(leading)
      .exists: firsts =>
        val rest = inLineSet(p.flatMap(atoms).filterNot(a => firsts.exists(_ eq a)))
        val start = inLineSet(firsts)
        firsts.forall(setOf(_).nonEmpty) && start.intersect(rest).isEmpty && start.union(rest).subsetOf(e)

    setWordOf(p).nonEmpty || (!hasReference && (word match
      case Seq(e) if uniformOf(p).exists(_ >= 1) && inLineSet(p.flatMap(atoms)).subsetOf(e) => true
      case Seq(e)                                                                           =>
        wordsOf(p).fold(startsWithOthers(e))(ws => endFirst(ws) && CharSet.union(ws.flatten).subsetOf(e))
      case _ => false))

  /** Whether no word is inside another and ends before it. */
  private def endFirst(ws: Seq[Seq[CharSet]]): Boolean = !ws.exists: a =>
    ws.exists(b => (1 until a.size - b.size).exists(k => a.drop(k).zip(b).forall(_.intersect(_).nonEmpty)))

  /** The first atoms of the node, one for each alternative, if it reads one once first in each way. */
  private def leading(n: SyntaxNode): Option[Seq[SyntaxNode]] = n.data match
    case NodeData.Sequence(_)                          => n.dataChildren.headOption.flatMap(leading)
    case NodeData.Disjunction(_)                       => traverse(n.dataChildren)(leading).map(_.flatten)
    case NodeData.Group(kind, _) if kind.isTransparent => leading(n.child(0))
    case data                                          => Option.when(data.isAtom)(Seq(n))

  /** The length of the shortest matches of the node, if every match has a prefix of this length that matches too, as
    * fixed items followed by a repetition of a fixed-width body do (e.g. `version/[\w.]+`).
    */
  private def uniform(n: SyntaxNode): Option[Int] = n.data match
    case NodeData.Sequence(_)    => uniformOf(n.dataChildren)
    case NodeData.Disjunction(_) =>
      n.dataChildren.map(uniform).distinct match
        case Seq(m) => m
        case _      => None
    case NodeData.Group(kind, _) if kind.isTransparent                       => uniform(n.child(0))
    case NodeData.Repeat(_, q) if q.strategy != BacktrackStrategy.Possessive =>
      fixedWord(n.child(0)).filter(_.nonEmpty).map(_.size * q.minCount)
    case _ => fixedWord(n).map(_.size)

  private def uniformOf(ns: Seq[SyntaxNode]): Option[Int] = ns match
    case Seq() => Some(0)
    case _     => for w <- fixedWordOf(ns.init); m <- uniform(ns.last) yield w.size + m

  /** The characters of the atoms without the line terminators, unless an atom reads only them. */
  private def inLineSet(atoms: Seq[SyntaxNode]): CharSet =
    CharSet.union(
      atoms
        .flatMap(setOf)
        .map: set =>
          val inLine = set.diff(StartPrefixFinder.LineTerminators)
          if inLine.isEmpty then set else inLine
    )

private[repair] object StartPrefixFinder:

  /** The characters that `.` does not read in a dialect. */
  private val LineTerminators = CharSet.of(0x0a, 0x0d, 0x85, 0x2028, 0x2029)
