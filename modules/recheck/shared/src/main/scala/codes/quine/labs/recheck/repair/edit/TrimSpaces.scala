package codes.quine.labs.recheck
package repair
package edit

import codes.quine.labs.resyntax.ast.BacktrackStrategy
import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.Quantifier

/** TrimSpaces reads a repetition before a repetition of `S` as words without `S` and the `S` between them, so only the
  * latter reads the `S` at the end (e.g. `(.+?)\s*$` to `(\S+(?:\s+\S+)*)\s*$` with `s`).
  *
  * The words may also exclude the fixed items after the repetition of `S` (e.g. `}` of `(.+?)\s*\}`), or only not start
  * with the first of them after `S` (e.g. `(.+?)\s+\(` to `(\S+(?:\s+[^\s\(]\S*)*)\s+\(`), and `S` may come before the
  * first word, unless the item before reads it.
  */
private[repair] object TrimSpaces extends RepetitionRule:

  val keepsIterations: Boolean = false

  def candidates(tree: EditTree, site: Site, q: Quantifier): Seq[Candidate] =
    import tree.*
    import tree.writer.*
    val after = open(site.after)
    for
      set <- setOf(site.node.child(0)).toSeq
      if q.strategy != BacktrackStrategy.Possessive && q.minCount <= 1
      next <- after.headOption.toSeq
      (space, spaces) <- next.data match
        case NodeData.Repeat(_, q) if q.minCount <= 1 && q.maxCount.isEmpty =>
          val atom = next.child(0)
          setOf(atom).map((atom, _)).toSeq
        case _ => Seq.empty
      if set.intersect(spaces).nonEmpty && set.diff(spaces).nonEmpty
      between = if spaces.subsetOf(set) then space.data else without(space, spaces, spaces.diff(set))
      delimiter = after.tail.takeWhile(setWord(_).exists(_.nonEmpty))
      delimited = setWordOf(delimiter).toSeq.flatMap:
        case Seq()     => Seq.empty
        case Seq(stop) =>
          val rest = set.diff(stop)
          Option.when(rest.diff(spaces).nonEmpty)(outside(space, spaces, rest))
        case _ => Seq(group(negativeLookAhead(sequence(delimiter.map(_.data))), outside(space, spaces, set)))
      any = outside(space, spaces, set)
      headed =
        for
          stop <- setWordOf(delimiter).flatMap(_.headOption).toSeq
          rest = set.diff(stop)
          if set.intersect(stop).nonEmpty && rest.diff(spaces).nonEmpty
        yield (any, star(group(plus(between), outside(space, spaces, rest), star(any))))
      (word, rest) <- (any +: delimited).map(word => (word, star(group(plus(between), plus(word))))) ++ headed
      words <-
        if q.minCount == 1 then Seq(Seq(plus(word), rest), Seq(star(between), plus(word), rest))
        else Seq(Seq(optional(group(plus(word), rest))), Seq(star(word), rest))
    yield Candidate.of(tree, Seq(site.node -> words))
