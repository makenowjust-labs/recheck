package codes.quine.labs.recheck
package repair
package edit

import codes.quine.labs.resyntax.ast.SourceLocation

/** SkipEscape puts a negative look-behind of `X` before the pattern, where a repetition after `P` reads an escape of
  * `X` and a character that `P` starts with (e.g. `"(?:[^"\\]|\\.)*"` to `(?<!\\)"(?:[^"\\]|\\.)*"`), so a match does
  * not start at a `P` that the repetition reads.
  *
  * A match after `X` goes away, so it is a fallback.
  */
private[repair] final class SkipEscape(nodes: StartNodeReader, hot: SourceLocation => Boolean):

  import nodes.*
  import nodes.tree.*
  import nodes.tree.writer.*

  def candidates: Seq[Candidate] =
    val found =
      for
        start <- StartFinder(nodes).find(items(root)).head
        first = readSet(start.items)
        loop <- start.after.headOption.toSeq
        if quantifierOf(loop).exists(_.maxCount.isEmpty) && (loop +: start.items).exists(n => hot(n.loc))
        disjunction <- disjunctionIn(loop.child(0)).toSeq
        alternative <- disjunction.dataChildren
        case escape +: escaped <- Seq(open(items(alternative)))
        set <- setOf(escape).toSeq
        if set.intersect(first).isEmpty && startSet(escaped).intersect(first).nonEmpty
        lookBehind = negativeLookBehind(escape.data)
        if !start.items.exists(_.data == lookBehind)
      yield lookBehind
    found.distinct.map(lookBehind => Candidate(edit(root -> Seq(lookBehind, root.data)), isFallback = true))
