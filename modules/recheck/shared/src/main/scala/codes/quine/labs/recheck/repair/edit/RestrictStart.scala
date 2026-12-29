package codes.quine.labs.recheck
package repair
package edit

import codes.quine.labs.resyntax.ast.SourceLocation

/** RestrictStart restricts the starts of a search that reads a repetition of a fixed-width `E` at the start or after
  * some items `P`, either of which is hot, so that a match starts only once in what `E` reads in turn.
  *
  * [[GuardStart]] is the edits of a repetition at the start, and [[StartAtLast]] and [[ScanToStart]] are the ones of a
  * repetition after `P`, which are the items up to the repetition in the groups around it (see [[StartPrefix]]).
  * [[SkipEscape]] and [[StopAtStart]] are the edits for the repetitions after `P` that read `P`, which make a match not
  * start there or stop at it.
  *
  * It edits the whole pattern, so it is not an [[EditRule]] of a hot node.
  */
private[repair] object RestrictStart:

  /** Returns the candidates of the pattern, where `hot` tells whether a location is hot. */
  def candidates(tree: EditTree, hot: SourceLocation => Boolean): Seq[Candidate] =
    if !tree.ir.needsSigmaStarAtBegin then Seq.empty
    else
      val nodes = StartNodeReader(tree)
      val prefixes = StartPrefixFinder(nodes, hot).find()
      GuardStart(nodes, hot).candidates ++ StartAtLast(nodes).candidates(prefixes) ++
        ScanToStart(nodes).candidates(prefixes) ++ SkipEscape(nodes, hot).candidates ++
        StopAtStart(nodes, hot).candidates
