package codes.quine.labs.recheck
package repair
package edit

/** ScanToStart puts a negative look-behind of `E` and `E` read up to the first `P` before the pattern, as
  * `(?<!E)(?:(?!P)E)*` (e.g. `foo[a-z]*bar` to `(?<![a-z])(?:(?!foo)[a-z])*foo[a-z]*bar`, and `; *(Pixel.*)x` to
  * `(?<!.)(?:(?!; *Pixel).)*; *(Pixel.*)x`), without the captures of `P` in the look-ahead.
  *
  * It moves the start of a match, so `\K` before `P` keeps the start if the dialect has it, where the start of a search
  * is another start (as `(?:(?<!E)|\G)(?:(?!P)E)*\K`), and else the match is not kept.
  */
private[repair] final class ScanToStart(nodes: StartNodeReader):

  import nodes.*
  import nodes.tree.*
  import nodes.tree.writer.*

  def candidates(prefixes: Seq[StartPrefix]): Seq[Candidate] =
    if features.hasBackslashCut || !kept.contains(0) then prefixes.map(scanToStart) else Seq.empty

  private def scanToStart(prefix: StartPrefix): Candidate =
    val body = plain(prefix.repeated.child(0))
    val lookBehind = negativeLookBehind(inLookAround(body.data))
    val scan = star(upTo(prefix.stop, body))
    // A repeated search starts in the middle of what `E` reads after a match.
    val added =
      if features.hasBackslashCut then Seq(group(disjunction(Seq(lookBehind, searchBegin))), scan, cut)
      else Seq(lookBehind, scan)
    Candidate(edit(root -> (added :+ root.data)))
