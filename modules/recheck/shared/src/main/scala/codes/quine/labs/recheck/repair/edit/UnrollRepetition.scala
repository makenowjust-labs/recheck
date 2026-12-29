package codes.quine.labs.recheck
package repair
package edit

import codes.quine.labs.resyntax.ast.BacktrackStrategy
import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.Quantifier

/** UnrollRepetition unrolls a repetition of words with an optional separator (e.g. `(?:\w+\s?)*` to
  * `(?:\w+(?:\s\w+)*\s?)?`), or `(?:L M T)*` to `(?:L M (?:L M)* T)?` if `L` reads the characters of `T` (e.g.
  * `(?:\s*X\s*)*`).
  */
private[repair] object UnrollRepetition extends RepetitionRule:

  val keepsIterations: Boolean = false

  def candidates(tree: EditTree, site: Site, q: Quantifier): Seq[Candidate] =
    import tree.*
    import tree.writer.*
    val (body, removedCaptures) = strip(site.node.child(0))
    val elements = body.data match
      case NodeData.Sequence(_) => body.dataChildren
      case _                    => Seq.empty
    elements match
      case Seq(word, separator) if q.isUnrollable =>
        (loopOf(word), separator.data) match
          case (Some(AtomLoop(set, 1, _)), NodeData.Repeat(_, Quantifier.Question(BacktrackStrategy.Greedy))) =>
            val atom = separator.child(0)
            for _ <- setOf(atom).filter(_.intersect(set).isEmpty).toSeq
            yield
              val words = Seq(word.data, star(group(atom.data, word.data)), separator.data)
              Candidate(edit(site.node -> unrolled(words, q)), removedCaptures)
          case _ => Seq.empty
      // `(?:L M T)*` is `(?:L M (?:L M)* T)?` if `L` reads the characters of `T`, which then never meet.
      case _ if elements.size >= 3 && q.isUnrollable && !hasCapture(body) =>
        for
          first <- loopOf(elements.head).toSeq
          last <- loopOf(elements.last).toSeq
          if first.min == 0 && last.min == 0 && last.set.diff(first.set).isEmpty
        yield
          val item = elements.init.map(_.data)
          val iterations = group((item :+ star(group(item*)) :+ elements.last.data)*)
          val replacement = if q.minCount == 0 then optional(iterations) else iterations
          Candidate(edit(site.node -> Seq(replacement)), removedCaptures)
      case _ => Seq.empty
