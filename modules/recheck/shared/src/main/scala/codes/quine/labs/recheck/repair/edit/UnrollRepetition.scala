package codes.quine.labs.recheck
package repair
package edit

import codes.quine.labs.resyntax.ast.BacktrackStrategy
import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.Quantifier
import codes.quine.labs.resyntax.ast.SyntaxNode

/** UnrollRepetition unrolls a repetition of words with an optional separator (e.g. `(?:\w+\s?)*` to
  * `(?:\w+(?:\s\w+)*\s?)?`), or `(?:L M T)*` to `(?:L M (?:L M)* T)?` if `L` reads the characters of `T` (e.g.
  * `(?:\s*X\s*)*`).
  */
private[repair] object UnrollRepetition extends EditRule:

  val keepsIterations: Boolean = false

  def candidates(tree: EditTree, site: Site): Seq[Candidate] = site.node.data match
    case NodeData.Repeat(_, q) => unrollRepetition(tree, site.node, q).toSeq
    case _                     => Seq.empty

  private def unrollRepetition(tree: EditTree, n: SyntaxNode, q: Quantifier): Option[Candidate] =
    import tree.*
    val (body, removedCaptures) = strip(n.child(0))
    val elements = body.data match
      case NodeData.Sequence(_) => body.dataChildren
      case _                    => Seq.empty
    elements match
      case Seq(word, separator) if q.strategy == BacktrackStrategy.Greedy =>
        (loopOf(word), separator.data) match
          case (Some(AtomLoop(set, 1, _)), NodeData.Repeat(_, Quantifier.Question(BacktrackStrategy.Greedy))) =>
            val atom = separator.child(0)
            setOf(atom)
              .filter(s => s.intersect(set).isEmpty)
              .flatMap: _ =>
                val unrolled = Seq(
                  word.data,
                  repeat(group(atom.data, word.data), Quantifier.Star(BacktrackStrategy.Greedy)),
                  separator.data
                )
                min(q)
                  .collect:
                    case 0 => Seq(repeat(group(unrolled*), Quantifier.Question(BacktrackStrategy.Greedy)))
                    case 1 => unrolled
                  .map(nodes => Candidate(edit(n -> nodes), removedCaptures))
          case _ => None
      // `(?:L M T)*` is `(?:L M (?:L M)* T)?` if `L` reads the characters of `T`, which then never meet.
      case _ if elements.size >= 3 && q.strategy == BacktrackStrategy.Greedy && !hasCapture(body) =>
        for
          first <- loopOf(elements.head)
          last <- loopOf(elements.last)
          if first.min == 0 && last.min == 0 && last.set.diff(first.set).isEmpty
          m <- min(q)
          if m <= 1
        yield
          val item = elements.init.map(_.data)
          val unrolled =
            group((item :+ repeat(group(item*), Quantifier.Star(BacktrackStrategy.Greedy))) :+ elements.last.data*)
          val replacement = if m == 0 then repeat(unrolled, Quantifier.Question(BacktrackStrategy.Greedy)) else unrolled
          Candidate(edit(n -> Seq(replacement)), removedCaptures)
      case _ => None
