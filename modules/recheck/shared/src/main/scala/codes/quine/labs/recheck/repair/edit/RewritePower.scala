package codes.quine.labs.recheck
package repair
package edit

import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.Quantifier

/** RewritePower writes a repetition of the powers of a word `u` with its least power `u^p` and the least power of each
  * other remainder modulo `p`, as concatenations of the alternatives, which read a string in one way (e.g.
  * `(?:aa|aaa)*` to `(?:aa)*(?:aaa)?`). A kept capture of the alternatives captures the last iteration with the
  * repetition of `u^p` before it (e.g. `(aa|aaa)*` to `(?:(?:aa)*(aa|aaa))?`).
  */
private[repair] object RewritePower extends RepetitionRule:

  val keepsIterations: Boolean = false

  def candidates(tree: EditTree, site: Site, q: Quantifier): Seq[Candidate] =
    import tree.*
    import tree.writer.*
    val (body, outerRemoved) = strip(site.node.child(0))
    val (capture, inner, removedCaptures) = body.data match
      case NodeData.Group(kind, _) if kind.isCapture =>
        val (stripped, innerRemoved) = strip(body.child(0))
        (Some(body), stripped, outerRemoved ++ innerRemoved)
      case _ => (None, body, outerRemoved)
    val alternatives = inner.data match
      case NodeData.Disjunction(_) if !inner.dataChildren.exists(hasCapture) => inner.dataChildren
      case _                                                                 => Seq.empty
    for
      words <- traverse(alternatives)(setWord(_).filter(_.nonEmpty)).toSeq
      if words.size >= 2 && q.isUnrollable
      length = words.map(_.size).reduce((a, b) => BigInt(a).gcd(BigInt(b)).toInt)
      shortest = words.minBy(_.size)
      u <- (1 to length)
        .filter(length % _ == 0)
        .map(shortest.take)
        .find(u => words.forall(w => w == Seq.fill(w.size / u.size)(u).flatten))
    yield
      val powers = words.map(_.size / u.size)
      val p = powers.min
      // The alternatives in turn of the least power with each remainder modulo `p`.
      val least = Array.fill(p)(Option.empty[Seq[Int]])
      least(0) = Some(Seq.empty)
      var changed = true
      while changed do
        changed = false
        for r <- 0 until p; path <- least(r); k <- powers.indices do
          val next = path :+ k
          val r1 = next.map(powers).sum % p
          if least(r1).forall(_.map(powers).sum > next.map(powers).sum) then
            least(r1) = Some(next)
            changed = true
      val first = Seq(powers.indexOf(p))
      val rest = least.toSeq.drop(1).flatten.sortBy(_.map(powers).sum)
      def choice(paths: Seq[Seq[Int]]): NodeData = paths.map(path => sequence(path.map(alternatives(_).data))) match
        case Seq(n) => n
        case ns     => disjunction(ns)
      def grouped(n: NodeData): NodeData = if n.isAtom then n else group(n)
      val loop = star(grouped(alternatives(first.head).data))
      val replacement = capture match
        case None if q.minCount == 0 => loop +: Option.when(rest.nonEmpty)(optional(grouped(choice(rest)))).toSeq
        case None                    => Seq(loop, grouped(choice(first +: rest)))
        case Some(capture)           => unrolled(Seq(loop, withChildren(capture, Seq(choice(first +: rest)))), q)
      Candidate(edit(site.node -> replacement), removedCaptures)
