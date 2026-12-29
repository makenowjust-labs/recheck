package codes.quine.labs.recheck
package repair

import scala.collection.mutable

import codes.quine.labs.resyntax.ast.BacktrackStrategy
import codes.quine.labs.resyntax.charset.CharSet
import codes.quine.labs.resyntax.ir.IRBacktrackControl
import codes.quine.labs.resyntax.ir.IRCondition
import codes.quine.labs.resyntax.ir.IREmptyIteration
import codes.quine.labs.resyntax.ir.IRNode
import codes.quine.labs.resyntax.ir.IRNodeData
import codes.quine.labs.resyntax.ir.IRNodeData.*
import codes.quine.labs.resyntax.ir.IRPattern
import codes.quine.labs.resyntax.ir.IRQuantifier

/** MarkedPattern is a pattern with a mark after each of its branches, which are the whole, each alternative, each
  * branch of a conditional, and each optional part with and without it, and the functions that make the node matching
  * only by each of them.
  *
  * The marks tell the branches that a match goes through, since another branch may match the same. An alternative comes
  * before its parts, which may match nothing (e.g. `d?` of `(?!.*d)\w+d?`).
  */
private[repair] final case class MarkedPattern(ir: IRPattern, branches: IndexedSeq[() => IRNode])

private[repair] object MarkedPattern:

  /** Returns the name of the mark, which no name in a pattern is, as it has `)`. */
  private def nameOf(branch: Int): String = s")$branch"

  /** Returns the indices of the branches from the marks of a match. */
  def branchesOf(marks: Iterable[String]): Set[Int] = marks.collect { case s")$i" => i.toInt }.toSet

  def from(ir: IRPattern): MarkedPattern =
    val branches = mutable.ArrayBuffer.empty[() => IRNode]
    val rejectsEmpty = ir.emptyIteration.bounded == IREmptyIteration.Reject

    def mark(only: () => IRNode): IRNode =
      val name = nameOf(branches.size)
      branches.addOne(only)
      IRNode(BacktrackControl(IRBacktrackControl.Mark(name)))

    // The function `only` puts a node in the place of `node` in the whole one.
    def branch(node: IRNode, only: IRNode => IRNode): IRNode =
      val end = mark(() => only(node))
      IRNode(Sequence(Seq(loop(node, only), end)))

    def loop(node: IRNode, only: IRNode => IRNode): IRNode =
      def inside(n: IRNode, f: IRNode => IRNodeData): IRNode =
        node.copy(data = f(loop(n, m => only(node.copy(data = f(m))))))

      def optional(n: IRNode, q: IRQuantifier, strategy: BacktrackStrategy, iterated: IRNode => IRNodeData): IRNode =
        val iterates = branch(n, m => only(node.copy(data = iterated(m))))
        // The first iteration of `iterated` may be empty, unlike the optional one.
        if rejectsEmpty && n.canMatchEmpty then node.copy(data = Repeat(iterates, q))
        else
          val ways = Seq(node.copy(data = iterated(iterates)), mark(() => only(IRNode(Empty))))
          node.copy(data = Disjunction(if strategy == BacktrackStrategy.Lazy then ways.reverse else ways))

      node.data match
        case Disjunction(ns) => node.copy(data = Disjunction(ns.map(branch(_, only))))
        case Sequence(ns)    =>
          val items = ns.toVector
          node.copy(data = Sequence(items.zipWithIndex.map: (n, i) =>
            loop(n, m => only(node.copy(data = Sequence(items.updated(i, m)))))))
        case Repeat(n, q @ IRQuantifier.Bounded(0, 1, strategy))   => optional(n, q, strategy, _.data)
        case Repeat(n, q @ IRQuantifier.Bounded(0, max, strategy)) =>
          optional(n, q, strategy, Repeat(_, IRQuantifier.Bounded(1, max, strategy)))
        case Repeat(n, q @ IRQuantifier.Unbounded(0, strategy)) =>
          optional(n, q, strategy, Repeat(_, IRQuantifier.Unbounded(1, strategy)))
        case Repeat(n, q)                    => inside(n, Repeat(_, q))
        case Capture(i, name, n)             => inside(n, Capture(i, name, _))
        case Atomic(n)                       => inside(n, Atomic(_))
        case LookAhead(false, n)             => inside(n, LookAhead(false, _))
        case LookBehind(false, n, matching)  => inside(n, LookBehind(false, _, matching))
        case Conditional(condition, yes, no) =>
          val never = IRNode(Chars(CharSet.empty))

          def tested(n: IRNode, f: IRNode => IRCondition): IRCondition =
            f(loop(n, m => only(node.copy(data = Conditional(f(m), yes, never)))))

          val marked = condition match
            case IRCondition.LookAhead(false, n)            => tested(n, IRCondition.LookAhead(false, _))
            case IRCondition.LookBehind(false, n, matching) => tested(n, IRCondition.LookBehind(false, _, matching))
            case _                                          => condition
          node.copy(data =
            Conditional(
              marked,
              branch(yes, m => only(node.copy(data = Conditional(condition, m, never)))),
              branch(no, m => only(node.copy(data = Conditional(condition, never, m))))
            )
          )
        case _ => node

    val marked = ir.copy(node = branch(ir.node, identity), matchLoop = None)
    MarkedPattern(marked, branches.toIndexedSeq)
