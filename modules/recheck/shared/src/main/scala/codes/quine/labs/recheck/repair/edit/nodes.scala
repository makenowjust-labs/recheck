package codes.quine.labs.recheck
package repair
package edit

import codes.quine.labs.resyntax.ast.BacktrackStrategy
import codes.quine.labs.resyntax.ast.Green
import codes.quine.labs.resyntax.ast.GroupKind
import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.Quantifier
import codes.quine.labs.resyntax.ast.SyntaxNode
import codes.quine.labs.resyntax.ast.Text
import codes.quine.labs.resyntax.ast.TextElement
import codes.quine.labs.resyntax.ast.Trivia

extension (node: SyntaxNode)

  /** The pattern node of the node, without the trivia around the root (e.g. the blanks of ` a ` in the extended mode),
    * which stay around the edited root (see [[EditTree.edit]]).
    */
  private[repair] def data: NodeData = node.green match
    case data: NodeData =>
      if node.parent.isEmpty && rootEdges(data) != (Seq.empty, Seq.empty) then
        val elements = data.text.elements
        val (leading, trailing) = rootEdges(data)
        data.withText(Text(elements.slice(leading.size, elements.size - trailing.size)))
      else data
    // The edits read only the pattern nodes, not the items of a class.
    // $COVERAGE-OFF$
    case _ => sys.error("unreachable")
    // $COVERAGE-ON$

  /** Whether the node is the other one or in it. */
  private[repair] def isWithin(other: SyntaxNode): Boolean = (node eq other) || node.ancestors.exists(_ eq other)

extension (data: NodeData)

  /** Whether the node is one that reads a character or asserts something by itself. */
  private[repair] def isAtom: Boolean = data match
    case NodeData.Literal(_) | NodeData.Class(_, _) | NodeData.ExtendedClass(_) | NodeData.Dot() |
        NodeData.Backslash(_) =>
      true
    case _ => false

extension (kind: GroupKind)

  private[repair] def isCapture: Boolean = kind match
    case GroupKind.IndexedCapture | _: GroupKind.NamedCapture | _: GroupKind.PNamedCapture => true
    case _                                                                                 => false

  /** Whether the group reads the same as its child, since it only captures or does nothing. */
  private[repair] def isTransparent: Boolean = kind == GroupKind.NonCapture || kind.isCapture

extension (q: Quantifier)

  /** Whether the quantifier is greedy without a maximum. */
  private[repair] def isGreedyLoop: Boolean = q.strategy == BacktrackStrategy.Greedy && q.maxCount.isEmpty

  /** Whether an iteration can be out of the greedy repetition without a maximum, which has no larger minimum then. */
  private[repair] def isUnrollable: Boolean = q.isGreedyLoop && q.minCount <= 1

extension (element: TextElement)

  /** Whether the element is a quoting or case command (e.g. `\Q`). */
  private[repair] def isCaseCommand: Boolean = element match
    case TextElement.Trivia(_: Trivia.CaseCommand) => true
    case _                                         => false

/** Returns the trivia at the start and at the end of the text of the root, which the parser puts around its node. */
private[edit] def rootEdges(root: Green): (Seq[TextElement], Seq[TextElement]) =
  def isTrivia(element: TextElement): Boolean = element.isInstanceOf[TextElement.Trivia]
  val elements = root.text.elements
  val leading = elements.takeWhile(isTrivia)
  (leading, elements.drop(leading.size).reverse.takeWhile(isTrivia).reverse)
