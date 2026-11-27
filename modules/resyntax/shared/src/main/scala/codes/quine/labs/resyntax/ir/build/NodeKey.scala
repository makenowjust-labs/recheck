package codes.quine.labs.resyntax.ir
package build

import codes.quine.labs.resyntax.ast.ClassItemData
import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.SyntaxNode

/** NodeKey is a map key of a node of the syntax tree by identity, because equal nodes can appear at different places.
  */
private[build] final class NodeKey(val node: SyntaxNode):

  override def equals(that: Any): Boolean = that match
    case that: NodeKey => node eq that.node
    case _             => false

  override def hashCode(): Int = System.identityHashCode(node)

private[build] object NodeKey:

  /** Returns the child pattern nodes of the node, including the ones in commands, but not the class items. */
  def children(node: SyntaxNode): Seq[SyntaxNode] = node.green match
    case _: NodeData.Class => Seq.empty
    case _                 => node.dataChildren

  def exists(node: SyntaxNode)(p: SyntaxNode => Boolean): Boolean =
    p(node) || children(node).exists(exists(_)(p))

extension (node: SyntaxNode)

  /** The pattern node of the node. */
  private[build] def data: NodeData = node.green match
    case data: NodeData => data
    // $COVERAGE-OFF$
    case green => throw new IllegalArgumentException(s"Not a pattern node: $green")
    // $COVERAGE-ON$

  /** The class item of the node. */
  private[build] def item: ClassItemData = node.green match
    case item: ClassItemData => item
    // $COVERAGE-OFF$
    case green => throw new IllegalArgumentException(s"Not a class item: $green")
    // $COVERAGE-ON$
