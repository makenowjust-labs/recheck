package codes.quine.labs.resyntax.ir
package build

import codes.quine.labs.resyntax.ast.ClassItemData
import codes.quine.labs.resyntax.ast.ExtendedClassItem
import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.SyntaxNode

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

  /** The item of Perl's extended class of the node. */
  private[build] def extendedItem: ExtendedClassItem = node.green match
    case item: ExtendedClassItem => item
    // $COVERAGE-OFF$
    case green => throw new IllegalArgumentException(s"Not an item of an extended class: $green")
    // $COVERAGE-ON$

  /** The child pattern nodes of the node, including the ones in commands and the ones interpolated in Perl's extended
    * class, but not the class items.
    */
  private[build] def patternChildren: Seq[SyntaxNode] = node.green match
    case _: NodeData.Class                                => Seq.empty
    case _: ExtendedClassItem.Operand                     => Seq.empty
    case _: ExtendedClassItem.Interpolation               => node.dataChildren
    case _: NodeData.ExtendedClass | _: ExtendedClassItem => node.dataChildren.flatMap(_.patternChildren)
    case _                                                => node.dataChildren

  /** Tests whether the node or a pattern node in it satisfies the predicate. */
  private[build] def existsPattern(p: SyntaxNode => Boolean): Boolean =
    p(node) || node.patternChildren.exists(_.existsPattern(p))
