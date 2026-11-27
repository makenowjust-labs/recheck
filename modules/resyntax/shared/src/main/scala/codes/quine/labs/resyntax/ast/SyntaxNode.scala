package codes.quine.labs.resyntax.ast

/** SyntaxNode is a node of the syntax tree at its position in the source, with its parent.
  *
  * The root is made from a tree that the parser made, and the other nodes are made when they are visited, once for
  * each, so a node is the same object every time it is visited.
  */
final class SyntaxNode private (val green: Green, val parent: Option[SyntaxNode], val offset: Int):

  /** The location of the node in the source. */
  def loc: SourceLocation = SourceLocation(offset, offset + green.width)

  /** The child nodes and their indices in the data, in the order of the source. */
  private lazy val indexedChildren: Seq[(SyntaxNode, Int)] =
    var position = offset
    val nodes = Vector.newBuilder[(SyntaxNode, Int)]
    for element <- green.text.get.elements do
      element match
        case TextElement.Piece(text)    => position += text.length
        case TextElement.Trivia(trivia) => position += trivia.text.length
        case TextElement.Child(index)   =>
          val child = new SyntaxNode(green.children(index), Some(this), position)
          nodes += ((child, index))
          position += child.green.width
    nodes.result()

  /** The child nodes in the order of the source. */
  def children: Seq[SyntaxNode] = indexedChildren.map(_._1)

  /** The child nodes in the order of the data (see [[Green.children]]). */
  lazy val dataChildren: IndexedSeq[SyntaxNode] =
    val nodes = new Array[SyntaxNode](green.children.size)
    for (child, index) <- indexedChildren do nodes(index) = child
    nodes.toIndexedSeq

  /** Returns the child node of the index in the data (see [[Green.children]]). */
  def child(index: Int): SyntaxNode = dataChildren(index)

  /** The ancestors from the parent to the root. */
  def ancestors: Iterator[SyntaxNode] = Iterator.unfold(parent)(_.map(p => (p, p.parent)))

  /** The index of the node in the children of its parent. */
  private lazy val index: Int = parent.fold(0)(_.children.indexWhere(_ eq this))

  /** The nodes after this one in the children of its parent. */
  def nextSiblings: Seq[SyntaxNode] = parent.fold(Seq.empty)(_.children.drop(index + 1))

  /** The nodes before this one in the children of its parent, from the nearest. */
  def previousSiblings: Seq[SyntaxNode] = parent.fold(Seq.empty)(_.children.take(index).reverse)

  override def toString: String = s"SyntaxNode(${green}, ${loc.start}-${loc.end})"

object SyntaxNode:

  /** Returns the root of the tree, whose nodes have their texts. */
  def root(green: Green): SyntaxNode =
    if green.text.isEmpty then throw new IllegalArgumentException(s"a node without a source: $green")
    new SyntaxNode(green, None, 0)
