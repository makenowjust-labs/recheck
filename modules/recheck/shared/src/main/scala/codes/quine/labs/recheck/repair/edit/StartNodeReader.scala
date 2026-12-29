package codes.quine.labs.recheck
package repair
package edit

import codes.quine.labs.resyntax.ast.BackslashKind
import codes.quine.labs.resyntax.ast.GroupKind
import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.SyntaxNode
import codes.quine.labs.resyntax.charset.CharSet
import codes.quine.labs.resyntax.ir.IRNodeData

/** StartNodeReader reads the nodes of a tree for the edits of [[RestrictStart]], and makes the nodes that they have in
  * common.
  */
private[repair] final class StartNodeReader(val tree: EditTree):

  import tree.*
  import tree.writer.*

  /** Whether the pattern has a back-reference or a conditional, which may read what another start of a match captures.
    */
  lazy val hasReference: Boolean = ir.node.exists:
    case _: IRNodeData.BackReference | _: IRNodeData.Conditional => true
    case _                                                       => false

  /** Returns `D` of `(?:(?!X)D)`, which is read up to the first `X` (see [[ReadUntil]]), and other nodes as they are.
    */
  def plain(n: SyntaxNode): SyntaxNode = n.data match
    case NodeData.Group(GroupKind.NonCapture, _) =>
      items(n.child(0)).map(_.data) match
        case Seq(NodeData.Group(_: GroupKind.NegativeLookAhead, _), _) => items(n.child(0))(1)
        case _                                                         => n
    case _ => n

  /** Whether the node reads nothing, only asserting something. */
  def assertsOnly(n: SyntaxNode): Boolean = n.data match
    case NodeData.Caret() | NodeData.Dollar() | NodeData.Backslash(_: BackslashKind.Assert) => true
    case NodeData.Group(_: GroupKind.LookAround, _)                                         => true
    case _                                                                                  => false

  /** The characters that the items may read first, over the ones that only assert something. */
  def readSet(ns: Seq[SyntaxNode]): CharSet = startSet(ns.filterNot(assertsOnly))

  def atoms(n: SyntaxNode): Seq[SyntaxNode] = if n.data.isAtom then Seq(n) else n.children.flatMap(atoms)

  /** The words of the alternatives of the items in turn, if each reads a fixed number of atoms. */
  def wordsOf(ns: Seq[SyntaxNode]): Option[Seq[Seq[CharSet]]] = ns match
    case Seq(n) => words(n)
    case _      => setWordOf(ns).filter(_.nonEmpty).map(Seq(_))

  /** The words of the alternatives of the node, if each reads a fixed number of atoms. */
  def words(n: SyntaxNode): Option[Seq[Seq[CharSet]]] = n.data match
    case NodeData.Disjunction(_)                       => traverse(n.dataChildren)(words).map(_.flatten)
    case NodeData.Group(kind, _) if kind.isTransparent => words(n.child(0))
    case _                                             => setWord(n).filter(_.nonEmpty).map(Seq(_))

  /** The sets that the node reads in turn as [[EditTree.setWord]], but out of the captures too. */
  def fixedWord(n: SyntaxNode): Option[Seq[CharSet]] = n.data match
    case NodeData.Sequence(_)                          => fixedWordOf(n.dataChildren)
    case NodeData.Group(kind, _) if kind.isTransparent => fixedWord(n.child(0))
    case _                                             => setWord(n)

  def fixedWordOf(ns: Seq[SyntaxNode]): Option[Seq[CharSet]] = joinWords(ns, fixedWord)

  /** Returns the node to be in a look-around, which is a group for the alternatives already. */
  def inLookAround(n: NodeData): NodeData = n match
    case NodeData.Group(GroupKind.NonCapture, child) => child
    case _                                           => n

  /** Returns the look-ahead that the items do not match. */
  def unless(stop: Seq[SyntaxNode]): NodeData = negativeLookAhead(inLookAround(sequence(stop.map(uncaptured))))

  /** Returns the body of a repetition that is read up to the first `stop`, as a class if it can be. */
  def upTo(stop: Seq[SyntaxNode], body: SyntaxNode): NodeData = (setOf(body), setWordOf(stop)) match
    case (Some(set), Some(Seq(first))) if set.diff(first).nonEmpty => without(body, set, first)
    case _                                                         => group(unless(stop), inLookAround(body.data))
