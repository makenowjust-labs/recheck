package codes.quine.labs.recheck
package repair

import java.util.IdentityHashMap
import scala.collection.mutable

import codes.quine.labs.resyntax.ast.BacktrackStrategy
import codes.quine.labs.resyntax.ast.Green
import codes.quine.labs.resyntax.ast.GroupKind
import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.TextElement

/** ChangeFinder finds the changes of the source by an edit of its syntax tree.
  *
  * An edit keeps the elements of the texts of the nodes that it does not replace or that it uses again, as the same
  * objects, so the changes are around the most of them in the same order. The elements in a negative look-around that
  * the edit writes are only copies (e.g. `foo` of `(?!foo)`), which are not what is kept.
  */
private[repair] object ChangeFinder:

  /** Token is a part of the element in a text, whose `part` is its index in the element. */
  private final case class Token(text: String, element: TextElement, part: Int)

  /** Returns the edit that makes the source of the edited tree from the one of the original tree. */
  def find(original: Green, edited: Green): Rx.Edit =
    val before = tokensOf(original, _ => false)
    val indices = new IdentityHashMap[TextElement, Int]
    for (token, i) <- before.zipWithIndex if token.part == 0 do indices.put(token.element, i)

    def isWritten(node: Green): Boolean = !node.text.elements.exists(indices.containsKey)

    val after = tokensOf(edited, node => isNegativeLookAround(node) && isWritten(node))
    val kept = longestIncreasing:
      after.map(token => if indices.containsKey(token.element) then indices.get(token.element) + token.part else -1)
    val offsets = before.scanLeft(0)(_ + _.text.length)
    val changes = ((-1, -1) +: kept)
      .zip(kept :+ (before.size, after.size))
      .map:
        case ((i, j), (nextI, nextJ)) =>
          val (removed, added) = (before.slice(i + 1, nextI).map(_.text), after.slice(j + 1, nextJ).map(_.text))
          // A token written again is not a change (e.g. `*` of `(?:(?!b)a)*` for `a*`).
          val prefix = commonPrefix(removed, added)
          val suffix = commonPrefix(removed.drop(prefix).reverse, added.drop(prefix).reverse)
          val text = added.slice(prefix, added.size - suffix).mkString
          Rx.Change(offsets(i + 1 + prefix), offsets(nextI - suffix), text)
      .filter(change => change.start < change.end || change.text.nonEmpty)
    Rx.Edit(changes)

  private def commonPrefix(a: Seq[String], b: Seq[String]): Int = a.zip(b).takeWhile(_ == _).size

  /** Returns the tokens of the node in the order of the source, where the ones in a node of `isCopy` have elements of
    * their own.
    */
  private def tokensOf(root: Green, isCopy: Green => Boolean): IndexedSeq[Token] =
    val tokens = IndexedSeq.newBuilder[Token]

    def add(text: String, element: TextElement, inCopy: Boolean, part: Int = 0): Unit =
      if text.nonEmpty then tokens += Token(text, if inCopy then TextElement.Piece(text) else element, part)

    def walk(node: Green, inCopy: Boolean): Unit =
      val copies = inCopy || isCopy(node)
      for element <- node.text.elements do
        element match
          case TextElement.Child(index)                           => walk(node.children(index), copies)
          case TextElement.Trivia(trivia)                         => add(trivia.text, element, copies)
          case TextElement.Piece(text) if hasStrategy(node, text) =>
            // Only one of a quantifier and its strategy may change (e.g. `a+` to `a++`, and `a*?` to `a??`).
            add(text.init, element, copies)
            add(text.last.toString, element, copies, 1)
          case TextElement.Piece(text) => add(text, element, copies)

    walk(root, false)
    tokens.result()

  private def hasStrategy(node: Green, text: String): Boolean = node match
    case NodeData.Repeat(_, q) => q.strategy != BacktrackStrategy.Greedy && text.length > 1
    case _                     => false

  private def isNegativeLookAround(node: Green): Boolean = node match
    case NodeData.Group(_: GroupKind.NegativeLookAhead | _: GroupKind.NegativeLookBehind, _) => true
    case _                                                                                   => false

  /** Returns the longest increasing subsequence of the values that are not negative, as pairs of a value and its index.
    */
  private def longestIncreasing(values: IndexedSeq[Int]): Seq[(Int, Int)] =
    // The index of the smallest last value of the subsequences of each length.
    val lasts = mutable.ArrayBuffer.empty[Int]
    val previous = Array.fill(values.size)(-1)
    for (value, i) <- values.zipWithIndex if value >= 0 do
      val length = lasts.map(values(_)).search(value).insertionPoint
      if length > 0 then previous(i) = lasts(length - 1)
      if length == lasts.size then lasts += i
      // The first one of the same values stays.
      else if values(lasts(length)) != value then lasts(length) = i
    val subsequence = Iterator.iterate(lasts.lastOption.getOrElse(-1))(previous(_)).takeWhile(_ >= 0)
    subsequence.map(i => (values(i), i)).toSeq.reverse
