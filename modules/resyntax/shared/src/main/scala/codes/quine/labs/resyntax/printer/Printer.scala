package codes.quine.labs.resyntax.printer

import codes.quine.labs.resyntax.ast.Green
import codes.quine.labs.resyntax.ast.TextElement

object Printer:

  /** Returns the source of the node, which is its text with the texts of its children. */
  def print(node: Green): String =
    val out = new java.lang.StringBuilder
    def write(node: Green): Unit =
      val children = node.children
      for element <- node.text.elements do
        element match
          case TextElement.Piece(piece)   => out.append(piece)
          case TextElement.Child(index)   => write(children(index))
          case TextElement.Trivia(trivia) => out.append(trivia.text)
    write(node)
    out.toString
