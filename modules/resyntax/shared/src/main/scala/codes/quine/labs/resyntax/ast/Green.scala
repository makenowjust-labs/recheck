package codes.quine.labs.resyntax.ast

/** Green is a node of the syntax tree, which has no position, so equal subtrees may be shared.
  *
  * A node that the parser makes has its text as written in the source, and a node that a program makes has none, whose
  * text the printer writes. The text is not a part of the equality of the nodes.
  */
trait Green:

  /** The text of the node as written, or `None` for a node without a source. */
  def text: Option[Text]

  /** The child nodes in the order of the data, which the text refers to by their indices. */
  def children: Seq[Green]

  /** The length of the text in the source.
    *
    * It throws `IllegalStateException` for a node without a source, whose length is not known until it is printed.
    */
  lazy val width: Int = text match
    case Some(text) =>
      text.elements.iterator
        .map:
          case TextElement.Piece(piece)   => piece.length
          case TextElement.Child(index)   => children(index).width
          case TextElement.Trivia(trivia) => trivia.text.length
        .sum
    case None => throw new IllegalStateException(s"a node without a source: $this")

/** Text is the text of a node as written, as its elements in the order of the source. */
final case class Text(elements: Seq[TextElement])

object Text:

  /** Returns the text of a single piece. */
  def piece(text: String): Text = Text(Seq(TextElement.Piece(text)))

/** TextElement is an element of the text of a node. */
enum TextElement:

  /** Piece is a part of the source that the node itself writes (e.g. `(?:` and `)` of a group). */
  case Piece(text: String)

  /** Child is the text of the child node of the index (see [[Green.children]]). */
  case Child(index: Int)

  /** Trivia is the text of a trivia in the node. */
  case Trivia(trivia: codes.quine.labs.resyntax.ast.Trivia)

/** Trivia is a part of the source that is no node: the text that the extended mode skips, the comments, and the case
  * and quoting commands, whose effects are in the values of the nodes after them.
  */
enum Trivia:

  /** Blank is the whitespace and the comments that the extended mode skips (e.g. ` # x\n`). */
  case Blank(text: String)

  /** Comment is an inline comment (e.g. `(?#x)`). */
  case Comment(text: String)

  /** CaseCommand is a quoting or case command (e.g. `\Q`, `\E`, and Perl's `\U`). */
  case CaseCommand(kind: CaseCommandKind, text: String)

  /** IgnoredQuantifier is a curly quantifier that Java ignores after another quantifier or nothing (e.g. `{3}` of
    * `a{2}{3}`).
    */
  case IgnoredQuantifier(text: String)

  def text: String
