package codes.quine.labs.resyntax.ast

/** NodeData is a node of a pattern (see [[Green]]). */
sealed abstract class NodeData extends Green with Product with Serializable:

  def children: IndexedSeq[Green] = this match
    case NodeData.Disjunction(nodes)   => nodes
    case NodeData.Sequence(nodes)      => nodes
    case NodeData.Repeat(node, _)      => IndexedSeq(node)
    case NodeData.Flagged(node, flags) => node +: flags
    case NodeData.Group(_, node)       => IndexedSeq(node)
    case NodeData.Command(kind)        => kind.children
    case NodeData.Class(_, item)       => IndexedSeq(item)
    case NodeData.ExtendedClass(item)  => IndexedSeq(item)
    case NodeData.UnicodeList(nodes)   => nodes
    case NodeData.NamedSequence(nodes) => nodes
    case NodeData.Expansion(nodes)     => nodes
    case _                             => IndexedSeq.empty

  /** Returns the node with the text, whose elements refer to the same children. */
  def withText(text: Text): NodeData = this match
    case node: NodeData.Disjunction   => node.copy()(text)
    case node: NodeData.Sequence      => node.copy()(text)
    case node: NodeData.Repeat        => node.copy()(text)
    case node: NodeData.Flagged       => node.copy()(text)
    case node: NodeData.Group         => node.copy()(text)
    case node: NodeData.Command       => node.copy()(text)
    case node: NodeData.Caret         => node.copy()(text)
    case node: NodeData.Dollar        => node.copy()(text)
    case node: NodeData.Dot           => node.copy()(text)
    case node: NodeData.Backslash     => node.copy()(text)
    case node: NodeData.Class         => node.copy()(text)
    case node: NodeData.ExtendedClass => node.copy()(text)
    case node: NodeData.Literal       => node.copy()(text)
    case node: NodeData.ByteLiteral   => node.copy()(text)
    case node: NodeData.UnicodeList   => node.copy()(text)
    case node: NodeData.NamedSequence => node.copy()(text)
    case node: NodeData.Expansion     => node.copy()(text)

object NodeData:

  /** Disjunction is a disjunction pattern node.
    *
    * {{{
    * Disjunction ::= Sequence ("|" Sequence)*
    * }}}
    */
  final case class Disjunction(nodes: IndexedSeq[NodeData])(val text: Text) extends NodeData

  /** Sequence is a sequence pattern node.
    *
    * {{{
    * Sequence ::= Repeat*
    * }}}
    */
  final case class Sequence(nodes: IndexedSeq[NodeData])(val text: Text) extends NodeData

  /** Repeat is a repetition pattern node.
    *
    * {{{
    * Repeat ::= Group Quantifier
    * }}}
    */
  final case class Repeat(node: NodeData, quantifier: Quantifier)(val text: Text) extends NodeData

  /** Flagged is python-regex's node and the inline flags after it, which a quantifier after them repeats the node of
    * (e.g. `a(?i)` of `a(?i)*`), and the flags apply after the repeat.
    */
  final case class Flagged(node: NodeData, flags: IndexedSeq[NodeData])(val text: Text) extends NodeData

  /** Group is a group pattern node.
    *
    * {{{
    * Group ::=
    *   "(" GroupKind Disjunction ")"
    *   Command
    *   Caret
    *   Dollar
    *   Dot
    *   Backslash
    *   Class
    *   Literal
    * }}}
    */
  final case class Group(kind: GroupKind, node: NodeData)(val text: Text) extends NodeData

  /** Command is a command pattern node.
    *
    * Command looks like a group, however it has no child node or child node has special form like a condition node.
    *
    * {{{
    * Command ::= "(" CommandKind ")"
    * }}}
    */
  final case class Command(kind: CommandKind)(val text: Text) extends NodeData

  /** Caret is a caret pattern node.
    *
    * {{{
    * Caret ::= "^"
    * }}}
    */
  final case class Caret()(val text: Text) extends NodeData

  /** Dollar is a dollar pattern node.
    *
    * {{{
    * Dollar ::= "$"
    * }}}
    */
  final case class Dollar()(val text: Text) extends NodeData

  /** Dot is a dot pattern node.
    *
    * {{{
    * Dot ::= "."
    * }}}
    */
  final case class Dot()(val text: Text) extends NodeData

  final case class Backslash(kind: BackslashKind)(val text: Text) extends NodeData

  /** Class is a class pattern node.
    *
    * {{{
    * Class = "[" "^"? ClassItem "]"
    * }}}
    */
  final case class Class(invert: Boolean, item: ClassItemData)(val text: Text) extends NodeData

  /** ExtendedClass is Perl's extended bracketed character class (e.g. `(?[ [a-z] - [aeiou] ])`).
    *
    * {{{
    * ExtendedClass ::= "(?[" ExtendedClassItem "])"
    * }}}
    */
  final case class ExtendedClass(item: ExtendedClassItem)(val text: Text) extends NodeData

  /** Literal is a character written as itself. */
  final case class Literal(value: Int)(val text: Text) extends NodeData

  /** ByteLiteral is the bytes that the extended mode leaves of a character in a source read by its bytes (e.g. `0xC3`
    * of `Å`, whose `0x85` is a blank), so a quantifier after it repeats the last one.
    */
  final case class ByteLiteral(bytes: IndexedSeq[Int])(val text: Text) extends NodeData

  /** UnicodeList is Ruby's `\u{...}` of several code points (e.g. `\u{41 42}`), which Ruby expands into an escape for
    * each before reading the pattern, so a quantifier after it repeats the last one.
    *
    * The escapes are the children, whose texts are their digits (e.g. `41`).
    */
  final case class UnicodeList(nodes: IndexedSeq[NodeData])(val text: Text) extends NodeData

  /** NamedSequence is Perl's `\N{U+...}` of several code points (e.g. `\N{U+41.42}`), which Perl reads as a
    * non-capturing group of an escape for each, so a quantifier after it repeats all of them.
    *
    * The escapes are the children, whose texts are their digits (e.g. `41`).
    */
  final case class NamedSequence(nodes: IndexedSeq[NodeData])(val text: Text) extends NodeData

  /** Expansion is the characters that Perl's lexer makes of one character (e.g. `SS` of `\Uß`), so a quantifier after
    * it repeats the last one. An escape that takes the first of them is in it too (e.g. `\cS` and `S` of `\c\Uß`).
    *
    * The literals are the children, whose texts are empty since they have no source of their own, and their source is
    * the text of the expansion.
    */
  final case class Expansion(nodes: IndexedSeq[NodeData])(val text: Text) extends NodeData
