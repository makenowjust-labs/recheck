package codes.quine.labs.resyntax.ast

/** NodeData is a node of a pattern (see [[Green]]). */
sealed abstract class NodeData extends Green with Product with Serializable:

  def children: Seq[Green] = this match
    case NodeData.Disjunction(nodes)   => nodes
    case NodeData.Sequence(nodes)      => nodes
    case NodeData.Repeat(node, _)      => Seq(node)
    case NodeData.Flagged(node, flags) => node +: flags
    case NodeData.Group(_, node)       => Seq(node)
    case NodeData.Command(kind)        => kind.children
    case NodeData.Class(_, item)       => Seq(item)
    case _                             => Seq.empty

  /** Returns the node with the text, whose elements refer to the same children. */
  def withText(text: Option[Text]): NodeData = this match
    case node: NodeData.Disjunction => node.copy()(text)
    case node: NodeData.Sequence    => node.copy()(text)
    case node: NodeData.Repeat      => node.copy()(text)
    case node: NodeData.Flagged     => node.copy()(text)
    case node: NodeData.Group       => node.copy()(text)
    case node: NodeData.Command     => node.copy()(text)
    case node: NodeData.Caret       => node.copy()(text)
    case node: NodeData.Dollar      => node.copy()(text)
    case node: NodeData.Dot         => node.copy()(text)
    case node: NodeData.Backslash   => node.copy()(text)
    case node: NodeData.Class       => node.copy()(text)
    case node: NodeData.Literal     => node.copy()(text)
    case node: NodeData.UnicodeList => node.copy()(text)
    case node: NodeData.Expansion   => node.copy()(text)

object NodeData:

  /** Disjunction is a disjunction pattern node.
    *
    * {{{
    * Disjunction ::= Sequence ("|" Sequence)*
    * }}}
    */
  final case class Disjunction(nodes: Seq[NodeData])(val text: Option[Text]) extends NodeData

  object Disjunction:

    def apply(nodes: Seq[NodeData]): Disjunction = new Disjunction(nodes)(None)

    def apply(nodes: NodeData*)(using DummyImplicit): Disjunction = new Disjunction(nodes)(None)

  /** Sequence is a sequence pattern node.
    *
    * {{{
    * Sequence ::= Repeat*
    * }}}
    */
  final case class Sequence(nodes: Seq[NodeData])(val text: Option[Text]) extends NodeData

  object Sequence:

    def apply(nodes: Seq[NodeData]): Sequence = new Sequence(nodes)(None)

    def apply(nodes: NodeData*)(using DummyImplicit): Sequence = new Sequence(nodes)(None)

  /** Repeat is a repetition pattern node.
    *
    * {{{
    * Repeat ::= Group Quantifier
    * }}}
    */
  final case class Repeat(node: NodeData, quantifier: Quantifier)(val text: Option[Text]) extends NodeData

  object Repeat:

    def apply(node: NodeData, quantifier: Quantifier): Repeat = new Repeat(node, quantifier)(None)

  /** Flagged is python-regex's node and the inline flags after it, which a quantifier after them repeats the node of
    * (e.g. `a(?i)` of `a(?i)*`), and the flags apply after the repeat.
    */
  final case class Flagged(node: NodeData, flags: Seq[NodeData])(val text: Option[Text]) extends NodeData

  object Flagged:

    def apply(node: NodeData, flags: Seq[NodeData]): Flagged = new Flagged(node, flags)(None)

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
  final case class Group(kind: GroupKind, node: NodeData)(val text: Option[Text]) extends NodeData

  object Group:

    def apply(kind: GroupKind, node: NodeData): Group = new Group(kind, node)(None)

  /** Command is a command pattern node.
    *
    * Command looks like a group, however it has no child node or child node has special form like a condition node.
    *
    * {{{
    * Command ::= "(" CommandKind ")"
    * }}}
    */
  final case class Command(kind: CommandKind)(val text: Option[Text]) extends NodeData

  object Command:

    def apply(kind: CommandKind): Command = new Command(kind)(None)

  /** Caret is a caret pattern node.
    *
    * {{{
    * Caret ::= "^"
    * }}}
    */
  final case class Caret()(val text: Option[Text]) extends NodeData

  object Caret:

    def apply(): Caret = new Caret()(None)

  /** Dollar is a dollar pattern node.
    *
    * {{{
    * Dollar ::= "$"
    * }}}
    */
  final case class Dollar()(val text: Option[Text]) extends NodeData

  object Dollar:

    def apply(): Dollar = new Dollar()(None)

  /** Dot is a dot pattern node.
    *
    * {{{
    * Dot ::= "."
    * }}}
    */
  final case class Dot()(val text: Option[Text]) extends NodeData

  object Dot:

    def apply(): Dot = new Dot()(None)

  final case class Backslash(kind: BackslashKind)(val text: Option[Text]) extends NodeData

  object Backslash:

    def apply(kind: BackslashKind): Backslash = new Backslash(kind)(None)

  /** Class is a class pattern node.
    *
    * {{{
    * Class = "[" "^"? ClassItem "]"
    * }}}
    */
  final case class Class(invert: Boolean, item: ClassItemData)(val text: Option[Text]) extends NodeData

  object Class:

    def apply(invert: Boolean, item: ClassItemData): Class = new Class(invert, item)(None)

  /** Literal is a character written as itself. */
  final case class Literal(value: Int)(val text: Option[Text]) extends NodeData

  object Literal:

    def apply(value: Int): Literal = new Literal(value)(None)

  /** UnicodeList is Ruby's `\u{...}` of several code points (e.g. `\u{41 42}`), which Ruby expands into an escape for
    * each before reading the pattern, so a quantifier after it repeats the last one.
    *
    * The escapes are not children, since they have no text of their own.
    */
  final case class UnicodeList(nodes: Seq[NodeData])(val text: Option[Text]) extends NodeData

  object UnicodeList:

    def apply(nodes: Seq[NodeData]): UnicodeList = new UnicodeList(nodes)(None)

  /** Expansion is the characters that Perl's case command makes of one character (e.g. `SS` of `\Uß`), so a quantifier
    * after it repeats the last one.
    *
    * The literals are not children, since they have no text of their own.
    */
  final case class Expansion(nodes: Seq[NodeData])(val text: Option[Text]) extends NodeData

  object Expansion:

    def apply(nodes: Seq[NodeData]): Expansion = new Expansion(nodes)(None)
