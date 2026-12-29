package codes.quine.labs.recheck
package repair
package edit

import codes.quine.labs.resyntax.ast.AssertKind
import codes.quine.labs.resyntax.ast.AssertNameStyle
import codes.quine.labs.resyntax.ast.BackReferenceStyle
import codes.quine.labs.resyntax.ast.BackslashKind
import codes.quine.labs.resyntax.ast.BacktrackStrategy
import codes.quine.labs.resyntax.ast.CommandKind
import codes.quine.labs.resyntax.ast.ConditionalTest
import codes.quine.labs.resyntax.ast.EscapeClassKind
import codes.quine.labs.resyntax.ast.EscapeStyle
import codes.quine.labs.resyntax.ast.GroupKind
import codes.quine.labs.resyntax.ast.NameStyle
import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.Quantifier
import codes.quine.labs.resyntax.ast.SyntaxNode
import codes.quine.labs.resyntax.ast.Text
import codes.quine.labs.resyntax.ast.TextElement
import codes.quine.labs.resyntax.charset.CharSet
import codes.quine.labs.resyntax.charset.UTF16Encoding
import codes.quine.labs.resyntax.printer.Printer

/** NodeWriter makes the nodes that the edits write in the syntax of a dialect, with their texts, which keep the texts
  * of the nodes in them.
  *
  * The nodes are in the shape that the parser makes from their texts.
  */
private[repair] final class NodeWriter(features: RepairFeatureSet):

  /** Returns a non-capture group of the nodes. */
  def group(ns: NodeData*): NodeData = groupOf(GroupKind.NonCapture, "(?:", sequence(ns))

  def negativeLookAhead(n: NodeData): NodeData =
    groupOf(GroupKind.NegativeLookAhead(AssertNameStyle.Symbolic), "(?!", n)

  def negativeLookBehind(n: NodeData): NodeData =
    groupOf(GroupKind.NegativeLookBehind(AssertNameStyle.Symbolic), "(?<!", n)

  def atomic(n: NodeData): NodeData = groupOf(GroupKind.Atomic(AssertNameStyle.Symbolic), "(?>", n)

  private def groupOf(kind: GroupKind, open: String, n: NodeData): NodeData =
    NodeData.Group(kind, n)(Text(Seq(TextElement.Piece(open), TextElement.Child(0), TextElement.Piece(")"))))

  /** `\K`, which sets the start of the match. */
  def cut: NodeData = NodeData.Backslash(BackslashKind.Assert(AssertKind.Cut))(Text(Seq(TextElement.Piece("\\K"))))

  /** `\G`, which matches at the start of a search. */
  def searchBegin: NodeData =
    NodeData.Backslash(BackslashKind.Assert(AssertKind.Sticky))(Text(Seq(TextElement.Piece("\\G"))))

  /** Returns the alternatives as a disjunction. */
  def disjunction(ns: Seq[NodeData]): NodeData =
    val elements = ns.indices.flatMap(i => (if i == 0 then Seq.empty else Seq(TextElement.Piece("|"))) :+ child(i))
    NodeData.Disjunction(ns.toIndexedSeq)(Text(elements))

  /** Returns the nodes as one, a sequence of them unless it is only one, as the parser does.
    *
    * The items of a sequence among them are spliced into it with the text between them, and a node whose first
    * character the node before it would read as a part is in a group (e.g. `1` after `\1`).
    */
  def sequence(ns: Seq[NodeData]): NodeData = sequence(ns, Seq.empty, Seq.empty)

  /** Returns the nodes as one with the texts at the start and at the end, as the parser makes the root. */
  def sequence(ns: Seq[NodeData], leading: Seq[TextElement], trailing: Seq[TextElement]): NodeData =
    val builder = new SequenceBuilder
    leading.foreach(builder.addElement)
    ns.foreach(builder.add)
    trailing.foreach(builder.addElement)
    builder.result()

  /** Returns a repetition of the node, in a group if the quantifier would not repeat it as a whole. */
  def repeat(n: NodeData, q: Quantifier): NodeData =
    val text = quantifierText(q)
    NodeData.Repeat(operand(n, text.head), q)(Text(Seq(child(0), TextElement.Piece(text))))

  def star(n: NodeData): NodeData = repeat(n, Quantifier.Star(BacktrackStrategy.Greedy))

  def plus(n: NodeData): NodeData = repeat(n, Quantifier.Plus(BacktrackStrategy.Greedy))

  def optional(n: NodeData): NodeData = repeat(n, Quantifier.Question(BacktrackStrategy.Greedy))

  /** Returns the nodes that a repetition of the quantifier is unrolled to, which are optional together if it may
    * iterate zero times.
    */
  def unrolled(ns: Seq[NodeData], q: Quantifier): Seq[NodeData] =
    if q.minCount == 0 then Seq(optional(group(ns*))) else ns

  /** Returns the node read exactly `count` times, which is at least one. */
  def times(n: NodeData, count: Int): NodeData =
    if count == 1 then n else repeat(n, Quantifier.Exact(count, BacktrackStrategy.Greedy))

  /** Returns the repetition of the node that may iterate zero times without that. */
  def atLeastOnce(n: SyntaxNode): NodeData =
    val body = n.child(0).data
    n.data match
      case NodeData.Repeat(_, q) =>
        q.maxCount match
          case Some(1) => body
          case Some(k) => repeat(body, Quantifier.Bounded(1, k, q.strategy))
          case None    => repeat(body, Quantifier.Plus(q.strategy))
      // $COVERAGE-OFF$
      case _ => sys.error("unreachable")
      // $COVERAGE-ON$

  /** Returns the set of the atom without the characters of `removed`, as the complement of the escape's complement if
    * the atom is a class escape and that is not longer (e.g. `[^\S\n]` for `\s` without `\n`).
    */
  def without(atom: SyntaxNode, set: CharSet, removed: CharSet): NodeData =
    val rest = set.diff(removed)
    complementOf(atom).fold(ClassBuilder(rest, features))(classExcept(_, set.intersect(removed), rest))

  /** Returns the set without the characters of the atom, whose set is `removed`, by the complement of the atom if it is
    * a class escape and that is not longer (e.g. `\S` for `[^\n]` without `\s`, and `[^\s;]` for `[^;]` without it).
    */
  def outside(atom: SyntaxNode, removed: CharSet, set: CharSet): NodeData =
    val rest = set.diff(removed)
    val excluded = rest.union(removed).complement(features.unitMode)
    atom.data match
      case NodeData.Backslash(BackslashKind.EscapeClass(klass)) if complements.contains(klass) =>
        if excluded.isEmpty then ClassBuilder.escape(complements(klass)) else classExcept(klass, excluded, rest)
      case _ => ClassBuilder(rest, features)

  /** The complements of the class escapes. */
  private val complements = Map[EscapeClassKind, EscapeClassKind](
    EscapeClassKind.Space -> EscapeClassKind.NonSpace,
    EscapeClassKind.Word -> EscapeClassKind.NonWord,
    EscapeClassKind.Digit -> EscapeClassKind.NonDigit,
    EscapeClassKind.NonSpace -> EscapeClassKind.Space,
    EscapeClassKind.NonWord -> EscapeClassKind.Word,
    EscapeClassKind.NonDigit -> EscapeClassKind.Digit
  )

  private def complementOf(atom: SyntaxNode): Option[EscapeClassKind] = atom.data match
    case NodeData.Backslash(BackslashKind.EscapeClass(klass)) => complements.get(klass)
    case _                                                    => None

  /** Returns the class of the characters out of the escape and `excluded`, which is `set`, or `set` as it is if the
    * former has more items.
    */
  private def classExcept(klass: EscapeClassKind, excluded: CharSet, set: CharSet): NodeData =
    if excluded.intervalCount > set.intervalCount then ClassBuilder(set, features)
    else
      val items = ClassBuilder.escapeClass(klass) +: ClassBuilder.items(excluded, features)
      ClassBuilder.klass(true, ClassBuilder.union(items))

  /** Returns a copy of the node without the captures, where a group remains only if the parser needs it. */
  def uncaptured(n: SyntaxNode): NodeData = n.data match
    case NodeData.Group(kind, _) if kind.isCapture =>
      uncaptured(n.child(0)) match
        case inner: NodeData.Disjunction => group(inner)
        case inner                       => inner
    case NodeData.Group(_, _) | NodeData.Disjunction(_) | NodeData.Repeat(_, _) |
        NodeData.Command(_: CommandKind.Conditional) =>
      withChildren(n, n.dataChildren.map(uncaptured))
    case NodeData.Command(CommandKind.BranchReset(_)) => group(disjunction(n.dataChildren.map(uncaptured)))
    case NodeData.Sequence(_)                         => splice(n, n.dataChildren.map(c => Seq(uncaptured(c))))
    case data                                         => data

  /** Returns the node with the children of the same number in its text (e.g. a group with the name of its capture),
    * where the child of a repetition is in a group if the quantifier would not repeat it as a whole.
    */
  def withChildren(n: SyntaxNode, children: Seq[NodeData]): NodeData = n.data match
    case NodeData.Disjunction(_) => NodeData.Disjunction(children.toIndexedSeq)(n.green.text)
    case NodeData.Repeat(_, q)   => NodeData.Repeat(operand(children.head, quantifierText(q).head), q)(n.green.text)
    case NodeData.Group(kind, _) => NodeData.Group(kind, children.head)(n.green.text)
    case NodeData.Command(CommandKind.Conditional(test, _, no)) =>
      val (body, branches) = children.splitAt(test.nodes.size)
      val written = test match
        case ConditionalTest.LookAround(kind, _) => ConditionalTest.LookAround(kind, body.head)
        case test                                => test
      NodeData.Command(CommandKind.Conditional(written, branches.head, no.map(_ => branches.last)))(n.green.text)
    // A node of other kinds has no children to replace, or is a sequence to splice them into.
    // $COVERAGE-OFF$
    case _ => sys.error("unreachable")
    // $COVERAGE-ON$

  /** Returns the sequence with the nodes of each child spliced into its text. */
  def splice(n: SyntaxNode, parts: Seq[Seq[NodeData]]): NodeData = splice(n.green.text, parts)

  private def splice(text: Text, parts: Seq[Seq[NodeData]]): NodeData =
    val builder = new SequenceBuilder
    for element <- text.elements do
      element match
        case TextElement.Child(index) => parts(index).foreach(builder.add)
        case element                  => builder.addElement(element)
    builder.result()

  /** Returns the node without the quoting and case commands (e.g. `\Q` and `\E`), where the characters that they change
    * are escaped (e.g. `\(b` for `\Q(b\E`), and so are the blanks with `escapesBlanks`.
    */
  def unquoted(n: SyntaxNode, escapesBlanks: Boolean): NodeData =
    val text = Text(n.green.text.elements.filterNot(_.isCaseCommand))
    n.data match
      case NodeData.Literal(value)  => ClassBuilder.literal(value, escapesBlanks)
      case data: NodeData.Backslash =>
        // Perl's `\Q` adds the backslashes, which are not in the source.
        val source = Printer.print(data)
        if source.startsWith("\\") && source != "\\" then data
        else data.withText(Text(Seq(TextElement.Piece(s"\\$source"))))
      case NodeData.Sequence(_) => splice(text, n.dataChildren.map(c => Seq(unquoted(c, escapesBlanks))))
      case NodeData.Group(_, _) | NodeData.Disjunction(_) | NodeData.Repeat(_, _) |
          NodeData.Command(_: CommandKind.Conditional) =>
        withChildren(n, n.dataChildren.map(unquoted(_, escapesBlanks))).withText(text)
      case data => data

  /** Returns the node to repeat, in a group unless a quantifier repeats it as a whole as the parser reads it. */
  private def operand(n: NodeData, next: Char): NodeData =
    val isRepeatable = n match
      case NodeData.Literal(_) | NodeData.Class(_, _) | NodeData.ExtendedClass(_) | NodeData.Dot() |
          NodeData.Group(_, _) =>
        true
      case NodeData.Backslash(_: BackslashKind.Assert)                             => false
      case NodeData.Backslash(_) | NodeData.UnicodeList(_) | NodeData.Expansion(_) => true
      case NodeData.ByteLiteral(_) | NodeData.NamedSequence(_)                     => true
      case _                                                                       => false
    if isRepeatable && !continues(n)(next) then n else group(n)

  private def quantifierText(q: Quantifier): String =
    val text = q match
      case Quantifier.Star(_)              => "*"
      case Quantifier.Plus(_)              => "+"
      case Quantifier.Question(_)          => "?"
      case Quantifier.Exact(n, _)          => s"{$n}"
      case Quantifier.Bounded(min, max, _) => s"{$min,$max}"
      case Quantifier.MaxBounded(max, _)   => s"{,$max}"
      case Quantifier.Unbounded(min, _)    => s"{$min,}"
    q.strategy match
      case BacktrackStrategy.Greedy     => text
      case BacktrackStrategy.Lazy       => s"$text?"
      case BacktrackStrategy.Possessive => s"$text+"

  /** Returns the characters that the last token of the node reads as its part when they follow it (e.g. a digit after
    * `\1`, and `?` after `a*`).
    */
  private def continues(n: NodeData): Char => Boolean =
    n.text.elements.reverseIterator.find(isWritten(n, _)) match
      case Some(TextElement.Child(index)) =>
        n.children(index) match
          case child: NodeData => continues(child)
          case _               => _ => false
      case Some(TextElement.Piece(_)) =>
        n match
          case NodeData.Repeat(_, _)    => c => c == '?' || c == '+' || c == '*' || c == '{'
          case NodeData.Backslash(kind) => backslashContinues(kind)
          case NodeData.Literal(value) if features.unitMode.isCodePoint && UTF16Encoding.isHighSurrogate(value) =>
            UTF16Encoding.isLowSurrogate(_)
          case _ => _ => false
      case _ => _ => false

  private def isWritten(n: NodeData, element: TextElement): Boolean = element match
    case TextElement.Child(index)   => n.children(index).width > 0
    case TextElement.Piece(text)    => text.nonEmpty
    case TextElement.Trivia(trivia) => trivia.text.nonEmpty

  private def backslashContinues(kind: BackslashKind): Char => Boolean = kind match
    case BackslashKind.EscapeBackReference(
          BackReferenceStyle.BareBackReference | BackReferenceStyle.GBackReference(NameStyle.Bare),
          _
        ) =>
      _.isDigit
    case BackslashKind.Escape(EscapeStyle.BareOctal, _) => _.isDigit
    case BackslashKind.Escape(EscapeStyle.Hex1, _)      => isHexDigit
    case BackslashKind.Escape(EscapeStyle.Hex0, _)      => c => isHexDigit(c) || c == '{'
    // Ruby reads `\k<`, `\g<` and `\p{` as escapes, but `\k`, `\g` and `\p` before another character as letters.
    case BackslashKind.Unknown(value) if value.toChar.isLetter => c => c == '{' || c == '<' || c == '\''
    case BackslashKind.EscapeClass(EscapeClassKind.NonNewline) => _ == '{'
    case BackslashKind.Assert(AssertKind.Boundary(None) | AssertKind.NonBoundary(None)) => _ == '{'
    case _                                                                              => _ => false

  private def isHexDigit(c: Char): Boolean = c.isDigit || 'a' <= c && c <= 'f' || 'A' <= c && c <= 'F'

  private def child(index: Int): TextElement = TextElement.Child(index)

  /** SequenceBuilder builds a sequence of nodes and the text between them. */
  private final class SequenceBuilder:

    private val nodes = IndexedSeq.newBuilder[NodeData]
    private val elements = Seq.newBuilder[TextElement]
    private var count = 0
    private var last: Option[NodeData] = None

    /** Adds the node, or the items of a sequence with the text between them. */
    def add(n: NodeData): Unit = n match
      case NodeData.Sequence(_) =>
        for element <- n.text.elements do
          element match
            case TextElement.Child(index) =>
              n.children(index) match
                case item: NodeData => add(item)
                // The children of a sequence are pattern nodes.
                // $COVERAGE-OFF$
                case _ => sys.error("unreachable")
                // $COVERAGE-ON$
            case element => addElement(element)
      case _ =>
        val written = last match
          case Some(before) if Printer.print(n).headOption.exists(continues(before)) => group(n)
          case _                                                                     => n
        nodes += written
        elements += child(count)
        count += 1
        // An empty node keeps nothing apart (e.g. the characters of Perl's expansion after the first).
        if written.width > 0 then last = Some(written)

    /** Adds a part of the text between the nodes, which keeps them apart. */
    def addElement(element: TextElement): Unit =
      elements += element
      last = None

    /** Returns the sequence, or its only node with the text around it, as the parser makes the root. */
    def result(): NodeData =
      val ns = nodes.result()
      val es = elements.result()
      ns match
        case Seq(n) =>
          if es == Seq(child(0)) then n
          else n.withText(Text(es.flatMap(e => if e == child(0) then n.text.elements else Seq(e))))
        case _ => NodeData.Sequence(ns)(Text(es))
