package codes.quine.labs.recheck
package repair
package edit

import scala.collection.mutable

import codes.quine.labs.resyntax.ast.AssertKind
import codes.quine.labs.resyntax.ast.AssertNameStyle
import codes.quine.labs.resyntax.ast.BackReferenceStyle
import codes.quine.labs.resyntax.ast.BackslashKind
import codes.quine.labs.resyntax.ast.BacktrackStrategy
import codes.quine.labs.resyntax.ast.EscapeClassKind
import codes.quine.labs.resyntax.ast.EscapeStyle
import codes.quine.labs.resyntax.ast.Green
import codes.quine.labs.resyntax.ast.GroupKind
import codes.quine.labs.resyntax.ast.NameStyle
import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.Quantifier
import codes.quine.labs.resyntax.ast.SourceLocation
import codes.quine.labs.resyntax.ast.SyntaxNode
import codes.quine.labs.resyntax.ast.Text
import codes.quine.labs.resyntax.ast.TextElement
import codes.quine.labs.resyntax.charset.CharSet
import codes.quine.labs.resyntax.charset.UTF16Encoding
import codes.quine.labs.resyntax.ir.IRNode
import codes.quine.labs.resyntax.ir.IRNodeData
import codes.quine.labs.resyntax.ir.IRPattern
import codes.quine.labs.resyntax.printer.Printer

/** AtomLoop is a greedy repetition of an atom without a maximum. */
private[repair] final case class AtomLoop(set: CharSet, min: Int, atom: SyntaxNode)

extension (node: SyntaxNode)

  /** The pattern node of the node, without the trivia around the root (e.g. the blanks of ` a ` in the extended mode),
    * which stay around the edited root (see [[EditTree.edit]]).
    */
  private[repair] def data: NodeData = node.green match
    case data: NodeData =>
      if node.parent.isEmpty && rootEdges(data) != (Seq.empty, Seq.empty) then
        val elements = data.text.elements
        val (leading, trailing) = rootEdges(data)
        data.withText(Text(elements.slice(leading.size, elements.size - trailing.size)))
      else data
    // The edits read only the pattern nodes, not the items of a class.
    // $COVERAGE-OFF$
    case green => throw new IllegalArgumentException(s"not a pattern node: $green")
    // $COVERAGE-ON$

/** Returns the trivia at the start and at the end of the text of the root, which the parser puts around its node. */
private def rootEdges(root: Green): (Seq[TextElement], Seq[TextElement]) =
  def isTrivia(element: TextElement): Boolean = element.isInstanceOf[TextElement.Trivia]
  val elements = root.text.elements
  val leading = elements.takeWhile(isTrivia)
  (leading, elements.drop(leading.size).reverse.takeWhile(isTrivia).reverse)

/** EditTree is the syntax tree of a pattern that the edits read, with its IR, the syntax of its dialect, and the
  * indices of the captures that a repair keeps.
  *
  * The edits read the nodes of the tree, and write the nodes that replace them with their texts, which keep the texts
  * of the nodes of the tree in them. [[edit]] makes the tree of the replacements.
  */
private[repair] final class EditTree(
    val root: SyntaxNode,
    val ir: IRPattern,
    val features: RepairFeatureSet,
    val kept: Set[Int]
):

  /** The sets of the atoms by their locations, unless a location has more than one. */
  private val sets: Map[SourceLocation, CharSet] =
    val found = mutable.Map.empty[SourceLocation, Option[CharSet]]

    def walk(n: IRNode): Unit =
      n.data match
        case IRNodeData.Chars(set) if n.loc != SourceLocation.Invalid =>
          found(n.loc) = if found.contains(n.loc) then None else Some(set)
        case _ => ()
      n.children.foreach(walk)

    walk(ir.node)
    found.collect { case (loc, Some(set)) => loc -> set }.toMap

  /** The indices of the captures by the locations of their groups. */
  private val captureIndices: Map[SourceLocation, Int] =
    val found = mutable.Map.empty[SourceLocation, Int]

    def walk(n: IRNode): Unit =
      n.data match
        case IRNodeData.Capture(index, _, _) if n.loc != SourceLocation.Invalid => found(n.loc) = index
        case _                                                                  => ()
      n.children.foreach(walk)

    walk(ir.node)
    found.toMap

  // ---------------------------------------------------------------------------------------------------------------
  // Reading

  def children(n: SyntaxNode): Seq[SyntaxNode] = n.data match
    case NodeData.Disjunction(_) | NodeData.Sequence(_) | NodeData.Repeat(_, _) | NodeData.Group(_, _) =>
      n.dataChildren
    case _ => Seq.empty

  /** Returns the items of the node, which are its children for a sequence and itself for another node. */
  def items(n: SyntaxNode): Seq[SyntaxNode] = n.data match
    case NodeData.Sequence(_) => n.dataChildren
    case _                    => Seq(n)

  def isAtom(n: SyntaxNode): Boolean = n.data match
    case NodeData.Literal(_) | NodeData.Class(_, _) | NodeData.Dot() | NodeData.Backslash(_) => true
    case _                                                                                   => false

  /** The set of the atom, if it reads a character of the set. */
  def setOf(n: SyntaxNode): Option[CharSet] = if isAtom(n) then sets.get(n.loc) else None

  def hasCapture(n: SyntaxNode): Boolean = n.data match
    case NodeData.Group(kind, _) if isCapture(kind) => true
    case NodeData.Group(_: GroupKind.Balance, _)    => true
    case _                                          => children(n).exists(hasCapture)

  def isCapture(kind: GroupKind): Boolean = kind match
    case GroupKind.IndexedCapture | _: GroupKind.NamedCapture | _: GroupKind.PNamedCapture => true
    case _                                                                                 => false

  def min(q: Quantifier): Option[Int] = q match
    case Quantifier.Star(_)         => Some(0)
    case Quantifier.Plus(_)         => Some(1)
    case Quantifier.Unbounded(m, _) => Some(m)
    case _                          => None

  def minimumCount(q: Quantifier): Int = q match
    case Quantifier.Star(_) | Quantifier.Question(_) | Quantifier.MaxBounded(_, _) => 0
    case Quantifier.Plus(_)                                                        => 1
    case Quantifier.Exact(n, _)                                                    => n
    case Quantifier.Bounded(min, _, _)                                             => min
    case Quantifier.Unbounded(min, _)                                              => min

  /** The maximum count of the repetition, if it has one. */
  def maxCount(q: Quantifier): Option[Int] = q match
    case Quantifier.Star(_) | Quantifier.Plus(_) | Quantifier.Unbounded(_, _) => None
    case Quantifier.Question(_)                                               => Some(1)
    case Quantifier.Exact(n, _)                                               => Some(n)
    case Quantifier.Bounded(_, k, _)                                          => Some(k)
    case Quantifier.MaxBounded(k, _)                                          => Some(k)

  def loopOf(n: SyntaxNode): Option[AtomLoop] = n.data match
    case NodeData.Repeat(_, q) if q.strategy == BacktrackStrategy.Greedy =>
      val atom = n.child(0)
      for set <- setOf(atom); m <- min(q) yield AtomLoop(set, m, atom)
    case _ => None

  /** The sets that the node reads in turn, if it reads a fixed number of atoms. */
  def setWord(n: SyntaxNode): Option[Seq[CharSet]] = n.data match
    case NodeData.Sequence(_)                       => setWordOf(n.dataChildren)
    case NodeData.Group(GroupKind.NonCapture, _)    => setWord(n.child(0))
    case NodeData.Repeat(_, Quantifier.Exact(k, _)) => setOf(n.child(0)).map(Seq.fill(k)(_))
    case _                                          => setOf(n).map(Seq(_))

  /** The sets that the nodes read in turn, if they read a fixed number of atoms. */
  def setWordOf(ns: Seq[SyntaxNode]): Option[Seq[CharSet]] =
    ns.foldLeft(Option(Seq.empty[CharSet]))((word, n) => word.flatMap(w => setWord(n).map(w ++ _)))

  /** The disjunction that the node is, out of the groups around it that do not capture or capture. */
  def disjunctionIn(n: SyntaxNode): Option[SyntaxNode] = n.data match
    case NodeData.Disjunction(_)                                                    => Some(n)
    case NodeData.Group(kind, _) if kind == GroupKind.NonCapture || isCapture(kind) => disjunctionIn(n.child(0))
    case _                                                                          => None

  /** The first atom that the node reads, if it starts with one that it reads at least once. */
  def firstAtom(n: SyntaxNode): Option[SyntaxNode] = n.data match
    case NodeData.Sequence(_) => n.dataChildren.headOption.flatMap(firstAtom)
    case NodeData.Group(kind, _) if kind == GroupKind.NonCapture || isCapture(kind) => firstAtom(n.child(0))
    case NodeData.Repeat(_, q) if minimumCount(q) >= 1                              => firstAtom(n.child(0))
    case _                                                                          => Option.when(isAtom(n))(n)

  /** The characters that the node reads first, if it reads one first in each way. */
  def firstSet(n: SyntaxNode): Option[CharSet] = n.data match
    case NodeData.Disjunction(_) =>
      n.dataChildren.foldLeft(Option(CharSet.empty))((set, a) => set.flatMap(s => firstSet(a).map(s.union)))
    case NodeData.Sequence(_) => n.dataChildren.headOption.flatMap(firstSet)
    case NodeData.Group(kind, _) if kind == GroupKind.NonCapture || isCapture(kind) => firstSet(n.child(0))
    case NodeData.Repeat(_, q) if minimumCount(q) >= 1                              => firstSet(n.child(0))
    case _                                                                          => setOf(n)

  /** Strips the groups around the node that do not capture, or capture one not kept, with the indices of the latter.
    */
  def strip(n: SyntaxNode): (SyntaxNode, Seq[Int]) = n.data match
    case NodeData.Group(GroupKind.NonCapture, _)    => strip(n.child(0))
    case NodeData.Group(kind, _) if isCapture(kind) =>
      captureIndices.get(n.loc) match
        case Some(index) if !kept.contains(index) =>
          val (stripped, indices) = strip(n.child(0))
          (stripped, index +: indices)
        case _ => (n, Seq.empty)
    case _ => (n, Seq.empty)

  // ---------------------------------------------------------------------------------------------------------------
  // Writing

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

  /** Returns the alternatives as a disjunction. */
  def disjunction(ns: Seq[NodeData]): NodeData =
    val elements = ns.indices.flatMap(i => (if i == 0 then Seq.empty else Seq(TextElement.Piece("|"))) :+ child(i))
    NodeData.Disjunction(ns)(Text(elements))

  /** Returns the nodes as one, a sequence of them unless it is only one, as the parser does.
    *
    * The items of a sequence among them are spliced into it with the text between them, and a node whose first
    * character the node before it would read as a part is in a group (e.g. `1` after `\1`).
    */
  def sequence(ns: Seq[NodeData]): NodeData =
    val builder = new SequenceBuilder
    ns.foreach(builder.add)
    builder.result()

  /** Returns a repetition of the node, in a group if the quantifier would not repeat it as a whole. */
  def repeat(n: NodeData, q: Quantifier): NodeData =
    val text = quantifierText(q)
    NodeData.Repeat(operand(n, text.head), q)(Text(Seq(child(0), TextElement.Piece(text))))

  /** Returns exactly the minimum of the loop. */
  def minimum(loop: AtomLoop): NodeData =
    if loop.min == 1 then loop.atom.data
    else repeat(loop.atom.data, Quantifier.Exact(loop.min, BacktrackStrategy.Greedy))

  /** Returns the set of the atom without the characters of `removed`, as the complement of the escape's complement if
    * the atom is a class escape (e.g. `[^\S\n]` for `\s` without `\n`).
    */
  def without(atom: SyntaxNode, set: CharSet, removed: CharSet): NodeData =
    val complements = Map[EscapeClassKind, EscapeClassKind](
      EscapeClassKind.Space -> EscapeClassKind.NonSpace,
      EscapeClassKind.Word -> EscapeClassKind.NonWord,
      EscapeClassKind.Digit -> EscapeClassKind.NonDigit,
      EscapeClassKind.NonSpace -> EscapeClassKind.Space,
      EscapeClassKind.NonWord -> EscapeClassKind.Word,
      EscapeClassKind.NonDigit -> EscapeClassKind.Digit
    )
    val complement = atom.data match
      case NodeData.Backslash(BackslashKind.EscapeClass(klass)) => complements.get(klass)
      case _                                                    => None
    complement match
      case Some(klass) =>
        val items = ClassBuilder.escapeClass(klass) +: ClassBuilder.items(set.intersect(removed), features)
        ClassBuilder.klass(true, ClassBuilder.union(items))
      case None => ClassBuilder(set.diff(removed), features)

  /** Returns the tree where each node of the edits (the same object) becomes its nodes, which are spliced into the
    * sequence that it is in, and grouped if a repetition repeats them.
    *
    * The other nodes keep their texts, and the nodes around the edits get the texts with the replacements.
    */
  def edit(edits: (SyntaxNode, Seq[NodeData])*): NodeData =
    def isEdited(n: SyntaxNode): Boolean = edits.exists((target, _) => (target eq n) || target.ancestors.exists(_ eq n))

    def update(n: SyntaxNode): Seq[NodeData] =
      edits.find(_._1 eq n) match
        case Some((_, replacement)) => replacement
        case None                   => if isEdited(n) then Seq(rebuild(n)) else Seq(n.data)

    def rebuild(n: SyntaxNode): NodeData = n.data match
      case NodeData.Disjunction(_) => withChildren(n, n.dataChildren.map(c => sequence(update(c))))
      case NodeData.Sequence(_)    => splice(n, n.dataChildren.map(update))
      case NodeData.Repeat(_, _)   => withChildren(n, Seq(sequence(update(n.child(0)))))
      case NodeData.Group(_, _)    => withChildren(n, Seq(sequence(update(n.child(0)))))
      // The edits are not in the other nodes.
      // $COVERAGE-OFF$
      case data => data
      // $COVERAGE-ON$

    edits.find(_._1 eq root) match
      // The trivia around the root stay around its replacement.
      case Some((_, replacement)) =>
        val (leading, trailing) = rootEdges(root.green)
        val builder = new SequenceBuilder
        leading.foreach(builder.addElement)
        replacement.foreach(builder.add)
        trailing.foreach(builder.addElement)
        builder.result()
      case None => sequence(update(root))

  /** Returns the tree without the alternative of the index in the disjunction. */
  def removeAlternative(n: SyntaxNode, i: Int): NodeData =
    n.dataChildren.patch(i, Nil, 1).map(_.data) match
      case Seq(rest) => edit(n -> Seq(rest))
      case rest      => edit(n -> Seq(disjunction(rest)))

  /** Returns the group of the node with the child, which keeps the text of the group (e.g. the name of a capture). */
  def regroup(group: SyntaxNode, child: NodeData): NodeData = withChildren(group, Seq(child))

  /** Returns a copy of the node without the captures, where a group remains only if the parser needs it. */
  def uncaptured(n: SyntaxNode): NodeData = n.data match
    case NodeData.Group(kind, _) if isCapture(kind) =>
      uncaptured(n.child(0)) match
        case inner: NodeData.Disjunction => group(inner)
        case inner                       => inner
    case NodeData.Group(_, _) | NodeData.Disjunction(_) | NodeData.Repeat(_, _) =>
      withChildren(n, n.dataChildren.map(uncaptured))
    case NodeData.Sequence(_) => splice(n, n.dataChildren.map(c => Seq(uncaptured(c))))
    case data                 => data

  /** Returns the node with the children of the same number in its text, where the child of a repetition is in a group
    * if the quantifier would not repeat it as a whole.
    */
  private def withChildren(n: SyntaxNode, children: Seq[NodeData]): NodeData = n.data match
    case NodeData.Disjunction(_) => NodeData.Disjunction(children)(n.green.text)
    case NodeData.Sequence(_)    => NodeData.Sequence(children)(n.green.text)
    case NodeData.Repeat(_, q)   => NodeData.Repeat(operand(children.head, quantifierText(q).head), q)(n.green.text)
    case NodeData.Group(kind, _) => NodeData.Group(kind, children.head)(n.green.text)
    // A node of other kinds has no children to replace.
    // $COVERAGE-OFF$
    case data => throw new IllegalArgumentException(s"no children to replace: $data")
    // $COVERAGE-ON$

  /** Returns the sequence with the nodes of each child spliced into its text. */
  private def splice(n: SyntaxNode, parts: Seq[Seq[NodeData]]): NodeData =
    val builder = new SequenceBuilder
    for element <- n.green.text.elements do
      element match
        case TextElement.Child(index) => parts(index).foreach(builder.add)
        case element                  => builder.addElement(element)
    builder.result()

  /** Returns the node to repeat, in a group unless a quantifier repeats it as a whole as the parser reads it. */
  private def operand(n: NodeData, next: Char): NodeData =
    val isRepeatable = n match
      case NodeData.Literal(_) | NodeData.Class(_, _) | NodeData.Dot() | NodeData.Group(_, _) => true
      case NodeData.Backslash(_: BackslashKind.Assert)                                        => false
      case NodeData.Backslash(_) | NodeData.UnicodeList(_) | NodeData.Expansion(_)            => true
      case _                                                                                  => false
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
          case NodeData.Literal(value) if features.mode.isCodePoint && UTF16Encoding.isHighSurrogate(value) =>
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

    private val nodes = Seq.newBuilder[NodeData]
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
                case item => throw new IllegalArgumentException(s"not a pattern node: $item")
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
