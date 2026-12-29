package codes.quine.labs.recheck
package repair
package edit

import scala.annotation.tailrec
import scala.collection.mutable

import codes.quine.labs.resyntax.ast.BackslashKind
import codes.quine.labs.resyntax.ast.CommandKind
import codes.quine.labs.resyntax.ast.ConditionalTest
import codes.quine.labs.resyntax.ast.GroupKind
import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.Quantifier
import codes.quine.labs.resyntax.ast.Reference
import codes.quine.labs.resyntax.ast.SourceLocation
import codes.quine.labs.resyntax.ast.SyntaxNode
import codes.quine.labs.resyntax.charset.CharSet
import codes.quine.labs.resyntax.ir.IRAssertKind
import codes.quine.labs.resyntax.ir.IRNode
import codes.quine.labs.resyntax.ir.IRNodeData
import codes.quine.labs.resyntax.ir.IRPattern

/** AtomLoop is a greedy repetition of an atom without a maximum. */
private[repair] final case class AtomLoop(set: CharSet, min: Int, atom: SyntaxNode)

/** EditTree is the syntax tree of a pattern that the edits read, with its IR, the syntax of its dialect, and the
  * indices of the captures that a repair keeps.
  *
  * The edits read the nodes of the tree, and make the nodes that replace them by [[writer]]. [[edit]] makes the tree of
  * the replacements.
  */
private[repair] final class EditTree(
    val root: SyntaxNode,
    val ir: IRPattern,
    val features: RepairFeatureSet,
    val kept: Set[Int]
):

  val writer: NodeWriter = NodeWriter(features)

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

  /** The line terminators of the assertions of the start of a line by their locations. */
  private val lineTerminators: Map[SourceLocation, CharSet] =
    def walk(n: IRNode): Seq[(SourceLocation, CharSet)] =
      val found = n.data match
        case IRNodeData.Assert(IRAssertKind.LineBegin(terminators, _)) =>
          Seq(n.loc -> CharSet.of(terminators.chars.toSeq*))
        case _ => Seq.empty
      found ++ n.children.flatMap(walk)

    walk(ir.node).toMap

  /** The indices of the captures by the locations of their groups. */
  private val captureIndices: Map[SourceLocation, Int] = ir.captureGroups.map(group => group.loc -> group.index).toMap

  /** The largest index of the captures that the pattern refers to. */
  private val lastReferred: Int = ir.referredCaptures.maxOption.getOrElse(0)

  /** The start of the last relative reference (e.g. `\g{-1}`), which counts the captures before it, or `0`. */
  private val lastRelative: Int =
    def isRelative(ref: Reference): Boolean = ref match
      case Reference.LeveledReference(base, _) => isRelative(base)
      case ref                                 => ref.isInstanceOf[Reference.RelativeReference]

    def hasRelative(n: SyntaxNode): Boolean = n.green match
      case NodeData.Backslash(BackslashKind.EscapeBackReference(_, ref))                       => isRelative(ref)
      case NodeData.Backslash(BackslashKind.EscapeCall(_, ref))                                => isRelative(ref)
      case NodeData.Command(CommandKind.RelativeCall(_))                                       => true
      case NodeData.Command(CommandKind.Conditional(ConditionalTest.Relative(_), _, _))        => true
      case NodeData.Command(CommandKind.Conditional(ConditionalTest.Referenced(_, ref), _, _)) => isRelative(ref)
      case NodeData.Group(GroupKind.ScanSubstring(_, refs), _) => refs.exists(isRelative)
      case _                                                   => false

    def walk(n: SyntaxNode): Int =
      (Option.when(hasRelative(n))(n.loc.start) ++ n.children.map(walk)).maxOption.getOrElse(0)

    walk(root)

  /** Whether an unnamed group does not capture only because of the named ones. */
  private val ignoresUnnamed: Boolean =
    def walk(n: SyntaxNode): Boolean = n.green match
      case NodeData.Group(GroupKind.IndexedCapture, _) if !captureIndices.contains(n.loc) => true
      case _                                                                              => n.children.exists(walk)

    features.ignoresUnnamedCaptureWithNamedCapture && walk(root)

  /** Returns the children that the edits visit, which are not the ones of every node (e.g. of a branch reset). */
  def children(n: SyntaxNode): Seq[SyntaxNode] = n.data match
    case NodeData.Disjunction(_) | NodeData.Sequence(_) | NodeData.Repeat(_, _) | NodeData.Group(_, _) |
        NodeData.Command(_: CommandKind.Conditional) =>
      n.dataChildren
    case _ => Seq.empty

  /** Whether the node is a branch of a conditional, which is not the body of its look-around condition. */
  def isBranch(n: SyntaxNode): Boolean = n.parent.exists: parent =>
    parent.data match
      case NodeData.Command(CommandKind.Conditional(test, _, _)) =>
        !parent.dataChildren.take(test.nodes.size).contains(n)
      case _ => false

  /** Returns the items of the node, which are its children for a sequence and itself for another node. */
  def items(n: SyntaxNode): Seq[SyntaxNode] = n.data match
    case NodeData.Sequence(_) => n.dataChildren
    case _                    => Seq(n)

  /** The set of the atom, if it reads a character of the set. */
  def setOf(n: SyntaxNode): Option[CharSet] = if n.data.isAtom then sets.get(n.loc) else None

  /** The set of the node, if it reads a character of the set, by an atom or by alternatives of atoms. */
  private def unionOf(n: SyntaxNode): Option[CharSet] =
    disjunctionIn(n).fold(setOf(unwrap(n)))(d => traverse(d.dataChildren)(setOf).map(CharSet.union))

  /** The characters that end a line before the node, if it asserts the start of a line. */
  def lineTerminatorsOf(n: SyntaxNode): Option[CharSet] = lineTerminators.get(n.loc)

  def hasCapture(n: SyntaxNode): Boolean = n.green match
    case NodeData.Group(kind, _) if kind.isCapture => true
    case NodeData.Group(_: GroupKind.Balance, _)   => true
    case _                                         => n.children.exists(hasCapture)

  def quantifierOf(n: SyntaxNode): Option[Quantifier] = n.data match
    case NodeData.Repeat(_, q) => Some(q)
    case _                     => None

  def loopOf(n: SyntaxNode): Option[AtomLoop] = n.data match
    case NodeData.Repeat(_, q) if q.isGreedyLoop =>
      val atom = n.child(0)
      setOf(atom).map(AtomLoop(_, q.minCount, atom))
    case _ => None

  /** The set that the greedy repetition without a maximum reads, by an atom or by alternatives of atoms. */
  def loopSetOf(n: SyntaxNode): Option[CharSet] =
    quantifierOf(n).filter(_.isGreedyLoop).flatMap(_ => unionOf(n.child(0)))

  /** The sets that the node reads in turn, if it reads a fixed number of atoms, up to the length of an example. */
  def setWord(n: SyntaxNode): Option[Seq[CharSet]] = n.data match
    case NodeData.Sequence(_)                                                      => setWordOf(n.dataChildren)
    case NodeData.Group(GroupKind.NonCapture, _)                                   => setWord(n.child(0))
    case NodeData.Repeat(_, Quantifier.Exact(k, _)) if k <= ExampleInput.MaxLength =>
      setOf(n.child(0)).map(Seq.fill(k)(_))
    case _ => setOf(n).map(Seq(_))

  /** The sets that the nodes read in turn, if they read a fixed number of atoms, up to the length of an example. */
  def setWordOf(ns: Seq[SyntaxNode]): Option[Seq[CharSet]] = joinWords(ns, setWord)

  /** The words of the nodes in turn as one, if every node has one, up to the length of an example. */
  def joinWords(ns: Seq[SyntaxNode], wordOf: SyntaxNode => Option[Seq[CharSet]]): Option[Seq[CharSet]] =
    ns.foldLeft(Option(Seq.empty[CharSet])): (word, n) =>
      word.flatMap(w => wordOf(n).map(w ++ _)).filter(_.size <= ExampleInput.MaxLength)

  /** Returns the results of `f` on the nodes, if it has one on every node. */
  def traverse[A](ns: Seq[SyntaxNode])(f: SyntaxNode => Option[A]): Option[Seq[A]] =
    ns.foldLeft(Option(Seq.empty[A]))((results, n) => results.flatMap(rs => f(n).map(rs :+ _)))

  /** Returns the node out of the transparent groups around it. */
  @tailrec
  def unwrap(n: SyntaxNode): SyntaxNode = n.data match
    case NodeData.Group(kind, _) if kind.isTransparent => unwrap(n.child(0))
    case _                                             => n

  /** Returns the node out of the non-capture groups around it. */
  @tailrec
  def ungroup(n: SyntaxNode): SyntaxNode = n.data match
    case NodeData.Group(GroupKind.NonCapture, _) => ungroup(n.child(0))
    case _                                       => n

  /** The disjunction that the node is, out of the transparent groups around it. */
  def disjunctionIn(n: SyntaxNode): Option[SyntaxNode] =
    Some(unwrap(n)).filter(_.data.isInstanceOf[NodeData.Disjunction])

  /** The first atom that the node reads, if it starts with one that it reads at least once. */
  def firstAtom(n: SyntaxNode): Option[SyntaxNode] = n.data match
    case NodeData.Sequence(_)                          => n.dataChildren.headOption.flatMap(firstAtom)
    case NodeData.Group(kind, _) if kind.isTransparent => firstAtom(n.child(0))
    case NodeData.Repeat(_, q) if q.minCount >= 1      => firstAtom(n.child(0))
    case data                                          => Option.when(data.isAtom)(n)

  /** The characters that the node reads first, if it reads one first in each way. */
  def firstSet(n: SyntaxNode): Option[CharSet] = n.data match
    case NodeData.Disjunction(_)                       => traverse(n.dataChildren)(firstSet).map(CharSet.union)
    case NodeData.Sequence(_)                          => n.dataChildren.headOption.flatMap(firstSet)
    case NodeData.Group(kind, _) if kind.isTransparent => firstSet(n.child(0))
    case NodeData.Repeat(_, q) if q.minCount >= 1      => firstSet(n.child(0))
    case _                                             => setOf(n)

  /** Whether a match may skip the node, reading nothing and asserting nothing (e.g. not `\b` or a look-around). */
  def isSkippable(n: SyntaxNode): Boolean = n.data match
    case NodeData.Repeat(_, q)                         => q.minCount == 0
    case NodeData.Sequence(_)                          => n.dataChildren.forall(isSkippable)
    case NodeData.Disjunction(_)                       => n.dataChildren.exists(isSkippable)
    case NodeData.Group(kind, _) if kind.isTransparent => isSkippable(n.child(0))
    case _                                             => false

  /** The characters that the items may read first, over the skippable ones. */
  def startSet(ns: Seq[SyntaxNode]): CharSet =
    val (skippable, rest) = ns.span(isSkippable)
    CharSet.union((skippable ++ rest.take(1)).map(startSet))

  private def startSet(n: SyntaxNode): CharSet = n.data match
    case NodeData.Sequence(_)                          => startSet(n.dataChildren)
    case NodeData.Disjunction(_)                       => CharSet.union(n.dataChildren.map(startSet))
    case NodeData.Repeat(_, _)                         => startSet(n.child(0))
    case NodeData.Group(kind, _) if kind.isTransparent => startSet(n.child(0))
    case _                                             => setOf(n).getOrElse(CharSet.empty)

  /** Returns the items with the ones of the groups at the start out of them. */
  def open(ns: Seq[SyntaxNode]): Seq[SyntaxNode] = ns.headOption match
    case Some(n) =>
      n.data match
        case NodeData.Group(kind, inner) if kind.isTransparent && !inner.isInstanceOf[NodeData.Disjunction] =>
          open(items(n.child(0)) ++ ns.tail)
        case _ => ns
    case None => ns

  /** Returns the minimum of the first item that reads at least one character, which reads an atom, with its set. */
  def firstMinimum(ns: Seq[SyntaxNode]): Option[(CharSet, NodeData)] =
    open(ns.dropWhile(isSkippable)) match
      case n +: rest if isSkippable(n) => firstMinimum(rest)
      case n +: _                      =>
        n.data match
          case NodeData.Repeat(_, q) =>
            val atom = n.child(0)
            setOf(atom).map((_, writer.times(atom.data, q.minCount)))
          case _ => setOf(n).map((_, n.data))
      case _ => None

  /** Strips the groups around the node that do not capture, or capture one not kept, with the locations of the latter.
    *
    * A capture before one that a back-reference or a conditional refers to stays, as the number of the latter does. So
    * do one before a relative reference, and a named one without which the unnamed groups would capture.
    */
  def strip(n: SyntaxNode): (SyntaxNode, Seq[SourceLocation]) = n.data match
    case NodeData.Group(GroupKind.NonCapture, _)                               => strip(n.child(0))
    case NodeData.Group(kind, _) if kind.isCapture && isRemovable(n.loc, kind) =>
      val (stripped, removed) = strip(n.child(0))
      (stripped, n.loc +: removed)
    case _ => (n, Seq.empty)

  private def isRemovable(loc: SourceLocation, kind: GroupKind): Boolean =
    captureIndices.get(loc).exists(index => !kept.contains(index) && index > lastReferred) &&
      loc.start >= lastRelative && (kind == GroupKind.IndexedCapture || !ignoresUnnamed)

  /** Returns the tree where each node of the edits (the same object) becomes its nodes, which are spliced into the
    * sequence that it is in, and grouped if a repetition repeats them.
    *
    * The other nodes keep their texts, and the nodes around the edits get the texts with the replacements.
    */
  def edit(edits: (SyntaxNode, Seq[NodeData])*): NodeData =
    import writer.*

    def isEdited(n: SyntaxNode): Boolean = edits.exists((target, _) => target.isWithin(n))

    def update(n: SyntaxNode): Seq[NodeData] =
      edits.find(_._1 eq n) match
        case Some((_, replacement)) => replacement
        case None                   => if isEdited(n) then Seq(rebuild(n)) else Seq(n.data)

    def rebuild(n: SyntaxNode): NodeData = n.data match
      case NodeData.Sequence(_) => splice(n, n.dataChildren.map(update))
      case NodeData.Disjunction(_) | NodeData.Repeat(_, _) | NodeData.Group(_, _) |
          NodeData.Command(_: CommandKind.Conditional) =>
        withChildren(n, n.dataChildren.map(c => sequence(update(c))))
      // The edits are not in the other nodes.
      // $COVERAGE-OFF$
      case data => data
      // $COVERAGE-ON$

    edits.find(_._1 eq root) match
      // The trivia around the root stay around its replacement.
      case Some((_, replacement)) =>
        val (leading, trailing) = rootEdges(root.green)
        sequence(replacement, leading, trailing)
      case None => sequence(update(root))

  /** Returns the tree without the alternative of the index in the disjunction. */
  def removeAlternative(n: SyntaxNode, i: Int): NodeData =
    n.dataChildren.patch(i, Nil, 1).map(_.data) match
      case Seq(rest) => edit(n -> Seq(rest))
      case rest      => edit(n -> Seq(writer.disjunction(rest)))
