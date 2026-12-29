package codes.quine.labs.resyntax.ir
package build

import scala.collection.mutable

import codes.quine.labs.resyntax.ast.BackslashKind
import codes.quine.labs.resyntax.ast.CommandKind
import codes.quine.labs.resyntax.ast.ConditionalTest
import codes.quine.labs.resyntax.ast.GroupKind
import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.SyntaxNode

/** ReferenceSite is the state of capture groups at a node referring to a group. */
private[build] final case class ReferenceSite(
    /** The index of the last group opened before the node. */
    opened: Int,
    /** The indices of the groups enclosing the node. */
    open: Set[Int],
    /** The names of the groups opened before the node. */
    namesBefore: Set[String],
    /** The first index of the groups in the outermost look-behind enclosing the node. */
    lookBehindFrom: Option[Int],
    /** The indices of the groups opened before the node in the source order, which a branch reset does not rewind. */
    openedInOrder: Vector[Int]
)

/** CaptureTable is the capture numbering of a pattern. */
private[build] final class CaptureTable(
    indices: Map[SyntaxNode, Int],
    sites: Map[SyntaxNode, ReferenceSite],
    /** The largest index. */
    val count: Int,
    /** The defined indices, which can be sparse in .NET. */
    val defined: Set[Int],
    /** The indices of each name. */
    val names: Map[String, Seq[Int]],
    val groups: Map[Int, Seq[SyntaxNode]],
    /** Whether the pattern has a branch reset. */
    val hasBranchReset: Boolean,
    /** The flags at each character-level node of a Perl or Ruby pattern, which its look-behind widths and Perl's
      * interpolated extended classes depend on.
      */
    charFlags: Map[SyntaxNode, IRCharFlagSet]
):

  def indexOf(node: SyntaxNode): Option[Int] = indices.get(node)

  def charFlagsOf(node: SyntaxNode): Option[IRCharFlagSet] = charFlags.get(node)

  def siteOf(node: SyntaxNode): ReferenceSite =
    sites.getOrElse(node, sys.error("unreachable"))

  /** Returns the indices of the name that the body of a conditional's test is, which .NET reads as a capture test (e.g.
    * `(?(x)a|b)`).
    */
  def testedBy(body: SyntaxNode): Option[Seq[Int]] =
    val name = body.data match
      case NodeData.Literal(c)      => Some(String(Character.toChars(c)))
      case NodeData.Sequence(nodes) =>
        val cs = nodes.collect { case NodeData.Literal(c) => String(Character.toChars(c)) }
        Option.when(cs.size == nodes.size)(cs.mkString)
      case _ => None
    name.flatMap(names.get)

  /** Returns the groups in the order of the source, where a numeric name of .NET is not a name. */
  def captureGroups: Seq[IRCaptureGroup] =
    val groups =
      for (node, index) <- indices.toSeq
      yield
        val name = node.green match
          case NodeData.Group(GroupKind.NamedCapture(_, name), _)     => Some(name)
          case NodeData.Group(GroupKind.PNamedCapture(name), _)       => Some(name)
          case NodeData.Group(GroupKind.Balance(_, Some(name), _), _) => Some(name)
          case _                                                      => None
        IRCaptureGroup(index, name.filter(names.contains), node.loc)
    groups.sortBy(_.loc.start)

/** CaptureAnalyzer numbers the capture groups of a whole pattern, including the groups in unsupported nodes. */
private[build] final class CaptureAnalyzer(root: SyntaxNode, initial: BuildingContext):

  private val featureSet = initial.featureSet

  private var context: BuildingContext = initial

  private var next: Int = 1

  private var open: Set[Int] = Set.empty

  private var namesBefore: Set[String] = Set.empty

  private var lookBehindFrom: Option[Int] = None

  private var openedInOrder: Vector[Int] = Vector.empty

  private val indices = mutable.Map.empty[SyntaxNode, Int]

  private val sites = mutable.Map.empty[SyntaxNode, ReferenceSite]

  private val nameIndices = mutable.LinkedHashMap.empty[String, Vector[Int]]

  private val indexNames = mutable.Map.empty[Int, String]

  /** The named groups waiting for their indices, which .NET assigns after the unnamed groups. */
  private val pendingNames = mutable.ArrayBuffer.empty[(SyntaxNode, String)]

  /** The indices that .NET's unnamed and numbered groups use. */
  private val usedIndices = mutable.Set.empty[Int]

  private var hasBranchReset: Boolean = false

  /** Whether .NET's next unnamed group does not capture, after a conditional with a look-around (e.g. `(?(?=a)b)`). */
  private var ignoresNextGroup: Boolean = false

  /** The number of .NET's ignored unnamed groups, which still take the indices before the named groups. */
  private var ignoredGroups: Int = 0

  private val charFlags = mutable.Map.empty[SyntaxNode, IRCharFlagSet]

  private val recordsCharFlags = featureSet.lookBehindRule match
    case IRLookBehindRule.Perl | IRLookBehindRule.Ruby | IRLookBehindRule.ICU => true
    case _                                                                    => false

  private val capturesUnnamed: Boolean =
    !(featureSet.ignoresUnnamedCaptureWithNamedCapture && root.existsPattern(_.green match
      case NodeData.Group(_: GroupKind.NamedCapture | _: GroupKind.PNamedCapture, _) => true
      case _                                                                         => false))

  def analyze(): CaptureTable =
    walk(root)
    assignPendingNames()
    val allIndices = indices.values.toSet
    // .NET's ignored groups make the indices after the unnamed groups defined, though no group captures there.
    val ignored = (next until next + ignoredGroups).toSet
    val count = (allIndices ++ ignored).maxOption.getOrElse(0)
    val defined = if featureSet.numbersNamedCaptureLast then allIndices ++ ignored else (1 to count).toSet
    val groups = indices.toSeq.groupMap(_._2)(_._1)
    new CaptureTable(
      indices.toMap,
      sites.toMap,
      count,
      defined,
      nameIndices.toMap,
      groups,
      hasBranchReset,
      charFlags.toMap
    )

  private def walk(node: SyntaxNode): Unit = node.green match
    case NodeData.Disjunction(_) | NodeData.Sequence(_) | NodeData.Repeat(_, _) | NodeData.Flagged(_, _) |
        NodeData.NamedSequence(_) =>
      node.dataChildren.foreach(walk)
    case NodeData.Group(kind, _) => walkGroup(node, kind, node.child(0))
    case NodeData.Command(kind)  => walkCommand(node, kind)
    case NodeData.Backslash(_: BackslashKind.EscapeBackReference | _: BackslashKind.EscapeCall) =>
      markSite(node)
    case NodeData.Literal(_) | NodeData.ByteLiteral(_) | NodeData.Class(_, _) | NodeData.Dot() |
        NodeData.UnicodeList(_) | NodeData.Expansion(_) |
        NodeData.Backslash(_: BackslashKind.BackslashValue | _: BackslashKind.EscapeClass) if recordsCharFlags =>
      charFlags(node) = context.charFlags
    case NodeData.ExtendedClass(_) =>
      charFlags(node) = context.charFlags
      node.patternChildren.foreach(walk)
    case _ => ()

  private def walkGroup(node: SyntaxNode, kind: GroupKind, child: SyntaxNode): Unit = kind match
    case GroupKind.IndexedCapture if ignoresNextGroup =>
      ignoresNextGroup = false
      if !context.explicitCapture then ignoredGroups += 1
      scoped(walk(child))
    case GroupKind.IndexedCapture =>
      if capturesUnnamed && !context.explicitCapture then
        val index = next
        next += 1
        usedIndices.add(index)
        capture(node, index, child)
      else scoped(walk(child))
    case GroupKind.NamedCapture(_, name) => namedCapture(node, name, child)
    case GroupKind.PNamedCapture(name)   => namedCapture(node, name, child)
    case GroupKind.Balance(_, name, _)   =>
      markSite(node)
      name match
        case Some(name) => namedCapture(node, name, child)
        case None       => scoped(walk(child))
    case GroupKind.ScanSubstring(_, _) =>
      markSite(node)
      scoped(walk(child))
    case _: GroupKind.PositiveLookBehind | _: GroupKind.NegativeLookBehind | _: GroupKind.NonAtomicPositiveLookBehind =>
      lookBehind(walk(child))
    case GroupKind.InlineFlag(diff) =>
      scoped:
        context = context.update(diff)
        walk(child)
    case GroupKind.ResetFlag(flagSet) =>
      scoped:
        context = context.reset(flagSet)
        walk(child)
    case _ => scoped(walk(child))

  private def walkCommand(node: SyntaxNode, kind: CommandKind): Unit = kind match
    case CommandKind.InlineFlag(diff)   => context = context.update(diff)
    case CommandKind.ResetFlag(flagSet) => context = context.reset(flagSet)
    case CommandKind.BranchReset(_)     =>
      val start = next
      var end = next
      hasBranchReset = true
      scoped:
        for node <- node.dataChildren do
          next = start
          walk(node)
          end = math.max(end, next)
      next = end
    case CommandKind.Conditional(test, _, no) =>
      markSite(node)
      val testNodes = test.nodes.size
      test match
        case ConditionalTest.LookAround(Some(kind), _) if featureSet.ignoresGroupAfterLookAroundCondition =>
          // .NET's parser ignores the next unnamed group to skip the parentheses of a conditional expression, and the look-around does not reset it, so it goes on to the next unnamed group, even after the conditional.
          ignoresNextGroup = true
          walkTest(Some(kind), node.child(0))
        case ConditionalTest.LookAround(kind, _)                                       => walkTest(kind, node.child(0))
        case ConditionalTest.CalloutLookAround(_, ConditionalTest.LookAround(kind, _)) => walkTest(kind, node.child(0))
        case _                                                                         => ()
      scoped(walk(node.child(testNodes)))
      if no.isDefined then scoped(walk(node.child(testNodes + 1)))
    case CommandKind.AbsenceExpression(_, _) | CommandKind.AbsenceStopper(_) =>
      for child <- node.dataChildren do scoped(walk(child))
    case CommandKind.Fuzzy(_, _) => walk(node.child(0))
    case _: CommandKind.PBackReference | _: CommandKind.IndexedCall | _: CommandKind.RelativeCall |
        _: CommandKind.NamedCall | _: CommandKind.PNamedCall =>
      markSite(node)
    case _ => ()

  private def walkTest(kind: Option[GroupKind.LookAround], node: SyntaxNode): Unit = kind match
    case Some(_: GroupKind.PositiveLookBehind | _: GroupKind.NegativeLookBehind) => lookBehind(walk(node))
    case _                                                                       => scoped(walk(node))

  private def namedCapture(node: SyntaxNode, name: String, child: SyntaxNode): Unit =
    if featureSet.numbersNamedCaptureLast then
      if CaptureAnalyzer.isNumericName(featureSet, name) then
        val index = name.toIntOption.getOrElse(throw new IRBuildingException("Group number is too large", node.loc))
        usedIndices.add(index)
        capture(node, index, child)
      else
        pendingNames.addOne((node, name))
        if !nameIndices.contains(name) then nameIndices(name) = Vector.empty
        scoped(walk(child))
    else
      // python-regex's group takes the index of the earlier group of its name, or the next index that has no name.
      val earlier = if featureSet.sharesIndexOfName then nameIndices.get(name).flatMap(_.headOption) else None
      val index = earlier.getOrElse:
        if featureSet.sharesIndexOfName then while indexNames.contains(next) do next += 1
        next += 1
        next - 1
      addName(node, name, index)
      capture(node, index, child)

  private def capture(node: SyntaxNode, index: Int, child: SyntaxNode): Unit =
    indices(node) = index
    openedInOrder :+= index
    scoped:
      open += index
      walk(child)

  private def addName(node: SyntaxNode, name: String, index: Int): Unit =
    val indices = nameIndices.getOrElse(name, Vector.empty)
    if featureSet.rejectsMismatchedNameAndIndex then
      if indices.exists(_ != index) && !context.dupNames then
        throw new IRBuildingException("Duplicated group name", node.loc)
      if indexNames.get(index).exists(_ != name) then
        throw new IRBuildingException("Different names for groups of the same number", node.loc)
    indexNames(index) = name
    if !indices.contains(index) then nameIndices(name) = indices :+ index
    namesBefore += name

  private def assignPendingNames(): Unit =
    if pendingNames.isEmpty then return
    var index = next + ignoredGroups
    val assigned = mutable.Map.empty[String, Int]
    for name <- nameIndices.keys do
      while usedIndices.contains(index) do index += 1
      assigned(name) = index
      nameIndices(name) = Vector(index)
      index += 1
    for (node, name) <- pendingNames do indices(node) = assigned(name)

  private def markSite(node: SyntaxNode): Unit =
    sites(node) = ReferenceSite(next - 1, open, namesBefore, lookBehindFrom, openedInOrder)

  private def lookBehind(body: => Unit): Unit =
    val saved = lookBehindFrom
    if lookBehindFrom.isEmpty then lookBehindFrom = Some(next)
    try scoped(body)
    finally lookBehindFrom = saved

  private def scoped(body: => Unit): Unit =
    val savedContext = context
    val savedOpen = open
    try body
    finally
      context = savedContext
      open = savedOpen

private[build] object CaptureAnalyzer:

  def analyze(root: SyntaxNode, context: BuildingContext): CaptureTable =
    new CaptureAnalyzer(root, context).analyze()

  /** Checks whether the name is a number in .NET, where such a name (e.g. `(?<2>...)`) is an index. */
  def isNumericName(featureSet: IRFeatureSet, name: String): Boolean =
    featureSet.readsNumericNameAsIndex && name.nonEmpty && name.forall(_.isDigit)
