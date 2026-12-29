package codes.quine.labs.resyntax.ir
package build

import scala.collection.mutable

import codes.quine.labs.resyntax.ast.AssertKind
import codes.quine.labs.resyntax.ast.BackslashKind
import codes.quine.labs.resyntax.ast.CommandKind
import codes.quine.labs.resyntax.ast.ConditionalTest
import codes.quine.labs.resyntax.ast.GroupKind
import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.SyntaxNode

/** SemanticAnalyzer finds the errors of a whole pattern that the parser cannot find, including the ones in unsupported
  * nodes, and resolves the back-references and the capture tests of conditionals.
  */
private[build] final class SemanticAnalyzer(
    table: CaptureTable,
    resolver: ReferenceResolver,
    lookBehindAnalyzer: LookBehindAnalyzer,
    featureSet: IRFeatureSet
):

  private val backReferences = mutable.Map.empty[SyntaxNode, Seq[Int]]

  /** The indices of the captures that the other references refer to. */
  private val otherReferences = mutable.Set.empty[Int]

  /** The first `\K` in a look-around of the analyzed pattern. */
  private[build] var cutInLookAround: Option[SyntaxNode] = None

  /** Analyzes the pattern, and returns the resolved indices of each back-reference node and each conditional node
    * testing captures.
    */
  def analyze(root: SyntaxNode): Map[SyntaxNode, Seq[Int]] =
    walk(root, inLookAround = false)
    backReferences.toMap

  /** The indices of the captures that the references of the analyzed pattern refer to, in order. */
  private[build] def referredCaptures: Seq[Int] =
    // `0` is the whole pattern.
    (backReferences.values.flatten.toSet ++ otherReferences - 0).toSeq.sorted

  private def walk(node: SyntaxNode, inLookAround: Boolean): Unit =
    node.green match
      case NodeData.Group(kind, _) =>
        val child = node.child(0)
        kind match
          case _: GroupKind.PositiveLookBehind | _: GroupKind.NonAtomicPositiveLookBehind =>
            lookBehindAnalyzer.validateLookBehind(node, child, negative = false)
            walk(child, inLookAround = true)
          case _: GroupKind.NegativeLookBehind =>
            lookBehindAnalyzer.validateLookBehind(node, child, negative = true)
            walk(child, inLookAround = true)
          case _: GroupKind.LookAround | _: GroupKind.NonAtomicPositiveLookAhead =>
            walk(child, inLookAround = true)
          case GroupKind.Balance(_, _, test) =>
            otherReferences ++= resolver.calledName(test, node.loc)
            walk(child, inLookAround)
          case GroupKind.ScanSubstring(_, refs) =>
            for ref <- refs do otherReferences ++= resolver.resolveCall(ref, table.siteOf(node), node.loc)
            walk(child, inLookAround)
          case _ => walk(child, inLookAround)
      case NodeData.Command(kind) =>
        kind match
          case CommandKind.PBackReference(name) =>
            backReferences(node) = resolver.namedBackReference(name, table.siteOf(node), node.loc)
          case CommandKind.IndexedCall(n)  => otherReferences ++= resolver.resolveIndex(n, node.loc)
          case CommandKind.RelativeCall(n) =>
            otherReferences ++= resolver.resolveRelativeReference(n, table.siteOf(node), node.loc)
          case CommandKind.NamedCall(name)  => otherReferences ++= resolver.calledName(name, node.loc)
          case CommandKind.PNamedCall(name) => otherReferences ++= resolver.calledName(name, node.loc)
          case kind: CommandKind.Conditional if SemanticAnalyzer.ignoresConditional(featureSet, kind) => ()
          case CommandKind.Conditional(test, _, _)                                                    =>
            walkTest(node, test)
            for child <- node.dataChildren.drop(test.nodes.size) do walk(child, inLookAround)
          case _ => for child <- node.patternChildren do walk(child, inLookAround)
      case NodeData.Backslash(BackslashKind.EscapeBackReference(_, ref)) =>
        backReferences(node) = resolver.backReference(ref, table.siteOf(node), node.loc)
      case NodeData.Backslash(BackslashKind.EscapeCall(_, ref)) =>
        otherReferences ++= resolver.escapeCall(ref, table.siteOf(node), node.loc)
      case NodeData.Backslash(BackslashKind.Assert(AssertKind.Cut)) =>
        if inLookAround && featureSet.rejectsCutInLookAround then
          throw new IRBuildingException("\\K is not allowed in a look-around", node.loc)
        if inLookAround && cutInLookAround.isEmpty then cutInLookAround = Some(node)
      case _ => for child <- node.patternChildren do walk(child, inLookAround)

  private def walkTest(node: SyntaxNode, test: ConditionalTest): Unit = test match
    case ConditionalTest.Indexed(n) =>
      backReferences(node) =
        if featureSet.validatesIndexedCaptureTest then
          resolver.resolveTest(resolver.resolveIndex(n, node.loc), table.siteOf(node), node.loc)
        // Perl accepts a test of a missing group, which never holds.
        else Seq(n).filter(table.defined.contains)
    case ConditionalTest.Relative(n) =>
      backReferences(node) = resolver.resolveRelativeReference(n, table.siteOf(node), node.loc)
    case ConditionalTest.Named(_, name) =>
      backReferences(node) =
        resolver.resolveTest(resolver.groupName(name, table.siteOf(node), node.loc), table.siteOf(node), node.loc)
    case ConditionalTest.Referenced(_, ref) =>
      backReferences(node) = resolver.backReference(ref, table.siteOf(node), node.loc)
    case ConditionalTest.RRecursion          => testRecursion("R")
    case ConditionalTest.IndexedRecursion(n) =>
      if featureSet.validatesIndexedRecursionTest then otherReferences ++= resolver.resolveIndex(n, node.loc)
      testRecursion(s"R$n")
    case ConditionalTest.NamedRecursion(name) => otherReferences ++= resolver.calledName(name, node.loc)
    case ConditionalTest.LookAround(kind, _)  =>
      val body = node.child(0)
      kind match
        case None                                  => otherReferences ++= table.testedBy(body).getOrElse(Seq.empty)
        case Some(_: GroupKind.PositiveLookBehind) =>
          lookBehindAnalyzer.validateLookBehind(node, body, negative = false)
        case Some(_: GroupKind.NegativeLookBehind) => lookBehindAnalyzer.validateLookBehind(node, body, negative = true)
        case _                                     => ()
      walk(body, inLookAround = true)
    case ConditionalTest.CalloutLookAround(_, test) => walkTest(node, test)
    case _                                          => ()

  /** Adds the groups of the name of a recursion test, which PCRE reads as a capture test. */
  private def testRecursion(name: String): Unit =
    if featureSet.readsRecursionTestAsCaptureTest then otherReferences ++= table.names.getOrElse(name, Seq.empty)

private[build] object SemanticAnalyzer:

  /** Checks whether the dialect ignores the conditional on a group with its test, since its branches are empty (e.g.
    * `(?(1))` in python-regex, even without the group 1).
    */
  def ignoresConditional(featureSet: IRFeatureSet, conditional: CommandKind.Conditional): Boolean =
    featureSet.ignoresEmptyConditional && conditional.test.nodes.isEmpty && isEmpty(conditional)

  /** Checks whether python-regex takes the node as empty when it parses the node. */
  private def isEmpty(node: NodeData): Boolean = node match
    case NodeData.Disjunction(nodes)                                          => nodes.forall(isEmpty)
    case NodeData.Sequence(nodes)                                             => nodes.forall(isEmpty)
    case NodeData.Repeat(node, _)                                             => isEmpty(node)
    case NodeData.Flagged(node, _)                                            => isEmpty(node)
    case NodeData.Group(GroupKind.NonCapture | _: GroupKind.InlineFlag, node) => isEmpty(node)
    case NodeData.Group(
          _: GroupKind.Atomic | _: GroupKind.PositiveLookAhead | _: GroupKind.PositiveLookBehind,
          node
        ) =>
      isEmpty(node)
    case NodeData.Command(kind) => isEmpty(kind)
    case _                      => false

  private def isEmpty(kind: CommandKind): Boolean = kind match
    case _: CommandKind.InlineFlag              => true
    case CommandKind.BranchReset(nodes)         => nodes.forall(isEmpty)
    case CommandKind.Fuzzy(node, _)             => isEmpty(node)
    case CommandKind.Conditional(test, yes, no) => (test.nodes :+ yes).forall(isEmpty) && no.forall(isEmpty)
    case _                                      => false
