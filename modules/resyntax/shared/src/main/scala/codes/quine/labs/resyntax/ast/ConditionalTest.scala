package codes.quine.labs.resyntax.ast

/** ConditionalTest is a conditional test node.
  *
  * {{{
  * ConditionalTest ::=
  *   "(" Int ")"
  *   "(+" Int ")" | "(-" Int ")"
  *   "(" ID ")"
  *   "(" Name ")"
  *   "(" Reference ")"
  *   "(R)"
  *   "(R" Int ")"
  *   "(R&" ID ")"
  *   "(DEFINE)"
  *   "(VERSION" ">"? "=" Int "." Int ")"
  *   "(" Node ")"
  *   "(?C" Callout ")" "(" Node ")"
  * }}}
  */
sealed abstract class ConditionalTest extends Product with Serializable:

  /** The nodes in the test. */
  def nodes: IndexedSeq[NodeData] = this match
    case ConditionalTest.LookAround(_, node)                                       => IndexedSeq(node)
    case ConditionalTest.CalloutLookAround(_, ConditionalTest.LookAround(_, node)) => IndexedSeq(node)
    case _                                                                         => IndexedSeq.empty

object ConditionalTest:

  /** Indexed is an indexed capture test (e.g. `(1)`). */
  final case class Indexed(n: Int) extends ConditionalTest

  /** Relative is a relative indexed capture test (e.g. `(+1)`). */
  final case class Relative(n: Int) extends ConditionalTest

  /** Named is a named capture test (e.g. `(<foo>)`). */
  final case class Named(style: NameStyle, name: String) extends ConditionalTest

  /** Referenced is a capture test by a back-reference other than a name (e.g. `(<1>)` and `(<foo+0>)` in Ruby). */
  final case class Referenced(style: NameStyle, ref: Reference) extends ConditionalTest

  /** RRecursion is a full recursion test (e.g. `(R)`). */
  case object RRecursion extends ConditionalTest

  /** IndexedRecursion is an indexed recursion test (e.g. `(R1)`). */
  final case class IndexedRecursion(n: Int) extends ConditionalTest

  /** NamedRecursion is a named recursion test (e.g. `(R&foo)`). */
  final case class NamedRecursion(name: String) extends ConditionalTest

  /** Define is a `(DEFINE)` group. */
  case object Define extends ConditionalTest

  /** Version is a version comparison test (e.g. `(VERSION>=1.2)`). */
  final case class Version(lt: Boolean, major: Int, minor: Int) extends ConditionalTest

  /** LookAround is a look-around test (e.g. `(foo)`). */
  final case class LookAround(kind: Option[GroupKind.LookAround], node: NodeData) extends ConditionalTest

  object LookAround:

    def apply(kind: GroupKind.LookAround, node: NodeData): LookAround = LookAround(Some(kind), node)

    def apply(node: NodeData): LookAround = LookAround(None, node)

  /** CalloutLookAround is a look-around test following a callout (e.g. `(?C1)(?=foo)` in PCRE). */
  final case class CalloutLookAround(callout: CommandKind, test: LookAround) extends ConditionalTest
