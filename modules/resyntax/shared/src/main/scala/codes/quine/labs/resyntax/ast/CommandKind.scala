package codes.quine.labs.resyntax.ast

/** CommandKind is a kind of command node.
  *
  * {{{
  * CommandKind ::=
  *   "?" FlagSetDiff
  *   "?^" FlagSet
  *   "?P=" ID
  *   "?R"
  *   "?" Int
  *   "?+" Int | "?-" Int
  *   "?&" ID
  *   "?P>" ID
  *   "?{" Code "}"
  *   "??{" Code "}"
  *   "?|" Sequence ("|" Sequence)*
  *   "?" ConditionalTest Node ("|" Node)?
  *   "*" BacktrackControl? (":" Name)?
  *   "*" StartOption ("=" Int)?
  *   "?~|" Sequence "|" Node
  *   "?~|" Sequence
  *   "?~|"
  *   Node "{" FuzzyConstraint "}"
  * }}}
  */
sealed abstract class CommandKind extends Product with Serializable:

  /** The nodes in the command, in the order of the data. */
  def children: IndexedSeq[NodeData] = this match
    case CommandKind.BranchReset(nodes)             => nodes
    case CommandKind.Conditional(test, yes, no)     => (test.nodes :+ yes) ++ no
    case CommandKind.AbsenceExpression(absent, exp) => IndexedSeq(absent, exp)
    case CommandKind.AbsenceStopper(absent)         => IndexedSeq(absent)
    case CommandKind.Fuzzy(node, _)                 => IndexedSeq(node)
    case _                                          => IndexedSeq.empty

object CommandKind:

  /** InlineFlag is an inline flag command (e.g. `(?im-x)`). */
  final case class InlineFlag(diff: FlagSetDiff) extends CommandKind

  /** ResetFlag is a reset flag command (e.g. `(?^i)`). */
  final case class ResetFlag(flagSet: FlagSet) extends CommandKind

  /** PBackReference is a named back-reference (e.g. `(?P=foo)`). */
  final case class PBackReference(name: String) extends CommandKind

  /** RCall is a call command to whole regular expression (e.g. `(?R)`). */
  case object RCall extends CommandKind

  /** IndexedCall is a call command to indexed group (e.g. `(?1)`). */
  final case class IndexedCall(index: Int) extends CommandKind

  /** RelativeCall is a call command to relative group (e.g. `(?+1)` or `(?-1)`). */
  final case class RelativeCall(offset: Int) extends CommandKind

  /** NamedCall is a call command to named group (e.g. `(?&foo)`). */
  final case class NamedCall(name: String) extends CommandKind

  /** PNamedCall is an alternative form of a call command to named group (e.g. `(?P>foo)`). */
  final case class PNamedCall(name: String) extends CommandKind

  /** InlineCode is an inline code command (e.g. `(?{ code })`). */
  final case class InlineCode(code: String) extends CommandKind

  /** EmbedCode is an inline embed code command (e.g. `(??{ code })`). */
  final case class EmbedCode(code: String) extends CommandKind

  /** Callout is a callout command without arguments (e.g. `(?C)`). */
  case object Callout extends CommandKind

  /** CalloutInt is a callout command with an integer value (e.g. `(?C1)`). */
  final case class CalloutInt(value: Int) extends CommandKind

  /** CalloutString is a callout command with string value (e.g. `(?C{foo})`). */
  final case class CalloutString(delimStart: Char, delimEnd: Char, value: String) extends CommandKind

  /** BranchReset is a branch reset group (e.g. `(?|...)`). */
  final case class BranchReset(nodes: IndexedSeq[NodeData]) extends CommandKind

  object BranchReset:

    def apply(nodes: NodeData*)(using DummyImplicit): BranchReset = BranchReset(nodes.toIndexedSeq)

  /** Conditional is a conditional group (e.g. `(?(x)...|...)`). */
  final case class Conditional(test: ConditionalTest, yes: NodeData, no: Option[NodeData]) extends CommandKind

  object Conditional:

    def apply(test: ConditionalTest, yes: NodeData): Conditional = Conditional(test, yes, None)

    def apply(test: ConditionalTest, yes: NodeData, no: NodeData): Conditional = Conditional(test, yes, Some(no))

  /** BacktrackControl is a backtrack control command (e.g. `(*COMMIT)`). */
  final case class BacktrackControl(kind: Option[BacktrackControlKind], name: Option[String]) extends CommandKind

  /** AbsenceExpression is an absence expression (e.g. `(?~|foo|bar)`). */
  final case class AbsenceExpression(absent: NodeData, exp: NodeData) extends CommandKind

  /** AbsenceStopper is an absence stopper (e.g. `(?~|foo)`). */
  final case class AbsenceStopper(absent: NodeData) extends CommandKind

  /** AbsenceRangeClear is a range clear of absence stoppers (e.g. `(?~|)`). */
  case object AbsenceRangeClear extends CommandKind

  /** StartOption is an option setting at the start of a pattern (e.g. `(*UTF)` or `(*LIMIT_MATCH=10)`). */
  final case class StartOption(name: String, value: Option[Int]) extends CommandKind

  /** Fuzzy is python-regex's fuzzy constraint on a node, with the text of the constraint (e.g. `e<=1` of `a{e<=1}`). */
  final case class Fuzzy(node: NodeData, constraint: String) extends CommandKind
