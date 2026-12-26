package codes.quine.labs.resyntax.ir
package build

import scala.collection.mutable

import codes.quine.labs.resyntax.ast.AssertKind
import codes.quine.labs.resyntax.ast.BackslashKind
import codes.quine.labs.resyntax.ast.BacktrackControlKind
import codes.quine.labs.resyntax.ast.BacktrackStrategy
import codes.quine.labs.resyntax.ast.CommandKind
import codes.quine.labs.resyntax.ast.ConditionalTest
import codes.quine.labs.resyntax.ast.EscapeClassKind
import codes.quine.labs.resyntax.ast.GroupKind
import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.Quantifier
import codes.quine.labs.resyntax.ast.Reference
import codes.quine.labs.resyntax.ast.SyntaxNode
import codes.quine.labs.resyntax.charset.FullCaseFolding
import codes.quine.labs.resyntax.charset.UTF16Encoding
import codes.quine.labs.resyntax.charset.UTF8Encoding
import codes.quine.labs.resyntax.ir.build.LookBehindAnalyzer.*

/** LookBehindAnalyzer computes the widths of a look-behind body, which decide whether the dialect accepts it and how
  * the engine matches it.
  */
private[build] final class LookBehindAnalyzer(
    table: CaptureTable,
    resolver: ReferenceResolver,
    featureSet: IRFeatureSet,
    chars: IRCharResolver,
    /** The width of a literal, an escape or a class in the engine's units, which differs from one for Perl's and Ruby's
      * multi-character case folding (e.g. `ß` up to two); Ruby's bytes of a character by escapes (e.g. `\xC3\xA9`) come
      * together.
      */
    charWidth: Seq[IRBuilder.Atom] => Width,
    /** The widths of the alternatives that Ruby makes of a class matching the foldings of its characters (e.g. `[ßx]`
      * is `[ßẞx]|ss|ss`), which are top-level alternatives as the body.
      */
    rubyClassWidths: SyntaxNode => Option[Seq[Int]]
):

  /** The widths of the groups of each index that do not depend on the visited groups. */
  private val groupWidths = mutable.HashMap.empty[Int, Seq[Option[Width]]]

  /** The number of the references to a visited group so far, which make a width depend on the visited groups. */
  private var recursions = 0

  /** Validates that the dialect accepts the look-behind, or throws [[IRBuildingException]]. */
  def validateLookBehind(lookBehind: SyntaxNode, body: SyntaxNode, negative: Boolean): Unit =
    featureSet.lookBehindRule match
      case IRLookBehindRule.Unrestricted => ()
      case IRLookBehindRule.Java         =>
        if !studyJava(List(body), JavaInfo.Initial).maxValid then
          fail("Look-behind group does not have an obvious maximum length", lookBehind)
      case IRLookBehindRule.PCRE =>
        val branches = body.data match
          case NodeData.Disjunction(_) => body.dataChildren
          case _                       => Seq(body)
        val widths = branches.flatMap(width(_, Set.empty))
        for w <- widths do
          if w.max == Inf then fail("Look-behind is not limited", lookBehind)
          if w.max > 65535 then fail("Look-behind is too long", lookBehind)
        // A branch of a varying length limits the other branches too (e.g. `(?<=a{300}|b?)`).
        if widths.exists(w => w.min != w.max) && widths.exists(_.max > 255) then
          fail("Look-behind branch is too long", lookBehind)
      case IRLookBehindRule.Perl =>
        for w <- width(body, Set.empty) do if w.max > 255 then fail("Look-behind longer than 255", lookBehind)
      case IRLookBehindRule.Python =>
        for w <- width(body, Set.empty) do
          if w.min != w.max || w.max == Inf then fail("Look-behind requires fixed-width pattern", lookBehind)
      case IRLookBehindRule.Ruby =>
        if !isValidRubyLookBehind(body, negative) then fail("Invalid pattern in look-behind", lookBehind)
      case IRLookBehindRule.ICU =>
        if icuMaxLength(body) >= ICUMaxLength then
          fail("Look-behind does not have a bounded maximum length", lookBehind)
      case IRLookBehindRule.BoostRegex =>
        val fixed = width(body, Set.empty).exists(w => w.min == w.max && w.max != Inf)
        if isBoostRegexForbidden(body) || !fixed then fail("Look-behind requires fixed-length pattern", lookBehind)

  /** Determines how the engine matches the body of a valid look-behind.
    *
    * A length above `Int.MaxValue`, which no input reaches, is `Int.MaxValue`.
    */
  def determineLookBehindMatch(body: SyntaxNode): IRLookBehindMatch =
    def knownWidth(node: SyntaxNode): Width = width(node, Set.empty).getOrElse(sys.error("unreachable"))

    def toStartRange(w: Width): IRLookBehindStartRange = IRLookBehindStartRange(toLength(w.min), toLength(w.max))

    def startRange(node: SyntaxNode): IRLookBehindStartRange = toStartRange(knownWidth(node))

    featureSet.lookBehindRule match
      case IRLookBehindRule.Unrestricted => IRLookBehindMatch.Backward
      case IRLookBehindRule.Java         => IRLookBehindMatch.Forward(Seq(startRange(body)))
      // PCRE matches each alternative of the body from its own lengths.
      case IRLookBehindRule.PCRE =>
        val widths = body.data match
          case NodeData.Disjunction(_) => body.dataChildren.map(knownWidth)
          case _                       => Seq(knownWidth(body))
        // If the length of an alternative varies, all of them share the minimum (e.g. the starts of `ab` in
        // `(?<=ab|c?)` are from 2 characters before to 0).
        val isFixed = widths.forall(w => w.min == w.max)
        val min = widths.map(_.min).min
        val starts = if isFixed then widths else widths.map(_.copy(min = min))
        IRLookBehindMatch.Forward(starts.map(toStartRange), widths.exists(_.mayBeShorter))
      // Perl tries the starts from the minimum length to `(*ACCEPT)` too.
      case IRLookBehindRule.Perl =>
        val starts = startRange(body)
        val min = perlAcceptMin(body).fold(starts.min)(n => starts.min.min(toLength(n)))
        IRLookBehindMatch.Forward(Seq(starts.copy(min = min)))
      case IRLookBehindRule.Python | IRLookBehindRule.ICU | IRLookBehindRule.BoostRegex =>
        IRLookBehindMatch.Forward(Seq(startRange(body)))
      // Each top-level alternative of Ruby's look-behind has a fixed width, so matching it backward is the same.
      case IRLookBehindRule.Ruby => IRLookBehindMatch.Backward

  /** Returns the characters of a literal node, where a character written in a source read by its bytes is its bytes
    * (e.g. the two bytes of `é`).
    */
  private def atoms(node: SyntaxNode): Seq[IRBuilder.Atom] =
    chars
      .atomsOf(node.data)
      .flatMap: atom =>
        chars.sourceBytes(atom) match
          case Some(bytes) => bytes.map(b => IRBuilder.Atom(atom, node, Some(b)))
          case None        => Seq(IRBuilder.Atom(atom, node))

  /** Returns the width of the node for the dialects other than .NET, JavaScript, python-regex and Ruby, or `None` if
    * Boost.Regex rejects the node in a look-behind.
    */
  private def width(node: SyntaxNode, visiting: Set[Int]): Option[Width] =
    node.data match
      case NodeData.Disjunction(_) => widthOfAlternatives(node.dataChildren, visiting)
      // PCRE's length of a branch ends at `(*ACCEPT)` or `(*FAIL)` (e.g. `(?<=a(*ACCEPT)b)` is one).
      case NodeData.Sequence(_) | NodeData.Flagged(_, _) | NodeData.NamedSequence(_) =>
        val nodes =
          if featureSet.lookBehindRule == IRLookBehindRule.PCRE then node.dataChildren.takeWhile(!isAcceptOrFail(_))
          else node.dataChildren
        widthOfSequence(nodes.map(width(_, visiting)))
      // A quantifier repeats the last character of literal characters (e.g. `\u{42}` of `\u{41 42}*`).
      case NodeData.Repeat(_, _) if chars.literalRepeat(node).isDefined =>
        chars
          .literalRepeat(node)
          .flatMap: (literal, repeats) =>
            val widths = atoms(literal).map(atom => charWidth(Seq(atom)))
            val last = repeats.foldLeft(widths.last):
              case (width, (_, quantifier)) => repeatWidth(width, quantifier, zeroWidthIsBounded = true)
            widthOfSequence(widths.init.map(Some(_)) :+ Some(last))
      case NodeData.Repeat(child, quantifier) =>
        // PCRE takes an unbounded repeat as unbounded even with a zero-width node (e.g. `(?<=(?:)*)`), except a look-ahead.
        val zeroWidthIsBounded = featureSet.lookBehindRule != IRLookBehindRule.PCRE || (child match
          case NodeData.Group(_: GroupKind.PositiveLookAhead | _: GroupKind.NegativeLookAhead, _) => true
          case _                                                                                  => false)
        width(node.child(0), visiting).map(repeatWidth(_, quantifier, zeroWidthIsBounded))
      case NodeData.Group(kind, _) =>
        kind match
          case _: GroupKind.LookAround | _: GroupKind.NonAtomicPositiveLookAhead |
              _: GroupKind.NonAtomicPositiveLookBehind =>
            Some(Width(0, 0))
          case _ => width(node.child(0), visiting)
      case NodeData.Command(kind) =>
        kind match
          case _: CommandKind.InlineFlag | _: CommandKind.ResetFlag | _: CommandKind.StartOption | CommandKind.Callout |
              _: CommandKind.CalloutInt | _: CommandKind.CalloutString | _: CommandKind.BacktrackControl |
              _: CommandKind.InlineCode =>
            Some(Width(0, 0))
          // Perl takes the pattern of `(??{...})` as unbounded (e.g. `(?<=(??{"a"}))` is too long in Perl).
          case _: CommandKind.EmbedCode         => Some(Width(0, Inf))
          case CommandKind.BranchReset(_)       => widthOfAlternatives(node.dataChildren, visiting)
          case CommandKind.PBackReference(name) =>
            backReferenceWidth(node, Reference.NamedReference(name), visiting)
          // Boost.Regex rejects `(DEFINE)` in a look-behind.
          case CommandKind.Conditional(ConditionalTest.Define, _, _) =>
            Option.when(featureSet.lookBehindRule != IRLookBehindRule.BoostRegex)(Width(0, 0))
          case CommandKind.Conditional(test, _, no) =>
            widthOfAlternatives(node.dataChildren.drop(test.nodes.size), visiting).map: w =>
              if no.isDefined then w
              // PCRE does not count the omitted branch (e.g. the width of `(?(1)a{300})` is 300).
              else if featureSet.lookBehindRule == IRLookBehindRule.PCRE then
                w.copy(mayBeShorter = w.mayBeShorter || w.min > 0)
              else w.copy(min = 0)
          case CommandKind.RCall            => Some(Width(0, Inf))
          case CommandKind.IndexedCall(0)   => Some(Width(0, Inf))
          case CommandKind.IndexedCall(n)   => callWidth(node, Reference.IndexedReference(n), visiting)
          case CommandKind.RelativeCall(n)  => callWidth(node, Reference.RelativeReference(n), visiting)
          case CommandKind.NamedCall(name)  => callWidth(node, Reference.NamedReference(name), visiting)
          case CommandKind.PNamedCall(name) => callWidth(node, Reference.NamedReference(name), visiting)
          // Only Ruby has absence operators, and only python-regex has fuzzy constraints.
          // $COVERAGE-OFF$
          case _ => sys.error("unreachable")
          // $COVERAGE-ON$
      case NodeData.Caret() | NodeData.Dollar() => Some(Width(0, 0))
      case NodeData.Class(_, _)                 => Some(charWidth(Seq(IRBuilder.Atom(node.data, node))))
      case NodeData.ExtendedClass(_)            => Some(Width(1, 1))
      case NodeData.Literal(_) | NodeData.ByteLiteral(_) | NodeData.UnicodeList(_) | NodeData.Expansion(_) =>
        widthOfSequence(atoms(node).map(atom => Some(charWidth(Seq(atom)))))
      // ICU's `.` with `s` reads `\r\n` as one character.
      case NodeData.Dot() =>
        val crlf = featureSet.dotAllMatchesCRLF && table.charFlagsOf(node).exists(_.dotAll)
        Some(Width(1, if crlf then 2 else 1))
      case NodeData.Backslash(kind) =>
        kind match
          case BackslashKind.EscapeClass(EscapeClassKind.GeneralNewline)  => Some(Width(1, 2))
          case BackslashKind.EscapeClass(EscapeClassKind.GraphemeCluster) => Some(Width(1, Inf))
          case _: BackslashKind.BackslashValue                            =>
            widthOfSequence(atoms(node).map(atom => Some(charWidth(Seq(atom)))))
          case _: BackslashKind.EscapeClass                               => Some(Width(1, 1))
          case BackslashKind.EscapeBackReference(_, ref)                  => backReferenceWidth(node, ref, visiting)
          case BackslashKind.EscapeCall(_, Reference.IndexedReference(0)) => Some(Width(0, Inf))
          case BackslashKind.EscapeCall(_, ref)                           => callWidth(node, ref, visiting)
          case _: BackslashKind.Assert                                    => Some(Width(0, 0))

  private def widthOfSequence(widths: Seq[Option[Width]]): Option[Width] =
    widths.foldLeft(Option(Width(0, 0))): (acc, w) =>
      for w1 <- acc; w2 <- w
      yield Width(add(w1.min, w2.min), add(w1.max, w2.max), w1.mayBeShorter || w2.mayBeShorter)

  /** Returns the width of a repeat of a node of the width, where `zeroWidthIsBounded` tells whether an unbounded repeat
    * of a zero-width node is bounded.
    */
  private def repeatWidth(w: Width, quantifier: Quantifier, zeroWidthIsBounded: Boolean): Width =
    val (min, max) = bounds(quantifier)
    val maxWidth =
      if w.max != 0 then mul(w.max, max)
      else if max == Inf && !zeroWidthIsBounded then Inf
      else 0
    Width(mul(w.min, min), maxWidth, w.mayBeShorter && min > 0)

  private def isAcceptOrFail(node: SyntaxNode): Boolean = node.data match
    case NodeData.Command(CommandKind.BacktrackControl(Some(kind), _)) =>
      kind == BacktrackControlKind.Accept || kind == BacktrackControlKind.Fail || kind == BacktrackControlKind.F
    case _ => false

  /** Returns the minimum length of the paths to `(*ACCEPT)` in the node, which ends a Perl look-behind there. */
  private def perlAcceptMin(node: SyntaxNode): Option[Long] = node.data match
    case NodeData.Command(CommandKind.BacktrackControl(Some(BacktrackControlKind.Accept), _)) => Some(0)
    case NodeData.Sequence(_)                                                                 =>
      val nodes = node.dataChildren
      val prefixes = nodes.scanLeft(0L)((acc, node) => add(acc, width(node, Set.empty).fold(0L)(_.min)))
      nodes.zip(prefixes).flatMap((node, prefix) => perlAcceptMin(node).map(add(prefix, _))).minOption
    case NodeData.Disjunction(_) => node.dataChildren.flatMap(perlAcceptMin).minOption
    // `(*ACCEPT)` ends only an atomic group or a possessive repetition in Perl.
    case NodeData.Repeat(_, quantifier) if quantifier.strategy == BacktrackStrategy.Possessive => None
    case NodeData.Repeat(_, quantifier) if bounds(quantifier)._2 > 0      => perlAcceptMin(node.child(0))
    case NodeData.Group(_: GroupKind.LookAround | _: GroupKind.Atomic, _) => None
    case NodeData.Group(_, _)                                             => perlAcceptMin(node.child(0))
    case NodeData.Command(CommandKind.BranchReset(_))          => node.dataChildren.flatMap(perlAcceptMin).minOption
    case NodeData.Command(CommandKind.Conditional(test, _, _)) =>
      node.dataChildren.drop(test.nodes.size).flatMap(perlAcceptMin).minOption
    case _ => None

  private def widthOfAlternatives(nodes: Seq[SyntaxNode], visiting: Set[Int]): Option[Width] =
    val widths = nodes.map(width(_, visiting))
    if widths.exists(_.isEmpty) then None
    else Some(widths.flatten.reduceOption(union).getOrElse(Width(0, 0)))

  /** Returns the width of a back-reference, which is the width of the referred groups in PCRE and Python, and unbounded
    * in Perl.
    */
  private def backReferenceWidth(node: SyntaxNode, ref: Reference, visiting: Set[Int]): Option[Width] =
    if featureSet.lookBehindRule == IRLookBehindRule.Perl then return Some(Width(0, Inf))
    val site = table.siteOf(node)
    val indices = resolver.backReference(ref, site, node.loc)
    // A reference to a group enclosing it, to more than one group, or in a pattern with a branch reset is unbounded in PCRE (e.g. `(a(?<=\1))` and `(a)(?<=\1)(?|b)`).
    if table.hasBranchReset || indices.isEmpty || indices.size > 1 || indices.exists(site.open.contains)
    then Some(Width(0, Inf))
    else groupWidth(indices, visiting)

  /** Returns the width of a call, which is the width of the called groups, or unbounded for a recursion. */
  private def callWidth(node: SyntaxNode, ref: Reference.BaseReference, visiting: Set[Int]): Option[Width] =
    val site = table.siteOf(node)
    val indices = resolver.resolveCall(ref, site, node.loc)
    if indices.exists(site.open.contains) then Some(Width(0, Inf)) else groupWidth(indices, visiting)

  private def groupWidth(indices: Seq[Int], visiting: Set[Int]): Option[Width] =
    if indices.exists(visiting.contains) then
      recursions += 1
      return Some(Width(0, Inf))
    val widths = indices.flatMap(groupWidthsOf(_, visiting))
    if widths.isEmpty || widths.exists(_.isEmpty) then None else Some(widths.flatten.reduce(union))

  /** Returns the widths of the groups of the index, which are memoized unless they depend on the visited groups. */
  private def groupWidthsOf(index: Int, visiting: Set[Int]): Seq[Option[Width]] =
    groupWidths.get(index) match
      case Some(widths) => widths
      case None         =>
        val before = recursions
        val widths = table.groups(index).map(group => width(group.child(0), visiting + index))
        if recursions == before then groupWidths(index) = widths
        widths

  /** Returns the maximum length of the node in UTF-16 units as ICU's `maxMatchLength` of `regexcmp.cpp` counts it, or
    * [[Inf]].
    *
    * A class, an escape class and `.` count two units, a back-reference, `\X` and an unbounded repeat are unbounded, a
    * look-ahead counts as a consuming group, and a look-behind counts nothing.
    */
  private def icuMaxLength(node: SyntaxNode): Long = node.data match
    case NodeData.Disjunction(_)        => node.dataChildren.map(icuMaxLength).max
    case NodeData.Sequence(_)           => icuSequenceMaxLength(node.dataChildren)
    case NodeData.Repeat(_, quantifier) =>
      val (_, max) = bounds(quantifier)
      if max == Inf then Inf else mul(icuMaxLength(node.child(0)), max)
    case NodeData.Group(_: GroupKind.PositiveLookBehind | _: GroupKind.NegativeLookBehind, _) => 0
    case NodeData.Group(_, _)                                => icuMaxLength(node.child(0))
    case NodeData.Literal(_)                                 => icuLiteralMaxLength(Seq(node))
    case NodeData.Dot() | NodeData.Class(_, _)               => 2
    case NodeData.Backslash(_: BackslashKind.BackslashValue) => icuLiteralMaxLength(Seq(node))
    case NodeData.Backslash(BackslashKind.EscapeClass(EscapeClassKind.GraphemeCluster)) => Inf
    case NodeData.Backslash(_: BackslashKind.EscapeClass)                               => 2
    case NodeData.Backslash(_: BackslashKind.EscapeBackReference)                       => Inf
    case _                                                                              => 0

  /** Returns the maximum length of the nodes in a row for ICU, where the literals in a row are a string. */
  private def icuSequenceMaxLength(nodes: Seq[SyntaxNode]): Long =
    var length = 0L
    var rest = nodes
    while rest.nonEmpty do
      val (literals, others) = rest.span(node => icuLiteralValue(node.data).isDefined)
      if literals.nonEmpty then length = add(length, icuLiteralMaxLength(literals))
      if others.nonEmpty then length = add(length, icuMaxLength(others.head))
      rest = others.drop(1)
    length

  /** Returns the maximum length of a string of ICU's literals, which counts its UTF-16 units, or under `i` the units of
    * its full case folding and at least two (e.g. `(?i)a` is two, `(?i)ab` is two, and `(?i)ß` is two by `ss`).
    */
  private def icuLiteralMaxLength(nodes: Seq[SyntaxNode]): Long =
    val values = nodes.flatMap(node => icuLiteralValue(node.data))
    def units(values: Seq[Int]): Long = values.map(UTF16Encoding.encode(_).length.toLong).sum

    nodes.headOption.flatMap(table.charFlagsOf) match
      case Some(flags) if flags.ignoreCase =>
        val folded = units(values.flatMap(FullCaseFolding(_).iterator))
        if values.size == 1 then folded.max(2) else folded
      case _ => units(values)

  /** Returns the value of the node if it is a literal, which makes a string with the literals next to it in ICU. */
  private def icuLiteralValue(node: NodeData): Option[Int] = node match
    case NodeData.Literal(value)                                 => Some(value)
    case NodeData.Backslash(value: BackslashKind.BackslashValue) => Some(value.value)
    case _                                                       => None

  /** Checks whether Boost.Regex's look-behind has a node that `calculate_backstep` rejects: a back-reference, or a
    * repeat of other than a character or of a varying count (e.g. `(?:ab){2}` and `a{1,2}`).
    *
    * A look-around inside is not checked, which has its own rule.
    */
  private def isBoostRegexForbidden(node: SyntaxNode): Boolean = node.data match
    case NodeData.Group(_: GroupKind.LookAround, _)               => false
    case NodeData.Backslash(_: BackslashKind.EscapeBackReference) => true
    case NodeData.Repeat(child, quantifier)                       =>
      val (min, max) = bounds(quantifier)
      min != max || !isBoostRegexCharacter(child)
    case _ => node.patternChildren.exists(isBoostRegexForbidden)

  /** Checks whether the node matches one character, which Boost.Regex's look-behind can repeat. */
  private def isBoostRegexCharacter(node: NodeData): Boolean = node match
    case NodeData.Literal(_) | NodeData.Dot() | NodeData.Class(_, _) => true
    case NodeData.Backslash(_: BackslashKind.BackslashValue)         => true
    case NodeData.Backslash(BackslashKind.EscapeClass(kind))         =>
      kind != EscapeClassKind.GeneralNewline && kind != EscapeClassKind.GraphemeCluster
    case _ => false

  /** Checks Onigmo's restriction: each top-level alternative has a fixed length, and some nodes are forbidden. */
  private def isValidRubyLookBehind(body: SyntaxNode, negative: Boolean): Boolean =
    if body.existsPattern(rubyForbidden(_, negative)) then return false
    val node = rubyUnwrap(body)
    node.data match
      case NodeData.Disjunction(_) => node.dataChildren.forall(rubyWidth(_) != RubyWidth.Variable)
      case _                       => rubyWidth(body) != RubyWidth.Variable || rubyClassWidths(node).isDefined

  private def rubyUnwrap(node: SyntaxNode): SyntaxNode = node.data match
    case NodeData.Group(GroupKind.NonCapture, _)                                    => rubyUnwrap(node.child(0))
    case NodeData.Group(GroupKind.IndexedCapture, _) if table.indexOf(node).isEmpty => rubyUnwrap(node.child(0))
    case _                                                                          => node

  private def rubyForbidden(node: SyntaxNode, negative: Boolean): Boolean = node.data match
    case NodeData.Group(
          _: GroupKind.PositiveLookAhead | _: GroupKind.NegativeLookAhead | _: GroupKind.Atomic | GroupKind.Absence,
          _
        ) =>
      true
    case NodeData.Group(_, _)                                     => negative && table.indexOf(node).isDefined
    case NodeData.Command(_: CommandKind.Conditional)             => true
    case NodeData.Command(_: CommandKind.AbsenceExpression)       => true
    case NodeData.Command(_: CommandKind.AbsenceStopper)          => true
    case NodeData.Command(CommandKind.AbsenceRangeClear)          => true
    case NodeData.Backslash(_: BackslashKind.EscapeBackReference) => true
    case NodeData.Backslash(BackslashKind.Assert(AssertKind.LowerEnd | AssertKind.UpperEnd)) => true
    case NodeData.Backslash(
          BackslashKind.EscapeClass(EscapeClassKind.GeneralNewline | EscapeClassKind.GraphemeCluster)
        ) =>
      true
    case NodeData.Repeat(_, quantifier) => quantifier.strategy == BacktrackStrategy.Possessive
    case _                              => false

  private def rubyWidth(node: SyntaxNode): RubyWidth = node.data match
    case NodeData.Disjunction(_) =>
      val widths = node.dataChildren.map(rubyWidth)
      if widths.contains(RubyWidth.Variable) then RubyWidth.Variable
      else if widths.contains(RubyWidth.Unknown) then RubyWidth.Unknown
      else if widths.distinct.size == 1 then widths.head
      else RubyWidth.Variable
    case NodeData.Sequence(_) => rubySum(rubyChars(node.dataChildren))
    // A quantifier repeats the last character of literal characters (e.g. `\u{42}` of `\u{41 42}*`).
    case NodeData.Repeat(_, quantifier) =>
      chars.literalRepeat(node) match
        case Some((literal, repeats)) =>
          val widths = atoms(literal).map(atom => rubyCharWidth(Seq(atom)))
          val last = repeats.foldLeft(widths.last):
            case (width, (_, quantifier)) => rubyRepeat(width, quantifier)
          rubySum(widths.init :+ last)
        case None => rubyRepeat(rubyWidth(node.child(0)), quantifier)
    case NodeData.Group(_: GroupKind.PositiveLookBehind | _: GroupKind.NegativeLookBehind, _) => RubyWidth.Fixed(0)
    // The other groups and commands are forbidden in a look-behind (see `rubyForbidden`).
    case NodeData.Group(_, _)                            => rubyWidth(node.child(0))
    case NodeData.Command(_)                             => RubyWidth.Fixed(0)
    case NodeData.Caret() | NodeData.Dollar()            => RubyWidth.Fixed(0)
    case NodeData.Backslash(_: BackslashKind.Assert)     => RubyWidth.Fixed(0)
    case NodeData.Backslash(_: BackslashKind.EscapeCall) => RubyWidth.Unknown
    case NodeData.Class(_, _)                            => rubyCharWidth(Seq(IRBuilder.Atom(node.data, node)))
    case NodeData.Literal(_) | NodeData.UnicodeList(_) | NodeData.Backslash(_: BackslashKind.BackslashValue) =>
      rubySum(rubyChars(Seq(node)))
    case NodeData.Backslash(_: BackslashKind.EscapeClass) =>
      if rubyClassWidths(node).isDefined then RubyWidth.Variable else RubyWidth.Fixed(1)
    case _ => RubyWidth.Fixed(1)

  private def rubyRepeat(width: RubyWidth, quantifier: Quantifier): RubyWidth =
    bounds(quantifier) match
      case (min, max) if min == max =>
        width match
          case RubyWidth.Fixed(n) => RubyWidth.Fixed(n * min)
          case w                  => w
      case _ => RubyWidth.Variable

  private def rubySum(widths: Seq[RubyWidth]): RubyWidth =
    widths.foldLeft[RubyWidth](RubyWidth.Fixed(0)):
      case (RubyWidth.Fixed(l), RubyWidth.Fixed(r))          => RubyWidth.Fixed(l + r)
      case (RubyWidth.Variable, _) | (_, RubyWidth.Variable) => RubyWidth.Variable
      case _                                                 => RubyWidth.Unknown

  private def rubyCharWidth(atoms: Seq[IRBuilder.Atom]): RubyWidth =
    val w = charWidth(atoms)
    if w.min == w.max then RubyWidth.Fixed(w.min) else RubyWidth.Variable

  /** Returns the widths of the nodes, where the escapes of the bytes of a character are together (e.g. `\xC3\xA9`). */
  private def rubyChars(nodes: Seq[SyntaxNode]): Seq[RubyWidth] =
    val items = nodes
      .flatMap: node =>
        if chars.isLiteral(node.data) then atoms(node) else Seq(node)
      .toIndexedSeq
    def byte(item: IRBuilder.Atom | SyntaxNode): Option[Int] = item match
      case atom: IRBuilder.Atom => chars.rubyByteOf(atom.data)
      case _                    => None

    val out = Seq.newBuilder[RubyWidth]
    var i = 0
    while i < items.length do
      val n = byte(items(i)).map(UTF8Encoding.sequenceLength).filter(_ >= 2).getOrElse(1)
      if n >= 2 && i + n <= items.length && items
          .slice(i + 1, i + n)
          .forall(byte(_).exists(UTF8Encoding.isContinuation))
      then
        out += rubyCharWidth(items.slice(i, i + n).collect { case atom: IRBuilder.Atom => atom })
        i += n
      else
        out += (items(i) match
          case atom: IRBuilder.Atom => rubyCharWidth(Seq(atom))
          case node: SyntaxNode     => rubyWidth(node))
        i += 1
    out.result()

  /** Studies a node chain as `java.util.regex.Pattern`'s `TreeInfo` for the maximum length, where an alternation
    * studies its continuation from scratch, and the length overflows as `int`.
    */
  private def studyJava(chain: List[SyntaxNode], info: JavaInfo): JavaInfo = chain match
    case Nil          => info
    case node :: rest =>
      node.data match
        case NodeData.Sequence(_)                         => studyJava(node.dataChildren.toList ++ rest, info)
        case NodeData.Disjunction(_)                      => studyJavaBranch(node.dataChildren.map(Some(_)), rest, info)
        case NodeData.Group(kind, _) if isJavaGroup(kind) => studyJava(node.child(0) :: rest, info)
        case NodeData.Group(GroupKind.Atomic(_), _)       => studyJava(rest, studyJava(List(node.child(0)), info))
        case NodeData.Group(_, _)                         => studyJava(rest, info)
        case NodeData.Repeat(_, quantifier)               => studyJavaRepeat(node.child(0), quantifier, rest, info)
        case NodeData.Backslash(_: BackslashKind.EscapeBackReference) => studyJava(rest, info.copy(maxValid = false))
        case NodeData.Backslash(BackslashKind.EscapeClass(EscapeClassKind.GeneralNewline)) =>
          studyJava(rest, info.copy(maxLength = info.maxLength + 2))
        case NodeData.Backslash(BackslashKind.EscapeClass(EscapeClassKind.GraphemeCluster)) =>
          studyJava(rest, info.copy(deterministic = false))
        case _ if isJavaCharProperty(node.data) => studyJava(rest, info.copy(maxLength = info.maxLength + 1))
        case _                                  => studyJava(rest, info)

  private def studyJavaBranch(nodes: Seq[Option[SyntaxNode]], rest: List[SyntaxNode], info: JavaInfo): JavaInfo =
    val alternatives = nodes.map(_.fold(JavaInfo.Initial)(node => studyJava(List(node), JavaInfo.Initial)))
    val maxLength = info.maxLength + alternatives.map(_.maxLength).max
    val maxValid = info.maxValid && alternatives.forall(_.maxValid)
    val after = studyJava(rest, JavaInfo.Initial)
    JavaInfo(after.maxLength + maxLength, after.maxValid && maxValid, deterministic = false)

  private def studyJavaRepeat(
      child: SyntaxNode,
      quantifier: Quantifier,
      rest: List[SyntaxNode],
      info: JavaInfo
  ): JavaInfo =
    val isGroup = child.data match
      case NodeData.Group(kind, _) => isJavaGroup(kind)
      case _                       => false
    val possessive = quantifier.strategy == BacktrackStrategy.Possessive
    quantifier match
      case Quantifier.Question(_) if isGroup && !possessive => studyJavaBranch(Seq(Some(child), None), rest, info)
      case Quantifier.Question(_)                           =>
        studyJava(rest, studyJava(List(child), info).copy(deterministic = false))
      case Quantifier.Star(BacktrackStrategy.Greedy) | Quantifier.Plus(BacktrackStrategy.Greedy)
          if isJavaCharProperty(child.data) =>
        val maxLength = if info.maxValid then info.maxLength + JavaMaxReps else info.maxLength
        studyJava(rest, JavaInfo(maxLength, info.maxValid, deterministic = false))
      case _ =>
        val (min, max) = bounds(quantifier)
        val cmax = if max == Inf then JavaMaxReps else max.toInt
        val atom = studyJava(List(child), JavaInfo.Initial)
        // A group with a non-deterministic body becomes a `Loop` node, which has no maximum length.
        if isGroup && !possessive && !atom.deterministic then JavaInfo(info.maxLength, maxValid = false, false)
        else
          val deterministic = info.deterministic && atom.deterministic && min == max
          val after =
            if info.maxValid && atom.maxValid then
              val temp = atom.maxLength * cmax + info.maxLength
              JavaInfo(temp, temp >= info.maxLength, deterministic)
            else JavaInfo(atom.maxLength, maxValid = false, deterministic)
          studyJava(rest, after)

  private def isJavaGroup(kind: GroupKind): Boolean = kind match
    case GroupKind.IndexedCapture | GroupKind.NonCapture | _: GroupKind.NamedCapture | _: GroupKind.InlineFlag => true
    case _                                                                                                     => false

  private def isJavaCharProperty(node: NodeData): Boolean = node match
    case NodeData.Dot() | NodeData.Class(_, _) | NodeData.Literal(_) => true
    case NodeData.Backslash(_: BackslashKind.BackslashValue)         => true
    case NodeData.Backslash(BackslashKind.EscapeClass(kind))         =>
      kind != EscapeClassKind.GeneralNewline && kind != EscapeClassKind.GraphemeCluster
    case _ => false

  private def bounds(quantifier: Quantifier): (Long, Long) = quantifier match
    case Quantifier.Star(_)              => (0, Inf)
    case Quantifier.Plus(_)              => (1, Inf)
    case Quantifier.Question(_)          => (0, 1)
    case Quantifier.Exact(n, _)          => (n, n)
    case Quantifier.Bounded(min, max, _) => (min, max)
    case Quantifier.MaxBounded(max, _)   => (0, max)
    case Quantifier.Unbounded(min, _)    => (min, Inf)

  private def fail(message: String, node: SyntaxNode): Nothing =
    throw new IRBuildingException(message, node.loc)

private[build] object LookBehindAnalyzer:

  val Inf: Long = Long.MaxValue

  /** Cap is the length beyond which a length is unbounded, which is far beyond the dialects' limits. */
  private val Cap: Long = 1L << 40

  /** ICUMaxLength is the length of ICU's look-behind that is too long, 2^24 UTF-16 units, which does not fit in the 24
    * bits of its operand.
    */
  private val ICUMaxLength: Long = 1L << 24

  /** JavaMaxReps is `Pattern.MAX_REPS`. */
  private val JavaMaxReps: Int = Int.MaxValue

  /** Width is the minimum and maximum lengths as the engine counts them, where a match may be shorter than `min` with
    * `mayBeShorter`.
    */
  final case class Width(min: Long, max: Long, mayBeShorter: Boolean = false)

  /** RubyWidth is a length in Onigmo's look-behind check. */
  sealed abstract class RubyWidth extends Product with Serializable

  object RubyWidth:

    final case class Fixed(n: Long) extends RubyWidth
    case object Variable extends RubyWidth
    case object Unknown extends RubyWidth

  /** JavaInfo is `java.util.regex.Pattern.TreeInfo` without the minimum length. */
  final case class JavaInfo(maxLength: Int, maxValid: Boolean, deterministic: Boolean)

  object JavaInfo:

    val Initial: JavaInfo = JavaInfo(0, maxValid = true, deterministic = true)

  /** Returns the length as `Int`, where a length above `Int.MaxValue` is `Int.MaxValue`. */
  private def toLength(n: Long): Int = n.min(Int.MaxValue).toInt

  private def union(l: Width, r: Width): Width =
    Width(l.min.min(r.min), l.max.max(r.max), l.mayBeShorter || r.mayBeShorter)

  private def add(l: Long, r: Long): Long =
    if l == Inf || r == Inf || l + r > Cap then Inf else l + r

  private def mul(l: Long, r: Long): Long =
    if l == 0 || r == 0 then 0
    else if l == Inf || r == Inf || l > Cap / r then Inf
    else l * r
