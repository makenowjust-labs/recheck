package codes.quine.labs.resyntax.ir
package build

import scala.collection.mutable

import codes.quine.labs.resyntax.ast.AssertKind
import codes.quine.labs.resyntax.ast.BackslashKind
import codes.quine.labs.resyntax.ast.BacktrackControlKind
import codes.quine.labs.resyntax.ast.BacktrackStrategy
import codes.quine.labs.resyntax.ast.ClassItemData
import codes.quine.labs.resyntax.ast.CommandKind
import codes.quine.labs.resyntax.ast.ConditionalTest
import codes.quine.labs.resyntax.ast.EscapeClassKind
import codes.quine.labs.resyntax.ast.EscapeStyle
import codes.quine.labs.resyntax.ast.FlagSet
import codes.quine.labs.resyntax.ast.FlagSetDiff
import codes.quine.labs.resyntax.ast.GroupKind
import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.Quantifier
import codes.quine.labs.resyntax.ast.Reference
import codes.quine.labs.resyntax.ast.SourceLocation
import codes.quine.labs.resyntax.ast.SyntaxNode
import codes.quine.labs.resyntax.charset.CharSet
import codes.quine.labs.resyntax.charset.FullCaseFolding
import codes.quine.labs.resyntax.charset.UTF8Encoding
import codes.quine.labs.resyntax.charset.UnitMode
import codes.quine.labs.resyntax.dialect.Dialect
import codes.quine.labs.resyntax.parser.ParseResult
import codes.quine.labs.resyntax.parser.SourceEncoding

object IRBuilder:

  /** Builds the IR of the parsed pattern with the flags in the dialect, and resolves the usage of the dialect.
    *
    * It throws [[IRBuildingException]] for an error that needs the whole pattern (e.g. a reference to a non-existent
    * group, or a look-behind that the dialect does not allow).
    */
  def build(result: ParseResult, flagSet: FlagSet, dialect: Dialect): IRBuildResult =
    val node = result.root
    val unitMode = result.unitMode
    val starts = startOptions(node)
    // python-regex's global inline flags (e.g. `(?V1)`) apply to the whole pattern, so they join the flags.
    val globalFlagSet =
      if IRFeatureSet.from(flagSet, dialect, starts).hasGlobalInlineFlag then withGlobalInlineFlags(node, flagSet)
      else flagSet
    val featureSet = IRFeatureSet.from(globalFlagSet, dialect, starts)
    if featureSet.validatesCharsetFlags then
      if unitMode == UnitMode.CodePoint && flagSet.localeUpper then
        throw new IRBuildingException("Cannot use LOCALE flag with a str pattern", SourceLocation.Invalid)
      if unitMode == UnitMode.Byte && flagSet.unicode then
        throw new IRBuildingException("Cannot use UNICODE flag with a bytes pattern", SourceLocation.Invalid)
      validatePythonGlobalFlags(node, flagSet)
    if featureSet.validatesPythonRegexFlags then validatePythonRegexFlags(node, globalFlagSet, unitMode)
    val initialFlagSet =
      if featureSet.fullCaseByDefault then globalFlagSet.copy(fullCase = true)
      // Boost.Regex's `M` (`no_mod_m`) and `S` (`no_mod_s`) turn off `m` and `s`, which are on by default.
      else if featureSet.multilineAndDotAllByDefault then
        globalFlagSet.copy(multiline = !globalFlagSet.noMultiline, dotAll = !globalFlagSet.analyze)
      else globalFlagSet
    val context = BuildingContext(initialFlagSet, featureSet)
    val table = CaptureAnalyzer.analyze(node, context)
    val resolver = new ReferenceResolver(table, featureSet)
    val perlUnicodeRules =
      featureSet.hasNativeString && (featureSet.matchesUTF8String || usesPerlUnicodeSyntax(node))
    // Perl decides the widths in a look-behind on compiling the pattern, by whether the pattern itself is UTF-8.
    val perlUTF8Pattern = featureSet.hasNativeString && (featureSet.hasUTF8Source || usesPerlUnicodeSyntax(node) ||
      featureSet.matchesUTF8String && hasNonASCIILiteral(node))
    val readsSourceBytes = result.sourceEncoding == SourceEncoding.UTF8
    val chars = new IRCharResolver(featureSet, unitMode, perlUnicodeRules, readsSourceBytes, table.charFlagsOf)
    val lookBehindAnalyzer =
      new LookBehindAnalyzer(
        table,
        resolver,
        featureSet,
        chars,
        charWidth(table, chars, featureSet.lookBehindRule, unitMode, perlUTF8Pattern),
        node => table.charFlagsOf(node).flatMap(chars.rubyClassWidths(node, _))
      )
    val semanticAnalyzer = new SemanticAnalyzer(table, resolver, lookBehindAnalyzer, featureSet)
    val backReferences = semanticAnalyzer.analyze(node)
    val builder = new IRBuilder(context, table, backReferences, chars, lookBehindAnalyzer, hasCall(node))
    val root = unsupportedGlobalFlag(node, globalFlagSet, featureSet).getOrElse:
      val ir = builder.build(node)
      if featureSet.startsBeforeSticky then unsupportedSticky(node, ir).getOrElse(ir)
      // The engines may repeat the same match forever, since `\K` makes it not empty without advancing.
      else if featureSet.repeatsMatchByCutInLookAround then
        semanticAnalyzer.cutInLookAround.fold(ir)(cut => IRNode(IRNodeData.Unsupported(cut.data), cut.loc))
      else ir
    val ir = IRPattern(
      // A full match is the match of `\A(?:P)\z`, whose `\A` is `anchored`.
      if featureSet.endAnchored then
        IRNode(IRNodeData.Sequence(Seq(root, IRNode(IRNodeData.Assert(IRAssertKind.TextEnd)))))
      else root,
      table.count,
      IRBackReferenceSemantics(featureSet.unsetBackReferenceMatchesEmpty, featureSet.backReferenceChoice),
      IRCaptureSemantics(
        resetsEachIteration = featureSet.resetsCapturesEachIteration,
        keptOnBacktracking = featureSet.keepsCapturesOnBacktracking,
        heldAfterAtomicMatch = featureSet.holdsCapturesAfterAtomicMatch,
        heldAfterIteration = featureSet.holdsCapturesAfterIteration,
        heldOverStarts = featureSet.holdsCapturesOverStarts,
        restoredByNegativeCondition = featureSet.restoresCapturesByNegativeCondition,
        open = featureSet.openCapture,
        approximatesUnclosedTest = featureSet.approximatesUnclosedCaptureTest,
        approximatesUnrepeatedOpenTest = featureSet.approximatesUnrepeatedOpenCaptureTest,
        startsFromAttempt = featureSet.startsMatchFromAttempt
      ),
      IREmptyIterationSemantics(
        featureSet.unboundedEmptyIteration,
        featureSet.boundedEmptyIteration,
        featureSet.countsReferencedCaptures,
        featureSet.approximatesCapturesInEmptyIteration
      ),
      IRBacktrackControlSemantics(featureSet.thenPassesAssertions, featureSet.acceptEndsAtomic),
      featureSet.anchored,
      featureSet.longestMatch,
      unitMode,
      featureSet.notEmpty,
      featureSet.matchLoop
    )
    IRBuildResult(ir, featureSet.usage)

  /** Checks whether Perl takes the full case folding of the character under the flags (e.g. `ß` as `ss`). */
  private def perlFoldsMulti(value: Int, flags: IRCharFlagSet, perlUTF8Pattern: Boolean): Boolean =
    val hasASCII = FullCaseFolding(value).iterator.exists(_ < 0x80)
    val one = flags.charset match
      case IRCharset.Default  => !perlUTF8Pattern
      case IRCharset.Unicode  => false
      case IRCharset.Locale   => value < 0x100 || hasASCII && value != 0x1e9e
      case _: IRCharset.ASCII => flags.caselessRestrict && hasASCII && value != 0xdf && value != 0x1e9e
    flags.ignoreCase && !one

  /** Returns the width of a literal, an escape or a class in a look-behind, where the dialects counting it differently
    * from one care.
    *
    * Perl counts the folded length of a character under `i` (e.g. `(?<=ß{128})` is too long), and a class counts its
    * longest character or sequence but not its ranges (e.g. `[ßa]` and `[\N{U+41.42}]` are two, and `[ß-ẞ]` is one).
    * The folding is one for a Latin-1 character under `l`, and for one with ASCII characters under `aa` and `l`, except
    * `ẞ` and, under `aa`, `ß`.
    *
    * Ruby (Onigmo) counts a character folded to several characters under `i` by the folding (e.g. `ß` as two), and a
    * class having such a character and another has a variable width (e.g. `[ßa]`, but `[ß]` is two). The nodes are
    * Ruby's escapes of the bytes of a character (e.g. `\xC3\x9F`), or one node otherwise.
    *
    * ICU's literal under `i` matches up to the characters of its full case folding, and literals in a row may match
    * fewer characters than them (e.g. `ss` matches `ß`).
    *
    * A character is an atom of a node (see [[Atom]]), whose flags are the node's.
    */
  private def charWidth(
      table: CaptureTable,
      chars: IRCharResolver,
      lookBehindRule: IRLookBehindRule,
      unitMode: UnitMode,
      perlUTF8Pattern: Boolean
  ): Seq[Atom] => LookBehindAnalyzer.Width =
    import LookBehindAnalyzer.Width
    def single(n: Int): Width = Width(n, n)

    // Perl reads the bytes of a byte string as Latin-1 characters.
    if !unitMode.isCodePoint && lookBehindRule != IRLookBehindRule.Perl then return atoms => single(atoms.size)
    lookBehindRule match
      case IRLookBehindRule.Perl =>
        def fold(value: Int, flags: IRCharFlagSet): Int =
          if perlFoldsMulti(value, flags, perlUTF8Pattern) then FullCaseFolding(value).length else 1

        def classWidth(item: ClassItemData, flags: IRCharFlagSet): Int =
          chars.perlClassStrings(item).map(_.iterator.map(fold(_, flags)).sum).maxOption.getOrElse(1)

        atoms =>
          val atom = atoms.head
          val width = table
            .charFlagsOf(atom.node)
            .fold(1): flags =>
              atom.data match
                case _ if atom.byte.isDefined                                => fold(atom.byte.get, flags)
                case NodeData.Literal(value)                                 => fold(value, flags)
                case NodeData.Backslash(value: BackslashKind.BackslashValue) => fold(value.value, flags)
                case NodeData.Class(false, item)                             => classWidth(item, flags)
                case _                                                       => 1
          Width(1, width.toLong)
      case IRLookBehindRule.Ruby =>
        def fold(value: Int): Int = FullCaseFolding(value).length.max(1)

        atoms =>
          val atom = atoms.head
          table
            .charFlagsOf(atom.node)
            .filter(_.ignoreCase)
            .fold(single(1)): flags =>
              atom.data match
                case _ if atoms.size > 1 =>
                  single(fold(UTF8Encoding.decode(atoms.flatMap(a => chars.rubyByteOf(a.data)))))
                case NodeData.Literal(value)                                 => single(fold(value))
                case NodeData.Backslash(value: BackslashKind.BackslashValue) => single(fold(value.value))
                case NodeData.Class(false, _)                                =>
                  chars.resolve(atom.node, flags.copy(ignoreCase = false)) match
                    case IRNodeData.Chars(set) if set.size == 1 => single(fold(set.head))
                    case _                                      =>
                      chars.rubyClassWidths(atom.node, flags).fold(single(1))(ws => Width(ws.min, ws.max.toLong))
                case _ => single(1)
      case IRLookBehindRule.ICU =>
        atoms =>
          val atom = atoms.head
          val value = atom.data match
            case NodeData.Literal(value)                                 => Some(value)
            case NodeData.Backslash(value: BackslashKind.BackslashValue) => Some(value.value)
            case _                                                       => None
          value
            .filter(_ => table.charFlagsOf(atom.node).exists(_.ignoreCase))
            .fold(single(1))(v => Width(0, FullCaseFolding(v).length.toLong))
      case _ => atoms => single(atoms.size)

  /** Returns the flags with python-regex's global inline flags anywhere in the pattern: `b`, `e`, `p`, `r`, `V0` and
    * `V1`.
    */
  private def withGlobalInlineFlags(node: SyntaxNode, flagSet: FlagSet): FlagSet =
    inlineFlagSets(node.data).foldLeft(flagSet): (f, added) =>
      f.copy(
        bestMatch = f.bestMatch || added.bestMatch,
        evaluate = f.evaluate || added.evaluate,
        preserve = f.preserve || added.preserve,
        nonDestructive = f.nonDestructive || added.nonDestructive,
        version0 = f.version0 || added.version0,
        version1 = f.version1 || added.version1
      )

  /** Returns the flags that the inline flags of the pattern add, in the source order. */
  private def inlineFlagSets(node: NodeData): Seq[FlagSet] = node match
    case NodeData.Command(CommandKind.InlineFlag(diff))    => Seq(diff.added)
    case NodeData.Group(GroupKind.InlineFlag(diff), child) => diff.added +: inlineFlagSets(child)
    case _                                                 => patternChildren(node).flatMap(inlineFlagSets)

  /** Returns the child pattern nodes of the node, including the ones in commands, but not the class items. */
  private def patternChildren(node: NodeData): Seq[NodeData] = node.children.collect { case child: NodeData => child }

  /** Validates python-regex's flags: the versions, and the character sets at the end of the pattern, which have the
    * inline flags out of groups.
    */
  private def validatePythonRegexFlags(node: SyntaxNode, globalFlagSet: FlagSet, unitMode: UnitMode): Unit =
    // `regex` raises `KeyError` on `V0` and `V1` together, which is a bug of its error message.
    if globalFlagSet.version0 && globalFlagSet.version1 then
      throw new IRBuildingException("VERSION0 and VERSION1 flags are incompatible", SourceLocation.Invalid)

    // The inline flags skipped by a quantifier apply after it at the top level (e.g. `(?a)` of `x(?a)*`).
    def topLevel(node: NodeData): Seq[FlagSetDiff] = node match
      case NodeData.Disjunction(nodes)                                        => nodes.flatMap(topLevel)
      case NodeData.Sequence(nodes)                                           => nodes.flatMap(topLevel)
      case NodeData.Command(CommandKind.InlineFlag(diff))                     => Seq(diff)
      case NodeData.Repeat(NodeData.Flagged(_, flags), _)                     => flags.flatMap(topLevel)
      case NodeData.Command(CommandKind.Fuzzy(NodeData.Flagged(_, flags), _)) => flags.flatMap(topLevel)
      case _                                                                  => Seq.empty

    val last = topLevel(node.data).foldLeft(globalFlagSet): (f, diff) =>
      val removed = diff.removed.getOrElse(FlagSet())
      f.copy(
        ascii = (f.ascii || diff.added.ascii) && !removed.ascii,
        localeUpper = (f.localeUpper || diff.added.localeUpper) && !removed.localeUpper,
        unicode = (f.unicode || diff.added.unicode) && !removed.unicode
      )
    if Seq(last.ascii, last.localeUpper, last.unicode).count(identity) > 1 then
      throw new IRBuildingException("ASCII, LOCALE and UNICODE flags are incompatible", SourceLocation.Invalid)
    if unitMode == UnitMode.Byte && last.unicode then
      throw new IRBuildingException("Cannot use UNICODE flag with a bytes pattern", SourceLocation.Invalid)

  /** Returns an unsupported node for python-regex's `r` (REVERSE), which changes the whole matching. */
  private def unsupportedGlobalFlag(
      node: SyntaxNode,
      globalFlagSet: FlagSet,
      featureSet: IRFeatureSet
  ): Option[IRNode] =
    def find(node: SyntaxNode): Option[SyntaxNode] = node.data match
      case NodeData.Command(CommandKind.InlineFlag(diff)) if diff.added.nonDestructive => Some(node)
      case NodeData.Group(GroupKind.InlineFlag(diff), _) if diff.added.nonDestructive  => Some(node)
      case _                                                                           =>
        node.patternChildren.iterator.flatMap(find).nextOption()

    Option.when(featureSet.hasGlobalInlineFlag && globalFlagSet.nonDestructive):
      find(node) match
        case Some(flag) => IRNode(IRNodeData.Unsupported(flag.data), flag.loc)
        case None       => IRNode(IRNodeData.UnsupportedFlag("r"))

  /** Returns an unsupported node for the first `\G` that may come after a read character, whose IR is `ir`.
    *
    * Perl starts the next search before the end of the last match for such a `\G`, by the length before it that the
    * optimizer computes, or from the start of the input if the length varies.
    */
  private def unsupportedSticky(node: SyntaxNode, ir: IRNode): Option[IRNode] =
    val locs = mutable.Buffer.empty[SourceLocation]

    // Returns whether a character may have been read after the node.
    def loop(node: IRNode, hasRead: Boolean): Boolean = node.data match
      case IRNodeData.Assert(IRAssertKind.SearchBegin) =>
        if hasRead then locs.addOne(node.loc)
        hasRead
      case IRNodeData.Sequence(ns) => ns.foldLeft(hasRead)((r, n) => loop(n, r))
      case IRNodeData.Chars(_) | IRNodeData.Strings(_) | IRNodeData.BackReference(_, _, _) => true
      case data                                                                            =>
        val reads = node.children.map(loop(_, hasRead))
        data match
          case IRNodeData.LookAhead(_, _) | IRNodeData.LookBehind(_, _, _) => hasRead
          case _                                                           => hasRead || reads.contains(true)

    def find(node: SyntaxNode): Option[SyntaxNode] = node.data match
      case NodeData.Backslash(BackslashKind.Assert(AssertKind.Sticky)) if locs.contains(node.loc) => Some(node)
      case _ => node.patternChildren.iterator.flatMap(find).nextOption()

    loop(ir, false)
    find(node).map(sticky => IRNode(IRNodeData.Unsupported(sticky.data), sticky.loc))

  /** Validates Python's flags with the global inline flags, which `re` validates together. */
  private def validatePythonGlobalFlags(node: SyntaxNode, flagSet: FlagSet): Unit =
    def inline(node: NodeData): Seq[FlagSet] = node match
      case NodeData.Command(CommandKind.InlineFlag(diff)) => Seq(diff.added)
      case _                                              => patternChildren(node).flatMap(inline)

    val flagSets = flagSet +: inline(node.data)
    def has(p: FlagSet => Boolean): Boolean = flagSets.exists(p)

    if has(_.ascii) && has(_.unicode) then
      throw new IRBuildingException("ASCII and UNICODE flags are incompatible", SourceLocation.Invalid)
    if has(_.ascii) && has(_.localeUpper) then
      throw new IRBuildingException("ASCII and LOCALE flags are incompatible", SourceLocation.Invalid)

  /** Checks whether a Perl pattern switches `/d` to Unicode rules by itself (perlre "Which character set modifier is in
    * effect?").
    *
    * `/d` uses Unicode rules when the pattern or the string is UTF-8, so a pattern of byte strings uses them only by a
    * code point above `U+00FF`, `\p{...}`, `\N{...}` (including `\N{U+...}`), `\b{...}` or an extended bracketed
    * character class.
    */
  private def usesPerlUnicodeSyntax(node: SyntaxNode): Boolean =
    deepExists(node.green):
      case AssertKind.Boundary(Some(_)) | AssertKind.NonBoundary(Some(_)) => true
      case NodeData.ExtendedClass(_)                                      => true
      case BackslashKind.Escape(EscapeStyle.NamedHex, _)                  => true
      case BackslashKind.Escape(_, value)                                 => value > 0xff
      case _: EscapeClassKind.CharName                                    => true
      case _: EscapeClassKind.UnicodeProperty | _: EscapeClassKind.UnicodeBareProperty |
          _: EscapeClassKind.UnicodePropertyValue | _: EscapeClassKind.NonUnicodeProperty |
          _: EscapeClassKind.NonUnicodeBareProperty | _: EscapeClassKind.NonUnicodePropertyValue =>
        true

  /** Checks whether a Perl pattern has a non-ASCII literal, which makes a regex literal UTF-8 with `use utf8`. */
  private def hasNonASCIILiteral(node: SyntaxNode): Boolean =
    deepExists(node.green):
      case NodeData.Literal(value)           => value >= 0x80
      case ClassItemData.ClassLiteral(value) => value >= 0x80

  private def deepExists(x: Any)(p: PartialFunction[Any, Boolean]): Boolean =
    if p.isDefinedAt(x) then p(x)
    else
      x match
        case xs: Iterable[?] => xs.exists(deepExists(_)(p))
        case x: Option[?]    => x.exists(deepExists(_)(p))
        case _: String       => false
        case x: Product      => x.productIterator.exists(deepExists(_)(p))
        case _               => false

  /** Returns the names of PCRE's start options (e.g. `(*CRLF)`), which can appear only at the start. */
  private def startOptions(node: SyntaxNode): Seq[String] =
    // They are in the first alternative of the pattern (e.g. `(*NOTEMPTY)a|b`).
    def leading(node: NodeData): Seq[NodeData] = node match
      case NodeData.Sequence(nodes)         => nodes
      case NodeData.Disjunction(first +: _) => leading(first)
      case _                                => Seq(node)

    leading(node.data).iterator
      .takeWhile:
        case NodeData.Command(_: CommandKind.StartOption) => true
        case _                                            => false
      .collect { case NodeData.Command(CommandKind.StartOption(name, _)) => name }
      .toSeq

  private def hasCall(node: SyntaxNode): Boolean =
    node.existsPattern:
      _.data match
        case NodeData.Command(
              CommandKind.RCall | _: CommandKind.IndexedCall | _: CommandKind.RelativeCall | _: CommandKind.NamedCall |
              _: CommandKind.PNamedCall
            ) =>
          true
        case NodeData.Backslash(_: BackslashKind.EscapeCall) => true
        case _                                               => false

  /** The version of PCRE2 that the PCRE dialect follows, which `(?(VERSION>=10.0)...)` compares with. */
  val PCREVersion: (Int, Int) = (10, 49)

  /** Atom is a character of a node (see [[IRCharResolver.atomsOf]]), which has the location and the flags of the node.
    *
    * `byte` is the byte of a character written in a source read by its bytes, which the atom is then (e.g. `0xC3` of
    * `é`).
    */
  private[build] final case class Atom(data: NodeData, node: SyntaxNode, byte: Option[Int] = None)

  /** Repeated is the repeats of literal characters in a sequence, from the inner one: the last character of a node, and
    * Ruby's escapes of the bytes before it that make a character with it.
    */
  private[build] final case class Repeated(repeats: List[(SyntaxNode, Quantifier)], atoms: Seq[Atom])

  /** Item is an item of a sequence to build: a node, a literal character of a node, or a repeat of literal characters.
    */
  private[build] type Item = SyntaxNode | Atom | Repeated

private[build] class IRBuilder(
    initial: BuildingContext,
    table: CaptureTable,
    backReferences: Map[SyntaxNode, Seq[Int]],
    chars: IRCharResolver,
    lookBehindAnalyzer: LookBehindAnalyzer,
    hasCall: Boolean
):

  private val featureSet = initial.featureSet

  /** The number of the back-references and the conditionals that refer to each capture. */
  private val referenceCounts: Map[Int, Int] =
    backReferences.values.toSeq.flatten.groupMapReduce(identity)(_ => 1)(_ + _)

  var context: BuildingContext = initial

  def build(node: SyntaxNode): IRNode =
    val result = node.data match
      case NodeData.Disjunction(_) => Left(buildDisjunction(node.dataChildren))
      case NodeData.Sequence(_) | NodeData.Flagged(_, _) | NodeData.NamedSequence(_) => buildSequence(node.dataChildren)
      // A quantifier repeats the last character of literal characters (e.g. `\u{42}` of `\u{41 42}*`).
      case NodeData.Repeat(_, _) if chars.literalRepeat(node).isDefined => buildSequence(Seq(node))
      // python-regex applies the inline flags skipped by a quantifier after it (e.g. `(?i)` of `a(?i)*`).
      case NodeData.Repeat(NodeData.Flagged(_, _), quantifier) =>
        val flagged = node.child(0)
        val repeat = buildRepeat(node, build(flagged.child(0)), quantifier)
        flagged.dataChildren.tail.foreach(build)
        Left(repeat)
      case NodeData.Repeat(_, quantifier) => Left(buildRepeat(node, build(node.child(0)), quantifier))
      case NodeData.Group(kind, _)        => buildGroup(node, kind, node.child(0))
      case NodeData.Command(kind)         => buildCommand(node, kind)
      case NodeData.Caret() | NodeData.Dollar() if isWordFlag => Left(IRNodeData.Unsupported(node.data))
      case NodeData.Caret()                                   => Left(buildCaret())
      case NodeData.Dollar()                                  => Left(buildDollar())
      case NodeData.Backslash(kind)                           => Left(buildBackslash(node, kind))
      case NodeData.Dot() | NodeData.Class(_, _) | NodeData.ExtendedClass(_) | NodeData.Literal(_) |
          NodeData.ByteLiteral(_) | NodeData.UnicodeList(_) | NodeData.Expansion(_) =>
        Left(buildCharacter(node))
    result match
      case Left(data) => IRNode(data, node.loc)
      case Right(ir)  => ir

  def charFlags: IRCharFlagSet = context.charFlags

  def buildCharacter(node: SyntaxNode): IRNodeData =
    val flags = charFlags
    // Java's CANON_EQ matches canonically equivalent sequences, which the checkers do not handle.
    if flags.canonicalEquivalence then IRNodeData.Unsupported(node.data)
    else if node.data.isInstanceOf[NodeData.Dot] && isWordFlag then IRNodeData.Unsupported(node.data)
    else chars.resolve(node, flags)

  /** Whether python-regex's `w` (WORD) is on, which changes the word boundaries and the line terminators. */
  def isWordFlag: Boolean = featureSet.hasUnsupportedWordFlag && context.flagSet.word

  /** Whether ICU's `w` (UWORD) is on, which makes `\b` and `\B` the word boundaries of UAX #29 with dictionaries. */
  def isWordBoundaryFlag: Boolean = featureSet.hasUnsupportedWordBoundaryFlag && context.flagSet.word

  /** Builds a part, which is literal characters in a row, together (e.g. for multi-character case folding). */
  def buildPart(atoms: Seq[IRBuilder.Atom]): Seq[IRNode] =
    val flags = charFlags
    if flags.canonicalEquivalence then atoms.map(atom => IRNode(IRNodeData.Unsupported(atom.data), atom.node.loc))
    else chars.literals(atoms.map(atom => (atom.data, atom.node.loc, flags)))

  def buildDisjunction(children: Seq[SyntaxNode]): IRNodeData =
    // The flags at an alternative are the ones after the previous alternatives, as `(?i)` reaches the next ones.
    IRNodeData.Disjunction(children.map(build))

  def buildSequence(children: Seq[SyntaxNode]): Either[IRNodeData, IRNode] =
    if children.isEmpty then return Left(IRNodeData.Empty)
    val items = sequenceItems(children).toIndexedSeq
    val nodes = Seq.newBuilder[IRNode]
    var i = 0
    while i < items.length do
      items(i) match
        case _: IRBuilder.Atom =>
          var j = i
          while j < items.length && items(j).isInstanceOf[IRBuilder.Atom] do j += 1
          nodes ++= buildPart(items.slice(i, j).collect { case atom: IRBuilder.Atom => atom })
          i = j
        case IRBuilder.Repeated(repeats, atoms) =>
          // The characters before the last one that a part has (e.g. the bytes of a character) are out of the repeats.
          val part = buildPart(atoms)
          nodes ++= part.init
          nodes += repeats.foldLeft(part.last):
            case (ir, (repeat, quantifier)) => IRNode(buildRepeat(repeat, ir, quantifier), repeat.loc)
          i += 1
        case node: SyntaxNode =>
          nodes += build(node)
          i += 1
    // A part resolved together may become one node (e.g. `ss` under Ruby's case folding).
    atomicCaptures(nodes.result()) match
      case Seq(node) => Right(node)
      case nodes     => Left(IRNodeData.Sequence(nodes))

  /** Returns the items of a sequence, where literal nodes are their characters, and a repeat of literal characters
    * repeats the last of them.
    *
    * Onigmo reads Ruby's escapes of the bytes of a character as one, so a repeat of the last byte repeats the character
    * (e.g. `\xC3\xA9+` repeats `é`).
    */
  private def sequenceItems(children: Seq[SyntaxNode]): Seq[IRBuilder.Item] =
    val out = mutable.ArrayBuffer.empty[IRBuilder.Item]
    for child <- children do
      child.data match
        case data if chars.isLiteral(data) => out ++= chars.atomsOf(data).map(IRBuilder.Atom(_, child))
        case _                             =>
          chars.literalRepeat(child) match
            case Some((literal, repeats)) =>
              val atoms = chars.atomsOf(literal.data).map(IRBuilder.Atom(_, literal))
              out ++= atoms.init
              val bytes = rubyLeadBytes(out, atoms.last)
              out.dropRightInPlace(bytes.size)
              out += IRBuilder.Repeated(repeats, bytes :+ atoms.last)
            case None => out += child
    out.toSeq

  /** Returns Ruby's escapes of the bytes at the end of the items, which make a character with the given byte. */
  private def rubyLeadBytes(items: collection.IndexedSeq[IRBuilder.Item], last: IRBuilder.Atom): Seq[IRBuilder.Atom] =
    if !chars.readsByteEscapesAsUTF8 || !chars.rubyByteOf(last.data).exists(UTF8Encoding.isContinuation) then
      return Seq.empty
    def byteOf(item: IRBuilder.Item): Option[Int] = item match
      case atom: IRBuilder.Atom => chars.rubyByteOf(atom.data)
      case _                    => None
    var k = items.length
    while k > 0 && byteOf(items(k - 1)).exists(UTF8Encoding.isContinuation) do k -= 1
    val lead = if k > 0 then byteOf(items(k - 1)) else None
    if lead.exists(b => UTF8Encoding.sequenceLength(b) == items.length - k + 2) then
      items.slice(k - 1, items.length).collect { case atom: IRBuilder.Atom => atom }.toSeq
    else Seq.empty

  /** Replaces `(?=(D))\1` with `(?>(D))`, which matches the same, when the capture has no other reference.
    *
    * The back-reference reads what the look-ahead has just captured, so the pair is an atomic group of the capture,
    * which the checkers support.
    */
  def atomicCaptures(nodes: Seq[IRNode]): Seq[IRNode] =
    nodes.foldRight(List.empty[IRNode]):
      case (
            IRNode(IRNodeData.LookAhead(false, capture @ IRNode(IRNodeData.Capture(i, _, _), _)), loc),
            IRNode(IRNodeData.BackReference(Seq(j), _, _), next) :: rest
          ) if i == j && referenceCounts(i) == 1 =>
        IRNode(IRNodeData.Atomic(capture), SourceLocation(loc.start, next.end)) :: rest
      case (node, rest) => node :: rest

  /** Builds the repeat of the node, whose repeated IR is `ir`. */
  def buildRepeat(node: SyntaxNode, ir: IRNode, quantifier: Quantifier): IRNodeData =
    val strategy = quantifier.strategy match
      case BacktrackStrategy.Greedy if context.ungreedy => BacktrackStrategy.Lazy
      case BacktrackStrategy.Lazy if context.ungreedy   => BacktrackStrategy.Greedy
      case BacktrackStrategy.Possessive                 => BacktrackStrategy.Greedy
      case strategy                                     => strategy
    val q = quantifier match
      case Quantifier.Star(_)                            => IRQuantifier.Unbounded(0, strategy)
      case Quantifier.Plus(_)                            => IRQuantifier.Unbounded(1, strategy)
      case Quantifier.Question(_)                        => IRQuantifier.Bounded(0, 1, strategy)
      case Quantifier.Exact(n, _)                        => IRQuantifier.Exact(n)
      case Quantifier.Bounded(min, max, _) if min == max => IRQuantifier.Exact(min)
      case Quantifier.Bounded(min, max, _)               => IRQuantifier.Bounded(min, max, strategy)
      case Quantifier.MaxBounded(0, _)                   => IRQuantifier.Exact(0)
      case Quantifier.MaxBounded(max, _)                 => IRQuantifier.Bounded(0, max, strategy)
      case Quantifier.Unbounded(min, _)                  => IRQuantifier.Unbounded(min, strategy)
    // A possessive quantifier is an atomic group of the greedy one, even for an exact count (e.g. `(?:a|ab){1}+`).
    if quantifier.strategy == BacktrackStrategy.Possessive then
      val isAtomicIteration = featureSet.hasAtomicPossessiveIteration && isRequiredTwice(q) && ir.exists:
        case _: IRNodeData.Disjunction | _: IRNodeData.Repeat | _: IRNodeData.Capture => true
        case _                                                                        => false
      val iteration = if isAtomicIteration then IRNode(IRNodeData.Atomic(ir), ir.loc) else ir
      IRNodeData.Atomic(IRNode(IRNodeData.Repeat(iteration, q), node.loc))
    else IRNodeData.Repeat(ir, q)

  /** Checks whether an iteration may fail after another one, where the quantifier needs both. */
  def isRequiredTwice(quantifier: IRQuantifier): Boolean = quantifier match
    case IRQuantifier.Exact(n)         => n >= 2
    case IRQuantifier.Bounded(n, _, _) => n >= 2
    case IRQuantifier.Unbounded(n, _)  => n >= 2

  def buildCommand(node: SyntaxNode, kind: CommandKind): Either[IRNodeData, IRNode] = kind match
    case CommandKind.InlineFlag(diff) =>
      context = context.update(diff)
      Left(IRNodeData.Empty)
    case CommandKind.ResetFlag(flagSet) =>
      context = context.reset(flagSet)
      Left(IRNodeData.Empty)
    case CommandKind.PBackReference(_) => Left(buildBackReference(node))
    case CommandKind.BranchReset(_)    =>
      scoped:
        node.dataChildren match
          case Seq(node) => Right(build(node))
          case nodes     => Left(IRNodeData.Disjunction(nodes.map(build)))
    // The start options are of the whole pattern, which `IRBuilder.build` reads.
    case CommandKind.StartOption(_, _)      => Left(IRNodeData.Empty)
    case CommandKind.RCall                  => Left(IRNodeData.Unsupported(node.data))
    case CommandKind.IndexedCall(_)         => Left(IRNodeData.Unsupported(node.data))
    case CommandKind.RelativeCall(_)        => Left(IRNodeData.Unsupported(node.data))
    case CommandKind.NamedCall(_)           => Left(IRNodeData.Unsupported(node.data))
    case CommandKind.PNamedCall(_)          => Left(IRNodeData.Unsupported(node.data))
    case CommandKind.InlineCode(_)          => Left(IRNodeData.Unsupported(node.data))
    case CommandKind.EmbedCode(_)           => Left(IRNodeData.Unsupported(node.data))
    case CommandKind.Callout                => Left(IRNodeData.Unsupported(node.data))
    case CommandKind.CalloutInt(_)          => Left(IRNodeData.Unsupported(node.data))
    case CommandKind.CalloutString(_, _, _) => Left(IRNodeData.Unsupported(node.data))
    case kind: CommandKind.Conditional if SemanticAnalyzer.ignoresConditional(featureSet, kind) =>
      Left(IRNodeData.Empty)
    case CommandKind.Conditional(_, _, _) if featureSet.buildsConditionalAsUnsupported =>
      Left(IRNodeData.Unsupported(node.data))
    case CommandKind.Conditional(test, _, no) =>
      val yes = test.nodes.size
      buildConditional(node, test, node.child(yes), no.map(_ => node.child(yes + 1)))
    // Boost.Regex rejects the verbs cutting the backtracking in a search for the longest match.
    case CommandKind.BacktrackControl(
          Some(
            BacktrackControlKind.Commit | BacktrackControlKind.Prune | BacktrackControlKind.Skip |
            BacktrackControlKind.Then
          ),
          _
        ) if featureSet.rejectsBacktrackControlInLongestMatch =>
      throw new IRBuildingException("Invalid regex for POSIX-style matching", node.loc)
    case CommandKind.BacktrackControl(kind, _)
        if featureSet.buildsBacktrackControlAsUnsupported &&
          !kind.exists(k => k == BacktrackControlKind.Fail || k == BacktrackControlKind.F) =>
      Left(IRNodeData.Unsupported(node.data))
    case CommandKind.BacktrackControl(kind, name) => Left(buildBacktrackControl(kind, name))
    // python-regex applies the inline flags skipped by a fuzzy constraint after it (e.g. `(?i)` of `a(?i){e}`).
    case CommandKind.Fuzzy(NodeData.Flagged(_, _), _) =>
      node.child(0).dataChildren.tail.foreach(build)
      Left(IRNodeData.Unsupported(node.data))
    case CommandKind.Fuzzy(_, _)             => Left(IRNodeData.Unsupported(node.data))
    case CommandKind.AbsenceExpression(_, _) => Left(IRNodeData.Unsupported(node.data))
    case CommandKind.AbsenceStopper(_)       => Left(IRNodeData.Unsupported(node.data))
    case CommandKind.AbsenceRangeClear       => Left(IRNodeData.Unsupported(node.data))

  def buildConditional(
      node: SyntaxNode,
      test: ConditionalTest,
      yes: SyntaxNode,
      no: Option[SyntaxNode]
  ): Either[IRNodeData, IRNode] =
    def branch(node: Option[SyntaxNode]): IRNode = node.fold(IRNode(IRNodeData.Empty))(n => scoped(build(n)))

    // The inline flags in the yes branch reach the no branch in .NET, PCRE and Perl, as they reach the next alternatives
    // of a group.
    def branches: (IRNode, IRNode) =
      if featureSet.carriesFlagsIntoNoBranch then scoped((build(yes), branch(no)))
      else (branch(Some(yes)), branch(no))

    def captured(indices: Seq[Int]): Either[Boolean, IRCondition] =
      // .NET's group `0` is the whole match, which is not set yet.
      val set = indices.filter(_ != 0)
      if set.isEmpty then Left(false)
      // Ruby tests only the first group of a name shared by groups.
      else if featureSet.testsFirstGroupOfName then Right(IRCondition.Captured(set.take(1)))
      else Right(IRCondition.Captured(set))

    def resolved: Seq[Int] = backReferences(node)

    // A recursion test is false out of a recursion, so it is constant without calls.
    // PCRE reads `(R)` and `(R1)` as capture tests when a group has the name.
    def recursion(name: Option[String]): Option[Either[Boolean, IRCondition]] =
      name.filter(featureSet.readsRecursionTestAsCaptureTest && table.names.contains(_)) match
        case Some(name) => Some(captured(table.names(name)))
        case None       => Option.when(!hasCall)(Left(false))

    val condition: Option[Either[Boolean, IRCondition]] = test match
      case ConditionalTest.Indexed(_) | ConditionalTest.Relative(_) | ConditionalTest.Named(_, _) =>
        Some(captured(resolved))
      case ConditionalTest.Referenced(_, _: Reference.LeveledReference) => None
      case ConditionalTest.Referenced(_, _)                             => Some(captured(resolved))
      case ConditionalTest.RRecursion                                   => recursion(Some("R"))
      case ConditionalTest.IndexedRecursion(n)                          => recursion(Some(s"R$n"))
      case ConditionalTest.NamedRecursion(_)                            => recursion(None)
      // `(DEFINE)` holds the groups for calls, and it is skipped otherwise.
      case ConditionalTest.Define                    => Option.when(!hasCall)(Left(false))
      case ConditionalTest.Version(ge, major, minor) =>
        import scala.math.Ordering.Implicits.*
        val version = IRBuilder.PCREVersion
        Some(Left(if ge then version >= (major, minor) else version == (major, minor)))
      case ConditionalTest.LookAround(kind, _)     => Some(Right(buildLookAroundCondition(kind, node.child(0))))
      case ConditionalTest.CalloutLookAround(_, _) => None
    condition match
      case Some(Left(true))  => Right(branch(Some(yes)))
      case Some(Left(false)) =>
        Right(if featureSet.carriesFlagsIntoNoBranch && no.nonEmpty then branches._2 else branch(no))
      case Some(Right(condition)) =>
        val (yesNode, noNode) = branches
        Left(IRNodeData.Conditional(condition, yesNode, noNode))
      case None => Left(IRNodeData.Unsupported(node.data))

  /** Builds a look-around condition, where .NET reads a bare group name as a capture test (e.g. `(?(x)a|b)`). */
  def buildLookAroundCondition(kind: Option[GroupKind.LookAround], body: SyntaxNode): IRCondition =
    def dotNetName: Option[String] = body.data match
      case NodeData.Literal(c)      => Some(String(Character.toChars(c)))
      case NodeData.Sequence(nodes) =>
        val cs = nodes.collect { case NodeData.Literal(c) => String(Character.toChars(c)) }
        Option.when(cs.size == nodes.size)(cs.mkString)
      case _ => None

    kind match
      case None =>
        dotNetName.flatMap(table.names.get) match
          case Some(indices) => IRCondition.Captured(indices)
          case None          => IRCondition.LookAhead(false, scoped(build(body)))
      case Some(_: GroupKind.PositiveLookAhead)  => IRCondition.LookAhead(false, scoped(build(body)))
      case Some(_: GroupKind.NegativeLookAhead)  => IRCondition.LookAhead(true, scoped(build(body)))
      case Some(_: GroupKind.PositiveLookBehind) =>
        IRCondition.LookBehind(false, scoped(build(body)), lookBehindAnalyzer.determineLookBehindMatch(body))
      case Some(_: GroupKind.NegativeLookBehind) =>
        IRCondition.LookBehind(true, scoped(build(body)), lookBehindAnalyzer.determineLookBehindMatch(body))

  def buildBacktrackControl(kind: Option[BacktrackControlKind], name: Option[String]): IRNodeData =
    // An empty name is the same as no name.
    val named = name.filter(_.nonEmpty)
    kind match
      case Some(BacktrackControlKind.Fail | BacktrackControlKind.F) => IRNodeData.Chars(CharSet.empty)
      case Some(BacktrackControlKind.Accept)      => IRNodeData.BacktrackControl(IRBacktrackControl.Accept)
      case Some(BacktrackControlKind.Commit)      => IRNodeData.BacktrackControl(IRBacktrackControl.Commit)
      case Some(BacktrackControlKind.Prune)       => IRNodeData.BacktrackControl(IRBacktrackControl.Prune)
      case Some(BacktrackControlKind.Skip)        => IRNodeData.BacktrackControl(IRBacktrackControl.Skip(named))
      case Some(BacktrackControlKind.Then)        => IRNodeData.BacktrackControl(IRBacktrackControl.Then)
      case Some(BacktrackControlKind.Mark) | None =>
        IRNodeData.BacktrackControl(IRBacktrackControl.Mark(name.getOrElse("")))

  def buildLookBehind(negative: Boolean, child: SyntaxNode): IRNodeData =
    IRNodeData.LookBehind(negative, scoped(build(child)), lookBehindAnalyzer.determineLookBehindMatch(child))

  def buildGroup(node: SyntaxNode, kind: GroupKind, child: SyntaxNode): Either[IRNodeData, IRNode] = kind match
    case GroupKind.IndexedCapture =>
      table.indexOf(node) match
        case Some(index) => Left(IRNodeData.Capture(index, None, scoped(build(child))))
        case None        => Right(scoped(build(child)))
    case GroupKind.NonCapture            => Right(scoped(build(child)))
    case GroupKind.NamedCapture(_, name) => Left(buildNamedCapture(node, name, child))
    case GroupKind.PNamedCapture(name)   => Left(buildNamedCapture(node, name, child))
    case GroupKind.PositiveLookAhead(_)  => Left(IRNodeData.LookAhead(false, scoped(build(child))))
    case GroupKind.NegativeLookAhead(_)  => Left(IRNodeData.LookAhead(true, scoped(build(child))))
    case GroupKind.PositiveLookBehind(_) => Left(buildLookBehind(negative = false, child))
    case GroupKind.NegativeLookBehind(_) => Left(buildLookBehind(negative = true, child))
    case GroupKind.Atomic(_)             => Left(IRNodeData.Atomic(scoped(build(child))))
    case GroupKind.InlineFlag(diff)      =>
      Right(scoped:
        context = context.update(diff)
        build(child))
    case GroupKind.ResetFlag(flagSet) =>
      Right(scoped:
        context = context.reset(flagSet)
        build(child))
    case GroupKind.Balance(_, _, _)               => Left(IRNodeData.Unsupported(node.data))
    case GroupKind.NonAtomicPositiveLookAhead(_)  => Left(IRNodeData.NonAtomicLookAhead(scoped(build(child))))
    case GroupKind.NonAtomicPositiveLookBehind(_) =>
      Left(IRNodeData.NonAtomicLookBehind(scoped(build(child)), lookBehindAnalyzer.determineLookBehindMatch(child)))
    case GroupKind.ScriptRun(_)        => Left(IRNodeData.Unsupported(node.data))
    case GroupKind.AtomicScriptRun(_)  => Left(IRNodeData.Unsupported(node.data))
    case GroupKind.ScanSubstring(_, _) => Left(IRNodeData.Unsupported(node.data))
    case GroupKind.Absence             => Left(IRNodeData.Unsupported(node.data))

  def buildNamedCapture(node: SyntaxNode, name: String, child: SyntaxNode): IRNodeData =
    val index = table.indexOf(node).getOrElse(sys.error("unreachable"))
    val captureName = if CaptureAnalyzer.isNumericName(featureSet, name) then None else Some(name)
    IRNodeData.Capture(index, captureName, scoped(build(child)))

  def buildBackslash(node: SyntaxNode, kind: BackslashKind): IRNodeData = kind match
    case _: BackslashKind.BackslashValue | _: BackslashKind.EscapeClass      => buildCharacter(node)
    case BackslashKind.EscapeBackReference(_, _: Reference.LeveledReference) => IRNodeData.Unsupported(node.data)
    case BackslashKind.EscapeBackReference(_, _)                             => buildBackReference(node)
    case BackslashKind.EscapeCall(_, _)                                      => IRNodeData.Unsupported(node.data)
    case BackslashKind.Assert(kind)                                          => buildAssert(node, kind)

  def buildBackReference(node: SyntaxNode): IRNodeData =
    chars.backReference(backReferences(node), charFlags)

  def buildAssert(node: SyntaxNode, kind: AssertKind): IRNodeData = kind match
    case AssertKind.Boundary(_) | AssertKind.NonBoundary(_) | AssertKind.WordStart | AssertKind.WordEnd
        if isWordFlag || isWordBoundaryFlag =>
      IRNodeData.Unsupported(node.data)
    // python-regex's `\m` and `\M` are a boundary before and after a word character.
    case AssertKind.WordStart | AssertKind.WordEnd =>
      val word = chars.wordSet(charFlags)
      val look =
        if kind == AssertKind.WordStart then IRNodeData.LookAhead(false, IRNodeData.Chars(word))
        else IRNodeData.LookBehind(false, IRNodeData.Chars(word))
      IRNodeData.Sequence(IRNodeData.Assert(IRAssertKind.WordBoundary(word)), look)
    case AssertKind.Boundary(None) =>
      val word = chars.wordSet(charFlags)
      IRNodeData.Assert(
        chars
          .wordMarks(charFlags)
          .fold(IRAssertKind.WordBoundary(word)):
            IRAssertKind.MarkWordBoundary(word, _)
      )
    case AssertKind.NonBoundary(None) =>
      val word = chars.wordSet(charFlags)
      IRNodeData.Assert(
        chars
          .wordMarks(charFlags)
          .fold(IRAssertKind.NotWordBoundary(word)):
            IRAssertKind.NotMarkWordBoundary(word, _)
      )
    case AssertKind.Begin    => IRNodeData.Assert(IRAssertKind.TextBegin)
    case AssertKind.LowerEnd => IRNodeData.Assert(IRAssertKind.TextEnd)
    case AssertKind.UpperEnd =>
      if featureSet.upperEndIsTextEnd then IRNodeData.Assert(IRAssertKind.TextEnd)
      // ICU's `d` (UNIX_LINES) changes `.`, `^` and `$`, but not `\Z`.
      else if featureSet.upperEndIgnoresUnixLines then
        IRNodeData.Assert(IRAssertKind.ChompTextEnd(featureSet.lineTerminators))
      // Boost.Regex's `\Z` matches before any line terminators at the end (e.g. `a\Z` matches `a\n\r`).
      else if featureSet.upperEndSkipsLineTerminators then
        val terminators = IRNodeData.Chars(CharSet.of(featureSet.lineTerminators.chars.toSeq*))
        val rest = IRNodeData.Repeat(IRNode(terminators), IRQuantifier.Unbounded(0, BacktrackStrategy.Greedy))
        IRNodeData.LookAhead(false, IRNodeData.Sequence(rest, IRNodeData.Assert(IRAssertKind.TextEnd)))
      else IRNodeData.Assert(IRAssertKind.ChompTextEnd(context.lineTerminators))
    // `\G` is the start of the search, and the checkers start the first search from the start of the input.
    case AssertKind.Sticky =>
      IRNodeData.Assert(if featureSet.matchLoop.isDefined then IRAssertKind.SearchBegin else IRAssertKind.TextBegin)
    case AssertKind.Cut                                                 => IRNodeData.ResetMatchStart
    case AssertKind.Boundary(Some(_)) | AssertKind.NonBoundary(Some(_)) =>
      IRNodeData.Unsupported(node.data)

  // Boost.Regex's `L` (`match_single_line`) makes `^` and `$` see no line even with `(?m)`.
  def buildCaret(): IRNodeData =
    if !featureSet.singleLine && (featureSet.caretIsLineBegin || context.multiline) then
      IRNodeData.Assert(IRAssertKind.LineBegin(context.lineTerminators, featureSet.lineBeginAtEnd))
    else IRNodeData.Assert(IRAssertKind.TextBegin)

  def buildDollar(): IRNodeData =
    if !featureSet.singleLine && (featureSet.dollarIsLineEnd || context.multiline) then
      IRNodeData.Assert(IRAssertKind.LineEnd(context.lineTerminators))
    else if featureSet.dollarIsChompTextEnd then IRNodeData.Assert(IRAssertKind.ChompTextEnd(context.lineTerminators))
    else IRNodeData.Assert(IRAssertKind.TextEnd)

  /** Builds within a group, where the inline flags inside do not leak out. */
  def scoped[A](x: => A): A =
    val saved = context
    try x
    finally context = saved
