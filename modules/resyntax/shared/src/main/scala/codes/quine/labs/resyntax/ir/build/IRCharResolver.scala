package codes.quine.labs.resyntax.ir
package build

import scala.annotation.tailrec
import scala.collection.mutable

import codes.quine.labs.resyntax.ast.BackslashKind
import codes.quine.labs.resyntax.ast.BacktrackStrategy
import codes.quine.labs.resyntax.ast.ClassItemData
import codes.quine.labs.resyntax.ast.EscapeClassKind
import codes.quine.labs.resyntax.ast.EscapeStyle
import codes.quine.labs.resyntax.ast.ExtendedClassItem
import codes.quine.labs.resyntax.ast.ExtendedClassOperatorKind
import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.Quantifier
import codes.quine.labs.resyntax.ast.QuoteLiteral
import codes.quine.labs.resyntax.ast.SourceLocation
import codes.quine.labs.resyntax.ast.SyntaxNode
import codes.quine.labs.resyntax.charset.CaseMapping
import codes.quine.labs.resyntax.charset.CharSet
import codes.quine.labs.resyntax.charset.ClassSet
import codes.quine.labs.resyntax.charset.FullCaseFolding
import codes.quine.labs.resyntax.charset.PropertyTable
import codes.quine.labs.resyntax.charset.UChar
import codes.quine.labs.resyntax.charset.UString
import codes.quine.labs.resyntax.charset.UTF16Encoding
import codes.quine.labs.resyntax.charset.UTF8Encoding
import codes.quine.labs.resyntax.charset.UnitMode
import codes.quine.labs.resyntax.dialect.LineTerminatorSet
import codes.quine.labs.resyntax.ir.build.IRCharResolver.*

/** IRCharResolver resolves character-level nodes (literals, `.`, escapes and classes) into character sets of the
  * universe of the mode, which has the characters of the input.
  *
  * With `perlUnicodeRules`, a Perl pattern uses Unicode rules even under `/d` (a UTF-8 pattern, or one with a code
  * point above `U+00FF`, `\p{...}`, `\N{...}`, `\b{...}` or an extended bracketed character class). With
  * `readsSourceBytes`, the engine reads the source by its UTF-8 bytes, so a non-ASCII character written in the source
  * is its bytes.
  *
  * `charFlagsOf` gives the flags at a character-level node, which an extended class interpolated in another uses.
  */
private[build] final class IRCharResolver(
    featureSet: IRFeatureSet,
    mode: UnitMode,
    perlUnicodeRules: Boolean,
    readsSourceBytes: Boolean,
    charFlagsOf: SyntaxNode => Option[IRCharFlagSet]
):

  private val universe = mode.universe

  private val classes = IRClassLookup.from(featureSet.classLookupKind, mode, perlUnicodeRules)

  /** Whether Ruby's byte escapes (e.g. `\xC3\xA9`) are the bytes of a UTF-8 character. */
  val readsByteEscapesAsUTF8: Boolean = featureSet.readsByteEscapesAsUTF8 && mode.isCodePoint

  private def perlNative(flags: IRCharFlagSet): Boolean =
    featureSet.hasNativeString &&
      (flags.charset == IRCharset.Default && !perlUnicodeRules || flags.charset == IRCharset.Locale)

  def equivalence(flags: IRCharFlagSet): IRCaseEquivalence =
    determineCaseEquivalence(featureSet.caseEquivalenceKind, mode, flags, perlNative(flags))

  /** Resolves a back-reference to the captures of the indices at the flags, which decide how it compares the capture
    * with the input.
    *
    * Perl's `/d` rules there are `/u` with a reason to use Unicode rules, and otherwise the rules of a native string.
    */
  def backReference(indices: Seq[Int], flags: IRCharFlagSet): IRNodeData =
    val referenceFlags =
      if featureSet.hasNativeString && flags.charset == IRCharset.Default && perlUnicodeRules then
        flags.copy(charset = IRCharset.Unicode)
      else flags
    IRNodeData.BackReference(
      indices,
      determineBackReferenceCaseEquivalence(featureSet.caseEquivalenceKind, mode, referenceFlags),
      determineBackReferenceFolding(featureSet.multiCharFoldingKind, mode, referenceFlags)
    )

  /** Returns the word characters of `\b` and `\B` at the flags. */
  def wordSet(flags: IRCharFlagSet): CharSet = classes.boundaryWord(flags).intersect(universe)

  /** Returns the marks that `\b` and `\B` take as word characters after a base at the flags, if any. */
  def wordMarks(flags: IRCharFlagSet): Option[IRWordMarkSet] =
    classes
      .wordMarks(flags)
      .map: marks =>
        IRWordMarkSet(
          marks.marks.intersect(universe),
          marks.extenders.intersect(universe),
          marks.bases.intersect(universe)
        )

  /** Checks whether the node is literal characters, which [[literals]] resolves with the others of its part. */
  def isLiteral(node: NodeData): Boolean = node match
    case NodeData.Literal(_) | NodeData.ByteLiteral(_) | NodeData.UnicodeList(_) | NodeData.Expansion(_) => true
    case NodeData.Backslash(_: BackslashKind.BackslashValue)                                             => true
    case _                                                                                               => false

  /** Returns the literal characters of a node that [[isLiteral]] accepts: the escapes of Ruby's `\u{...}`, the literals
    * of Perl's expansion of a character, or the node itself.
    */
  def atomsOf(node: NodeData): Seq[NodeData] = node match
    case NodeData.UnicodeList(nodes) => nodes
    case NodeData.Expansion(nodes)   => nodes
    case _                           => Seq(node)

  /** Returns the literal node under the repeats of the node, which repeat its last character (e.g. `\xA9` of `é{2}*` in
    * a source read by its bytes), and the repeats from the inner one, if the node is them.
    */
  def literalRepeat(node: SyntaxNode): Option[(SyntaxNode, List[(SyntaxNode, Quantifier)])] =
    @tailrec def loop(
        current: SyntaxNode,
        repeats: List[(SyntaxNode, Quantifier)]
    ): Option[(SyntaxNode, List[(SyntaxNode, Quantifier)])] =
      current.data match
        case NodeData.Repeat(_, quantifier) => loop(current.child(0), (current, quantifier) :: repeats)
        case data                           => Option.when(repeats.nonEmpty && isLiteral(data))((current, repeats))

    loop(node, Nil)

  /** Returns the bytes of a character written in a source read by its bytes, if the node is one above ASCII (e.g. the
    * two bytes of `é`).
    */
  def sourceBytes(node: NodeData): Option[Seq[Int]] = node match
    case NodeData.Literal(value) if readsSourceBytes && value >= 0x80 => Some(UTF8Encoding.encode(value))
    case NodeData.Backslash(BackslashKind.Unknown(value)) if readsSourceBytes && value >= 0x80 =>
      Some(UTF8Encoding.encode(value))
    case NodeData.ByteLiteral(bytes)                              => Some(bytes)
    case NodeData.Backslash(BackslashKind.ControlBytes(_, bytes)) => Some(bytes)
    case _                                                        => None

  /** Returns the byte of Ruby's byte escape (e.g. `0xA9` of `\xA9`), if the node is one. */
  def rubyByteOf(node: NodeData): Option[Int] = node match
    case NodeData.Backslash(BackslashKind.Escape(style, value)) if isRubyByte(style, value) => Some(value)
    case _                                                                                  => None

  def resolve(node: SyntaxNode, flags: IRCharFlagSet): IRNodeData =
    try
      node.data match
        case NodeData.Dot()                                      => dot(flags)
        case NodeData.Class(invert, _)                           => klass(invert, node.child(0), flags, node.loc)
        case NodeData.ExtendedClass(_)                           => chars(extendedClass(node.child(0), flags))
        case NodeData.Backslash(BackslashKind.EscapeClass(kind)) =>
          val data = escapeClass(kind, flags, node.loc)
          if isProperty(kind) then withRubyFoldings(data, flags, node.loc) else data
        case data => sequenceOf(literals(atomsOf(data).map((_, node.loc, flags))))
    catch case _: NotModeledException => IRNodeData.Unsupported(node.data)

  // ---------------------------------------------------------------------------------------------------------------
  // Literals

  /** Resolves a part, which is literal characters in a row, together.
    *
    * Ruby's UTF-8 bytes by escapes (e.g. `\xC3\xA9`) are one character there. Case-insensitivity is the dialect's
    * one-to-one case equivalence, and Ruby's and Perl's simple multi-character folding of literals (e.g. `ß` and `ss`,
    * see [[foldPart]]).
    */
  def literals(part: Seq[(NodeData, SourceLocation, IRCharFlagSet)]): Seq[IRNode] =
    val lits = mutable.ArrayBuffer.empty[Lit]
    for (node, loc, flags) <- part do
      node match
        case NodeData.Literal(value) =>
          lits += sourceLit(value, flags, loc)
        case NodeData.ByteLiteral(bytes) =>
          lits ++= bytes.map(Lit(_, None, flags, loc))
        case NodeData.Backslash(BackslashKind.ControlBytes(_, bytes)) =>
          lits ++= bytes.map(Lit(_, None, flags, loc))
        case NodeData.Backslash(BackslashKind.Unknown(value)) =>
          lits += sourceLit(value, flags, loc)
        case NodeData.Backslash(BackslashKind.Escape(style, value)) =>
          lits += Lit(escapeValue(style, value, flags), Some(style), flags, loc)
        // A part has only the atoms of the nodes that `isLiteral` accepts.
        // $COVERAGE-OFF$
        case data => throw new IllegalArgumentException(s"Not a literal: $data")
      // $COVERAGE-ON$
    val merged =
      if readsByteEscapesAsUTF8 then mergeRubyBytes(lits.toIndexedSeq)
      else if featureSet.joinsLiteralsAsUTF16 && mode == UnitMode.UTF16CodePoint then
        mergeSurrogatePairs(lits.toIndexedSeq)
      else lits.toIndexedSeq
    val units = merged.flatMap: lit =>
      unitsOf(lit) match
        case Seq() => Seq(lit.copy(value = NoUnit))
        case us    => us.map(u => lit.copy(value = u))
    resolveUnits(units)

  /** Resolves the units of a part, where the ones in a row under the same flags fold together. */
  private def resolveUnits(units: IndexedSeq[Lit]): Seq[IRNode] =
    val out = Seq.newBuilder[IRNode]
    var i = 0
    while i < units.length do
      if foldsMultiChar(units(i)) then
        var j = i
        while j < units.length && foldsMultiChar(units(j)) && units(j).flags == units(i).flags do j += 1
        out ++= foldPart(units.slice(i, j))
        i = j
      else
        out += closed(units(i))
        i += 1
    out.result()

  /** Returns the widths of the alternatives that Ruby makes of a class matching the foldings of its characters (e.g.
    * `[ßx]` is `[ßẞx]|ss|ss`), or `None` for another node, which decide whether Ruby accepts a look-behind.
    *
    * Onigmo reads a class of one character as a literal (e.g. `[ß]` is as wide as `ss`).
    */
  def rubyClassWidths(node: SyntaxNode, flags: IRCharFlagSet): Option[Seq[Int]] =
    if !rubyFolds(flags) then return None
    val set = node.data match
      case NodeData.Class(false, item) =>
        given ClassLocations = ClassLocations(node.child(0), node.loc)
        Option.when(classItem(item, flags.copy(ignoreCase = false)).chars.intersect(universe).size != 1):
          classItem(item, flags).chars
      case NodeData.Backslash(BackslashKind.EscapeClass(kind)) if isProperty(kind) =>
        Some(escapeClassSet(kind, flags, node.loc, inClass = false).chars)
      case _ => None
    set.map(s => rubyFoldings(s.intersect(universe))).filter(_.nonEmpty).map(keys => 1 +: keys.map(_.length))

  /** Returns the literal of a character written in the source, which is its bytes for a source read by its bytes. */
  private def sourceLit(value: Int, flags: IRCharFlagSet, loc: SourceLocation): Lit =
    Lit(value, None, flags, loc, bytes = readsSourceBytes)

  private def closed(u: Lit): IRNode =
    if u.value == NoUnit then IRNode(IRNodeData.Chars(CharSet.empty), u.loc)
    else IRNode(IRNodeData.Chars(equivalence(u.flags).closure(CharSet.single(u.value)).intersect(universe)), u.loc)

  /** Returns the value of an escape, where python-regex masks an octal escape (e.g. `\777`) to a byte under `a` and `L`
    * and in a bytes pattern.
    */
  private def escapeValue(style: EscapeStyle, value: Int, flags: IRCharFlagSet): Int =
    val isByteCharset = !mode.isCodePoint || (flags.charset match
      case _: IRCharset.ASCII | IRCharset.Locale => true
      case _                                     => false)
    if featureSet.masksOctalEscapeByCharset && style == EscapeStyle.BareOctal && isByteCharset then value & 0xff
    else value

  /** Whether characters match their foldings to several characters under the flags. */
  private def foldsMulti(flags: IRCharFlagSet): Boolean =
    flags.ignoreCase && flags.fullCaseFolding && featureSet.multiCharFoldingKind.foldsIn(mode)

  /** Returns the full case folding of a character in the dialect, which may keep `İ` (U+0130) as it is. */
  private def fullFolding(c: Int): UString =
    if c == DottedCapitalI && !featureSet.multiCharFoldingKind.foldsDottedCapitalI then UString(c)
    else FullCaseFolding(c)

  /** Whether a literal takes part in Ruby's and Perl's multi-character case folding. */
  private def foldsMultiChar(u: Lit): Boolean =
    val kind = featureSet.multiCharFoldingKind
    foldsMulti(u.flags) && u.value != NoUnit && (u.escape.isEmpty || u.value >= 0x80 || kind.foldsASCIIEscapes)

  /** Resolves a part with the multi-character case folding of Ruby and Perl.
    *
    * A literal folded to several characters (e.g. `ß` to `ss`) also matches them, and literals in a row folded to the
    * folding of a character (e.g. `ss`) also match the character; both are alternations, longest first. Folds across
    * literal boundaries, classes, groups or quantifiers are not reproduced.
    */
  private def foldPart(units: IndexedSeq[Lit]): Seq[IRNode] =
    val flags = units.head.flags
    val eq = equivalence(flags)
    val native = perlNative(flags)
    // Perl's `aa` forbids a non-ASCII character to match a folding with ASCII characters (e.g. `ß` and `ss`), and `l` one with characters below `U+0100`.
    val minFoldedValue =
      if flags.caselessRestrict then 0x80
      else if featureSet.multiCharFoldingKind.isRestrictedByCharset && flags.charset == IRCharset.Locale then 0x100
      else 0
    val folded = mutable.ArrayBuffer.empty[(Int, Int)]
    for (u, i) <- units.zipWithIndex; c <- fullFolding(u.value).iterator do folded += ((c, i))
    def char(i: Int, loc: SourceLocation): IRNode =
      IRNode(IRNodeData.Chars(eq.closure(CharSet.single(folded(i)._1))), loc)

    val occurrences = for
      i <- folded.indices
      (key, set) <- multiFoldings
      if key.iterator.forall(_ >= minFoldedValue)
      if i + key.length <= folded.length && (0 until key.length).forall(k => folded(i + k)._1 == key(k))
      // A key must start and end at literal boundaries.
      if (i == 0 || folded(i - 1)._2 != folded(i)._2) &&
        (i + key.length == folded.length || folded(i + key.length)._2 != folded(i + key.length - 1)._2)
      if featureSet.multiCharFoldingKind.joinsMultiCharFoldings ||
        folded(i)._2 == folded(i + key.length - 1)._2 ||
        folded(i + key.length - 1)._2 - folded(i)._2 + 1 == key.length
      // A native string under Perl's `/d` has no character to match a Latin-1 character's folding (e.g. `\xDF`).
      chars = (if native then set.diff(IRClassLookup.Latin1) else set).diff(unfoldedChars).intersect(universe)
      if chars.nonEmpty
    yield (i, key.length, chars)
    if occurrences.size > MaxMultiFoldings then
      throw new MultiFoldingLimitException(MaxMultiFoldings, units.head.loc.start)
    if occurrences.isEmpty then units.map(closed)
    else
      val lastStart = folded.indexWhere(_._2 == units.length - 1)
      val isLastTwice =
        featureSet.multiCharFoldingKind.matchesLastLiteralTwice && isLastFoldedApart(units.map(_.value))
      val cuts = (0 to folded.length).filter(p => !occurrences.exists((s, len, _) => s < p && p < s + len))
      val out = Seq.newBuilder[IRNode]
      for Seq(from, until) <- cuts.sliding(2) do
        val inside = occurrences.filter((s, _, _) => from <= s && s < until)
        val loc = SourceLocation(units(folded(from)._2).loc.start, units(folded(until - 1)._2).loc.end)
        if inside.isEmpty then for k <- folded.slice(from, until).map(_._2).distinct do out += closed(units(k))
        else
          def alternatives(i: Int): Seq[IRNode] =
            if i == until then Seq.empty
            else
              val single = char(i, loc) +: alternatives(i + 1)
              val multi = inside.collect:
                case (s, len, set) if s == i =>
                  IRNode(IRNodeData.Chars(set), loc) +: alternatives(i + len)
              val simple = Option.when(isLastTwice && i == lastStart)(Seq(closed(units.last)))
              if multi.isEmpty then single
              else
                val nodes = (simple ++: single +: multi).map(seq => IRNode(sequenceOf(seq), loc))
                Seq(IRNode(IRNodeData.Disjunction(nodes), loc))

          out ++= alternatives(from)
      out.result()

  /** Whether python-regex folds the last character of a run of literals to several characters apart from the others. */
  private def isLastFoldedApart(values: IndexedSeq[Int]): Boolean =
    // python-regex slices the literals by the positions in their folding, where `İ` is two characters, though it folds `İ` to itself elsewhere.
    val folded = values.flatMap(FullCaseFolding(_).iterator)
    val last = values.length - 1
    val ranges = for
      i <- folded.indices
      (key, set) <- multiFoldings
      if set.diff(unfoldedChars).nonEmpty && folded.startsWith(key.iterator.toSeq, i)
    yield (i, i + key.length)
    fullFolding(values.last).length > 1 &&
    ranges.exists((start, _) => start == last) &&
    !ranges.exists((start, end) => start < last && last <= end)

  /** Decodes Ruby's byte escapes (e.g. `\xC3\xA9`) of a UTF-8 regexp into code points.
    *
    * Onigmo reads them as the bytes of a multibyte character, and rejects an invalid sequence.
    */
  private def mergeRubyBytes(lits: IndexedSeq[Lit]): IndexedSeq[Lit] =
    val out = mutable.ArrayBuffer.empty[Lit]
    var i = 0
    while i < lits.length do
      val lit = lits(i)
      if isRubyByteLit(lit) then
        val n = UTF8Encoding.sequenceLength(lit.value)
        if n < 2 || i + n > lits.length || !lits
            .slice(i + 1, i + n)
            .forall(l => isRubyByteLit(l) && UTF8Encoding.isContinuation(l.value))
        then throw new IRBuildingException("Invalid multibyte escape", lit.loc)
        val c = UTF8Encoding.decode(lits.slice(i, i + n).map(_.value))
        if UTF16Encoding.isSurrogate(c) then throw new IRBuildingException("Invalid multibyte escape", lit.loc)
        out += lit.copy(value = c, loc = SourceLocation(lit.loc.start, lits(i + n - 1).loc.end))
        i += n
      else
        out += lit
        i += 1
    out.toIndexedSeq

  private def isRubyByteLit(lit: Lit): Boolean = lit.escape.exists(isRubyByte(_, lit.value))

  /** Joins a high surrogate and a low surrogate in a row into a pair, as ICU's UTF-16 string of the literals has them
    * (e.g. `\x{D83D}\x{DE00}` matches `😀`).
    */
  private def mergeSurrogatePairs(lits: IndexedSeq[Lit]): IndexedSeq[Lit] =
    val out = mutable.ArrayBuffer.empty[Lit]
    var i = 0
    while i < lits.length do
      val lit = lits(i)
      if i + 1 < lits.length && UTF16Encoding.isHighSurrogate(lit.value) &&
        UTF16Encoding.isLowSurrogate(lits(i + 1).value)
      then
        val pair = UTF16Encoding.decodeSurrogatePair(lit.value, lits(i + 1).value)
        out += lit.copy(value = pair, loc = SourceLocation(lit.loc.start, lits(i + 1).loc.end))
        i += 2
      else
        out += lit
        i += 1
    out.toIndexedSeq

  /** The characters that the dialect does not fold to several characters (e.g. `İ` in python-regex). */
  private val unfoldedChars: CharSet =
    if featureSet.multiCharFoldingKind.foldsDottedCapitalI then CharSet.empty else CharSet.single(DottedCapitalI)

  private def unitsOf(lit: Lit): Seq[UChar] = mode match
    case UnitMode.UTF16CodePoint | UnitMode.CodePoint | UnitMode.ScalarValue => Seq(lit.value)
    case UnitMode.UTF16                                                      => UTF16Encoding.encode(lit.value)
    case UnitMode.Byte                                                       =>
      if lit.bytes && lit.value >= 0x80 then UTF8Encoding.encode(lit.value)
      // A character of the source is a byte or its bytes, so only an escape can be above `0xFF`.
      else if lit.value <= 0xff then Seq(lit.value)
      // Perl makes the pattern UTF-8 for it, and python-regex reads the escape (e.g. `\u0100`), and it never matches.
      else if featureSet.hasNativeString || featureSet.allowsWideEscapeInByteMode then Seq.empty
      // The parsers of the other dialects reject a code point above `0xFF` in byte mode.
      // $COVERAGE-OFF$
      else throw new IllegalArgumentException(s"Character value is too large in byte mode: ${lit.value}")
    // $COVERAGE-ON$

  // ---------------------------------------------------------------------------------------------------------------
  // Dot and escape classes

  private def chars(set: CharSet): IRNodeData = IRNodeData.Chars(set.intersect(universe))

  private def complement(set: CharSet): IRNodeData = IRNodeData.Chars(set.complement(universe))

  private def dot(flags: IRCharFlagSet): IRNodeData =
    // ICU's `.` with `s` reads `\r\n` as one character, and does not backtrack into it, so a character alone does not end between `\r` and `\n`.
    if flags.dotAll && featureSet.dotAllMatchesCRLF then
      IRNodeData.Disjunction(
        IRNodeData.Sequence(chars(CharSet.single(0x0d)), chars(CharSet.single(0x0a))),
        IRNodeData.Sequence(chars(universe), IRNodeData.Assert(IRAssertKind.NotBetweenCRLF))
      )
    else if flags.dotAll then complement(dotExcluded)
    else
      val terminators = flags.lineTerminators
      val set = complement(CharSet.of(terminators.chars.toSeq*).union(dotExcluded))
      // PCRE's `(*CRLF)` makes `.` fail only at `\r` followed by `\n`.
      if terminators.crlf == LineTerminatorSet.CRLF.Sequence && !terminators.chars.contains(0x0d) then
        IRNodeData.Sequence(set, IRNodeData.Assert(IRAssertKind.NotBetweenCRLF))
      else set

  /** The characters that `.` never matches, which are NUL for Boost.Regex's `Z` (`match_not_dot_null`). */
  private def dotExcluded: CharSet = if featureSet.dotExcludesNull then CharSet.single(0) else CharSet.empty

  private def escapeClass(kind: EscapeClassKind, flags: IRCharFlagSet, loc: SourceLocation): IRNodeData = kind match
    case EscapeClassKind.GeneralNewline =>
      val set =
        if flags.bsrAnyCRLF then CharSet.of(0x0a, 0x0d)
        else if featureSet.hasASCIIGeneralNewline then CharSet.range(0x0a, 0x0d)
        else IRClassLookup.Vertical
      val alternatives = IRNodeData.Disjunction(
        IRNodeData.Sequence(chars(CharSet.single(0x0d)), chars(CharSet.single(0x0a))),
        chars(set)
      )
      // Java's `\R` backtracks into `\r` alone (`\R\n` matches `\r\n`), unlike the others.
      if featureSet.backtracksIntoGeneralNewline then alternatives else IRNodeData.Atomic(alternatives)
    case EscapeClassKind.NonNewline if featureSet.nonNewlineExcludesLineTerminators => dot(flags.copy(dotAll = false))
    case EscapeClassKind.GraphemeCluster                                            =>
      if featureSet.hasPCREGraphemeCluster then pcreGraphemeCluster
      else if featureSet.hasBoostRegexGraphemeCluster then boostRegexGraphemeCluster
      // python-regex's encodings other than Unicode have a boundary at every position.
      else if featureSet.hasCharsetGraphemeCluster && !isUnicodeCharset(flags) then chars(universe)
      else graphemeCluster
    case EscapeClassKind.CodeUnit if featureSet.readsCodeUnitAsDot => dot(flags)
    case _ => output(foldInput(escapeClassSet(kind, flags, loc, inClass = false), flags), flags)

  /** Whether the flags read characters by Unicode, not by ASCII or a locale (python-regex). */
  private def isUnicodeCharset(flags: IRCharFlagSet): Boolean =
    flags.charset match
      case IRCharset.Unicode => true
      case IRCharset.Default => mode.isCodePoint
      case _                 => false

  /** graphemeCluster is the IR of `\X`, which matches an extended grapheme cluster by the regular expression of UAX #29
    * (Table 1b) in an atomic group.
    *
    * It follows Unicode 18's GB9c, where a linker joins the consonant after it without a consonant before it (e.g.
    * U+094D U+0915).
    *
    * In byte mode, the bytes are Latin-1 characters.
    */
  private lazy val graphemeCluster: IRNodeData =
    import Grammar.*
    def incb(name: String): CharSet = PropertyTable.IndicConjunctBreak.value(name).get.set.intersect(universe)

    val extPict = PropertyTable.binary("Extended_Pictographic").get.set.intersect(universe)
    val control = gcb("Control", "CR", "LF")
    val ri = seq(c(gcb("RI")), c(gcb("RI")))
    val xpicto = seq(c(extPict), star(seq(star(c(gcb("Extend"))), c(gcb("ZWJ")), c(extPict))))
    def conjunct(linkers: CharSet): IRNode = seq(c(linkers), star(c(incb("Extend"))), c(incb("Consonant")))

    val core = alt(hangul, ri, xpicto, conjunct(incb("Linker")), c(control.complement(universe)))
    val postcore =
      star(alt(conjunct(incb("Linker").intersect(gcb("Extend"))), c(gcb("Extend", "ZWJ", "SpacingMark"))))
    val cluster = alt(seq(c(gcb("CR")), c(gcb("LF"))), c(control), seq(star(c(gcb("Prepend"))), core, postcore))
    // The engines take the longest cluster and do not backtrack into it.
    IRNodeData.Atomic(IRCharResolver.prune(cluster).getOrElse(IRNode(IRNodeData.Chars(CharSet.empty))))

  /** pcreGraphemeCluster is the IR of PCRE's `\X`, which matches an extended grapheme cluster by PCRE2's own rules
    * (`pcre2_extuni.c` of 10.49) in an atomic group.
    *
    * They differ from UAX #29: no GB9c, no extending character after a regional indicator or before an extended
    * pictographic after a prepend, and a pair of regional indicators at the start needs an even number of regional
    * indicators before it in the input, which a look-behind tests.
    */
  private lazy val pcreGraphemeCluster: IRNodeData =
    import Grammar.*
    val extPict = PropertyTable.binary("Extended_Pictographic").get.set.intersect(universe).intersect(gcb("Other"))
    val ri = c(gcb("RI"))
    val other = c(gcb("Other").diff(extPict))
    val extend = gcb("Extend", "ZWJ", "SpacingMark")
    val postcore = star(c(extend))
    val evenBefore = IRNode(
      IRNodeData.LookBehind(
        false,
        seq(IRNode(IRNodeData.LookBehind(true, ri)), star(seq(ri, ri)))
      )
    )
    val xpicto = seq(c(extPict), star(seq(star(c(gcb("Extend"))), c(gcb("ZWJ")), c(extPict))), postcore)
    val prepended = seq(
      plus(c(gcb("Prepend"))),
      alt(seq(hangul, postcore), seq(other, postcore), seq(ri, opt(ri)), postcore)
    )
    val cluster = alt(
      seq(c(gcb("CR")), c(gcb("LF"))),
      c(gcb("Control", "CR", "LF")),
      prepended,
      xpicto,
      seq(evenBefore, ri, ri),
      ri,
      seq(hangul, postcore),
      seq(other, postcore),
      plus(c(extend))
    )
    IRNodeData.Atomic(IRCharResolver.prune(cluster).getOrElse(IRNode(IRNodeData.Chars(CharSet.empty))))

  /** boostRegexGraphemeCluster is the IR of Boost.Regex's `\X`, which matches a character other than a combining
    * character and the combining characters after it, and does not backtrack into them.
    *
    * The combining characters are Boost.Regex's old table (e.g. U+0300 to U+0361), and no byte is one.
    */
  private lazy val boostRegexGraphemeCluster: IRNodeData =
    import Grammar.*
    if mode == UnitMode.Byte then chars(universe)
    else
      val combining = IRClassLookup.boostRegexCombining
      IRNodeData.Atomic(seq(c(combining.complement(universe)), star(c(combining))))

  private def gcb(names: String*): CharSet =
    CharSet.union(names.map(PropertyTable.GraphemeClusterBreak.value(_).get.set)).intersect(universe)

  private def hangul: IRNode =
    import Grammar.*
    val Seq(l, v, t, lv, lvt) = Seq("L", "V", "T", "LV", "LVT").map(n => c(gcb(n)))
    alt(seq(star(l), alt(plus(v), seq(lv, star(v)), lvt), star(t)), plus(l), plus(t))

  private def escapeClassSet(
      kind: EscapeClassKind,
      flags: IRCharFlagSet,
      loc: SourceLocation,
      inClass: Boolean
  ): ClassSet =
    def set(s: CharSet): ClassSet = ClassSet(s.intersect(universe))

    def not(s: CharSet): ClassSet = ClassSet(s.complement(universe))

    kind match
      case EscapeClassKind.Digit         => set(classes.digit(flags))
      case EscapeClassKind.NonDigit      => not(classes.digit(flags))
      case EscapeClassKind.Space         => set(classes.space(flags))
      case EscapeClassKind.NonSpace      => not(classes.space(flags))
      case EscapeClassKind.Word          => set(classes.word(flags))
      case EscapeClassKind.NonWord       => not(classes.word(flags))
      case EscapeClassKind.Horizontal    => set(classes.horizontal)
      case EscapeClassKind.POSIXBlank    => set(classes.blank(flags))
      case EscapeClassKind.NonHorizontal => not(classes.horizontal)
      case EscapeClassKind.Vertical      => set(classes.vertical)
      case EscapeClassKind.NonVertical   => not(classes.vertical)
      case EscapeClassKind.HexDigit      => set(classes.hexDigit)
      case EscapeClassKind.NonHexDigit   => not(classes.hexDigit)
      // Boost.Regex's `\l` and `\u` are its class names `l` and `u`.
      case EscapeClassKind.Lower      => property("l", None, false, flags, loc, inClass)
      case EscapeClassKind.NonLower   => property("l", None, true, flags, loc, inClass)
      case EscapeClassKind.Upper      => property("u", None, false, flags, loc, inClass)
      case EscapeClassKind.NonUpper   => property("u", None, true, flags, loc, inClass)
      case EscapeClassKind.NonNewline => not(CharSet.single(0x0a))
      case EscapeClassKind.CodeUnit   =>
        if mode == UnitMode.Byte then set(universe) else throw new NotModeledException
      // Java and Python look up a Unicode name, which starts with a letter and has letters, digits, spaces and hyphens.
      case EscapeClassKind.CharName(name) if featureSet.validatesCharName && !isUnicodeNameLike(name) =>
        throw new IRBuildingException("Unknown character name", loc)
      case EscapeClassKind.GeneralNewline | EscapeClassKind.GraphemeCluster | EscapeClassKind.CharName(_) |
          EscapeClassKind.NamedList(_) =>
        throw new NotModeledException
      case EscapeClassKind.UnicodeProperty(name)             => property(name, None, false, flags, loc, inClass)
      case EscapeClassKind.UnicodeBareProperty(name)         => property(name, None, false, flags, loc, inClass)
      case EscapeClassKind.UnicodePropertyValue(name, value) => property(name, Some(value), false, flags, loc, inClass)
      case EscapeClassKind.NonUnicodeProperty(name)          => property(name, None, true, flags, loc, inClass)
      case EscapeClassKind.NonUnicodeBareProperty(name)      => property(name, None, true, flags, loc, inClass)
      case EscapeClassKind.NonUnicodePropertyValue(name, value) =>
        property(name, Some(value), true, flags, loc, inClass)
      case EscapeClassKind.QuoteSet(strings) =>
        val eq = equivalence(flags)
        val values = strings.map: s =>
          UString.from(s.map:
            case QuoteLiteral.QuoteValue(value)    => value
            case QuoteLiteral.QuoteBackslash(kind) => kind.value)
        val ss = if flags.ignoreCase then values.map(CaseMapping.SimpleFold(_)) else values
        val single = CharSet.of(ss.filter(_.length == 1).map(_(0))*)
        ClassSet(eq.closure(single), ss.filter(_.length != 1))

  private def property(
      name: String,
      value: Option[String],
      negated: Boolean,
      flags: IRCharFlagSet,
      loc: SourceLocation,
      inClass: Boolean
  ): ClassSet =
    // Python's parser rejects `\p`.
    // $COVERAGE-OFF$
    val kind = featureSet.propertyLookupKind.getOrElse(throw new IllegalArgumentException("No Unicode property"))
    // $COVERAGE-ON$
    IRPropertyLookup.lookup(kind, name, value, flags, mode) match
      case PropertyResult.Unknown              => throw new IRBuildingException("Unknown Unicode property name", loc)
      case PropertyResult.NotModeled           => throw new NotModeledException
      case PropertyResult.Found(set, caseKind) =>
        if negated && set.hasStrings then throw new IRBuildingException("Invalid property name", loc)
        val restricted = ClassSet(set.chars.intersect(universe), set.strings)
        if !flags.ignoreCase then if negated then ClassSet(restricted.chars.complement(universe)) else restricted
        else
          val eq = equivalence(flags)
          def complementIfNegated(chars: CharSet): ClassSet =
            ClassSet(if negated then chars.complement(universe) else chars)

          featureSet.caselessPropertyKind match
            case kind @ (IRCaselessPropertyKind.Unchanged | IRCaselessPropertyKind.CasedLetter |
                IRCaselessPropertyKind.CasedLetterAndCased) =>
              complementIfNegated(caseKind match
                case CaseKind.Category if kind != IRCaselessPropertyKind.Unchanged =>
                  IRPropertyLookup.gc("LC").intersect(universe)
                case CaseKind.Cased if kind == IRCaselessPropertyKind.CasedLetterAndCased =>
                  IRPropertyLookup.binary("Cased").intersect(universe)
                case _ => restricted.chars)
            case IRCaselessPropertyKind.Canonicalized if flags.unicodeSets =>
              val closed = ClassSet(eq.closure(restricted.chars), restricted.strings.map(CaseMapping.SimpleFold(_)))
              if negated then ClassSet(closed.chars.complement(universe)) else closed
            case IRCaselessPropertyKind.Canonicalized =>
              val chars = if negated then restricted.chars.complement(universe) else restricted.chars
              ClassSet(eq.closure(chars), restricted.strings)
            // Onigmo negates the property after closing it under case folding.
            case IRCaselessPropertyKind.ClosedBeforeNegation => complementIfNegated(eq.closure(restricted.chars))
            // python-regex tests the case variants of a character with a class, and the property itself out of one.
            case IRCaselessPropertyKind.ClosedInClass =>
              if inClass then complementIfNegated(eq.closure(restricted.chars))
              else
                complementIfNegated(caseKind match
                  case CaseKind.Replaced(set) => set.intersect(universe)
                  case _                      => restricted.chars)

  // ---------------------------------------------------------------------------------------------------------------
  // Classes

  private def klass(invert: Boolean, node: SyntaxNode, flags: IRCharFlagSet, loc: SourceLocation): IRNodeData =
    given ClassLocations = ClassLocations(node, loc)
    val item = node.item
    item match
      // PCRE's `[[:<:]]` and `[[:>:]]` are the start and the end of a word (`\b(?=\w)` and `\b(?<=\w)`).
      // Boost.Regex ignores their negations (e.g. `[^[:<:]]` and `[[:^<:]]` are `[[:<:]]`).
      case ClassItemData.ClassPOSIX(negated, name @ ("<" | ">"))
          if featureSet.hasClassPOSIXWordBoundary &&
            (featureSet.ignoresClassPOSIXWordBoundaryNegation || !invert && !negated) =>
        val word = classes.word(flags).intersect(universe)
        val boundary = IRNodeData.Assert(IRAssertKind.WordBoundary(wordSet(flags)))
        val look =
          if name == "<" then IRNodeData.LookAhead(false, IRNodeData.Chars(word))
          else IRNodeData.LookBehind(false, IRNodeData.Chars(word))
        return IRNodeData.Sequence(boundary, look)
      case _ => ()
    if invert && flags.unicodeSets && mayContainStrings(item) then
      throw new IRBuildingException("Negated character class may contain strings", loc)
    if invert then output(negate(item, flags), flags)
    else if featureSet.multiCharFoldingKind.classFoldingKind == IRClassFoldingKind.Perl then perlClass(item, flags, loc)
    else if rubyFolds(flags) then withRubyFoldings(output(classItem(item, flags), flags), flags, loc)
    else if pythonRegexFolds(flags) then
      val members = classItem(item, flags.copy(ignoreCase = false)).chars
      withPythonRegexFoldings(classItem(item, flags).chars, members, flags, loc)
    else output(classItem(item, flags), flags)

  /** Whether Ruby matches a class under the flags with the foldings of its characters to several characters. */
  private def rubyFolds(flags: IRCharFlagSet): Boolean =
    featureSet.multiCharFoldingKind.classFoldingKind == IRClassFoldingKind.Ruby && foldsMulti(flags)

  /** Whether python-regex matches a class under the flags with the foldings of its characters to several characters. */
  private def pythonRegexFolds(flags: IRCharFlagSet): Boolean =
    featureSet.multiCharFoldingKind.classFoldingKind == IRClassFoldingKind.PythonRegex && foldsMulti(flags)

  /** Adds the distinct full case foldings of python-regex's class after the class, in the order of the characters (e.g.
    * `[ßẞx]` is `[ßẞx]|ss`).
    *
    * The foldings are of the characters folding to several characters that the class has without case-insensitivity
    * (`members`), and the class itself matches one character by the simple case folding (e.g. `[\P{Ll}]` is
    * `[\P{Ll}]|ss|...` by `ẞ`, though `ß` and `ẞ` are out of the case-insensitive `[\P{Ll}]`).
    */
  private def withPythonRegexFoldings(
      set: CharSet,
      members: CharSet,
      flags: IRCharFlagSet,
      loc: SourceLocation
  ): IRNodeData =
    val data = chars(set)
    val keys = multiFoldingChars.intersect(members).iterator.map(fullFolding).distinct.toSeq
    if keys.isEmpty then data
    else IRNodeData.Disjunction(IRNode(data, loc) +: keys.map(key => IRNode(resolveString(key, flags, loc), loc)))

  /** Adds the foldings of the characters of Ruby's class to several characters after the class, as Onigmo tries them
    * (e.g. `[ßx]` is `[ßẞx]|ss|ss`).
    */
  private def withRubyFoldings(data: IRNodeData, flags: IRCharFlagSet, loc: SourceLocation): IRNodeData =
    data match
      case IRNodeData.Chars(set) if rubyFolds(flags) =>
        rubyFoldings(set) match
          case Seq() => data
          case keys  =>
            val strings = keys.map(key => IRNode(resolveString(key, flags, loc), loc))
            IRNodeData.Disjunction(IRNode(data, loc) +: strings)
      case _ => data

  /** Returns the foldings to several characters of the characters of a Ruby class, one for each character, in the order
    * of Onigmo's tables: by the length, and then by the folding.
    */
  private def rubyFoldings(set: CharSet): Seq[UString] =
    for
      (key, folded) <- rubyMultiFoldings
      _ <- folded.intersect(set).iterator.toSeq
    yield key

  /** Resolves Perl's class, which matches a sequence as an alternative (e.g. `[\N{U+41.42}x]` is `AB|[x]`), and under
    * `i`, the characters folded to several characters as their foldings (e.g. `[ßx]` is `ss|[x]`).
    *
    * Perl folds a character, an escape or a range of one character, but not a range, a POSIX class or a property. It
    * tries the foldings and the sequences first, the longest first and the latest first among the same length, and the
    * same one as many times as the class has it (e.g. `[\N{U+41.42}\N{U+41.42}x]` is `AB|AB|[x]`).
    */
  private def perlClass(item: ClassItemData, flags: IRCharFlagSet, loc: SourceLocation)(using
      ClassLocations
  ): IRNodeData =
    val parts = perlClassParts(item)
    val keys = parts.map:
      case (first: Int, last: Int) if first == last && foldsMulti(flags) => perlMultiFolding(first, flags)
      case ClassItemData.ClassNamedSequence(values)                      => Some(UString.from(values.map(_.value)))
      case _                                                             => None
    if keys.forall(_.isEmpty) then output(classItem(item, flags), flags)
    else
      val strings = keys.zipWithIndex
        .collect { case (Some(key), i) => (key, i) }
        .sortBy((key, i) => (-key.length, -i))
        .map((key, _) => IRNode(resolveString(key, flags, loc), loc))
      val rest = parts
        .zip(keys)
        .collect:
          case ((first: Int, last: Int), None) =>
            ClassSet(equivalence(flags).closeRange(CharSet.range(first, last).intersect(universe)))
          case (item: ClassItemData, None) => classItem(item, flags)
      val others = Option.when(rest.nonEmpty)(IRNode(output(rest.reduce(_.union(_)), flags), loc))
      strings ++ others match
        case Seq(node) => node.data
        case nodes     => IRNodeData.Disjunction(nodes)

  /** Returns the parts of an item of Perl's class, which are the first and last values of a range or of a character by
    * itself, or another item, where a character of a source read by its bytes is its bytes (e.g. `[ß]` is
    * `[\xC3\x9F]`).
    */
  private def perlClassParts(item: ClassItemData): Seq[(Int, Int) | ClassItemData] = item match
    case ClassItemData.ClassUnion(items)       => items.flatMap(perlClassParts)
    case ClassItemData.ClassExpansion(items)   => items.flatMap(perlClassParts)
    case value: ClassItemData.ClassValue       => writtenUnits(value).map(u => (u, u))
    case ClassItemData.ClassRange(begin, end)  => perlRangeParts(begin, end)
    case ClassItemData.ClassRangeChain(values) => values.zip(values.tail).flatMap(perlRangeParts(_, _))
    case _                                     => Seq(item)

  private def perlRangeParts(begin: ClassItemData.ClassValue, end: ClassItemData.ClassValue): Seq[(Int, Int)] =
    val (b, e) = (writtenUnits(begin), writtenUnits(end))
    (b.init ++ e.tail).map(u => (u, u)) :+ (b.last, e.head)

  /** Returns the values of a value in a class, which are the bytes of a character of a source read by its bytes. */
  private def writtenUnits(value: ClassItemData.ClassValue): Seq[Int] = value match
    case ClassItemData.ClassLiteral(v) if readsSourceBytes && v >= 0x80 => UTF8Encoding.encode(v)
    case ClassItemData.ClassBackslashValue(BackslashKind.Unknown(v)) if readsSourceBytes && v >= 0x80 =>
      UTF8Encoding.encode(v)
    case _ => Seq(value.value)

  /** Returns the values that an item of Perl's class has by themselves, which Perl folds to several characters, and its
    * sequences.
    */
  def perlClassStrings(item: ClassItemData): Seq[UString] =
    perlClassParts(item).collect:
      case (first: Int, last: Int) if first == last => UString(first)
      case ClassItemData.ClassNamedSequence(values) => UString.from(values.map(_.value))

  /** Returns the folding of a character that Perl matches in a class under the flags (e.g. `ss` of `ß`).
    *
    * A native string under `/d`, a folding with a character below `U+0100` under `l`, and a folding with ASCII
    * characters under `aa` do not match it.
    */
  private def perlMultiFolding(value: Int, flags: IRCharFlagSet): Option[UString] =
    multiFolding(value).filter: key =>
      val hasASCII = key.iterator.exists(_ < 0x80)
      flags.charset match
        case IRCharset.Default  => !perlNative(flags)
        case IRCharset.Unicode  => true
        case IRCharset.Locale   => key.iterator.forall(_ >= 0x100)
        case _: IRCharset.ASCII => !(flags.caselessRestrict && hasASCII)

  /** Resolves a folding or a sequence as a part, which is how Ruby and Perl match it. */
  private def resolveString(string: UString, flags: IRCharFlagSet, loc: SourceLocation): IRNodeData =
    sequenceOf(resolveUnits(string.iterator.map(c => Lit(c, None, flags, loc)).toIndexedSeq))

  private def negate(item: ClassItemData, flags: IRCharFlagSet)(using ClassLocations): ClassSet = item match
    // .NET's `[^a-z-[aeiou]]` negates the base before the subtraction.
    case ClassItemData.ClassDiff(left, right) if featureSet.negatesClassBeforeSubtraction =>
      ClassSet(classItem(left, flags).chars.complement(universe)).diff(classItem(right, flags))
    case _ => ClassSet(classItem(item, flags).chars.complement(universe))

  private def output(set: ClassSet, flags: IRCharFlagSet): IRNodeData =
    val chars = set.chars.intersect(universe)
    val eq = equivalence(flags)
    val strings = set.strings.toSeq
    if strings.isEmpty then IRNodeData.Chars(chars)
    else if !flags.ignoreCase then IRNodeData.Strings(ClassSet(chars, strings))
    else
      // Case-insensitive strings match by characters, so they are alternatives of character sequences.
      val alternatives = strings
        .sortBy(-_.length)
        .map: s =>
          IRNode(sequenceOf(s.iterator.map(c => IRNode(IRNodeData.Chars(eq.closure(CharSet.single(c))))).toSeq))
      IRNodeData.Disjunction(if chars.isEmpty then alternatives else alternatives :+ IRNode(IRNodeData.Chars(chars)))

  private def classItem(item: ClassItemData, flags: IRCharFlagSet)(using locs: ClassLocations): ClassSet =
    item match
      case ClassItemData.ClassUnion(items)               => classUnion(items, flags)
      case ClassItemData.ClassExplicitUnion(left, right) => classUnion(Seq(left, right), flags)
      case ClassItemData.ClassUnicodeList(items)         => classUnion(items, flags)
      case ClassItemData.ClassExpansion(items)           => classUnion(items, flags)
      // `perlClass` takes the sequences of a class out.
      // $COVERAGE-OFF$
      case ClassItemData.ClassNamedSequence(_) => sys.error("unreachable")
      // $COVERAGE-ON$
      case ClassItemData.ClassIntersection(left, right) => classItem(left, flags).intersect(classItem(right, flags))
      // ICU's `&` and `-` before a nested class are an intersection and a difference.
      case ClassItemData.ClassNestIntersection(left, right) => classItem(left, flags).intersect(classItem(right, flags))
      case ClassItemData.ClassDiff(left, right)             => classItem(left, flags).diff(classItem(right, flags))
      case ClassItemData.ClassNestDiff(left, right)         => classItem(left, flags).diff(classItem(right, flags))
      case ClassItemData.ClassSymmetricDiff(left, right)    =>
        val l = classItem(left, flags)
        val r = classItem(right, flags)
        l.diff(r).union(r.diff(l))
      case ClassItemData.ClassNest(invert, inner) =>
        if invert && flags.unicodeSets && mayContainStrings(inner) then
          throw new IRBuildingException("Negated character class may contain strings", locs(item))
        if invert then negate(inner, flags) else classItem(inner, flags)
      // ICU's and Boost.Regex's `[:name:]` is a property, the same as `\p{name}`.
      case ClassItemData.ClassPOSIX(invert, name) if featureSet.hasPropertyClassPOSIX =>
        foldInput(property(name, None, invert, flags, locs(item), inClass = true), flags)
      case ClassItemData.ClassPOSIX(invert, name) =>
        val set = posix(name, flags, locs(item))
        if invert then ClassSet(set.complement(universe)) else ClassSet(set)
      case ClassItemData.ClassRange(begin, end)  => range(begin, end, flags, locs(item))
      case ClassItemData.ClassRangeChain(values) =>
        values.zip(values.tail).map(range(_, _, flags, locs(item))).reduce(_.union(_))
      // .NET's `e` adds `\d`, `\s` and `\w` to a class as ranges, which `i` closes as the other ranges (e.g. `[\W]`
      // matches `k` for U+212A).
      case ClassItemData.ClassBackslashClass(
            kind @ (EscapeClassKind.Digit | EscapeClassKind.NonDigit | EscapeClassKind.Space |
            EscapeClassKind.NonSpace | EscapeClassKind.Word | EscapeClassKind.NonWord)
          ) if flags.ignoreCase && featureSet.closesCaselessClassEscape =>
        ClassSet(equivalence(flags).closure(escapeClassSet(kind, flags, locs(item), inClass = true).chars))
      case ClassItemData.ClassBackslashClass(kind) =>
        foldInput(escapeClassSet(kind, flags, locs(item), inClass = true), flags)
      // POSIX's collating elements and equivalence classes depend on the locale's collation.
      case ClassItemData.ClassCollatingElement(_) | ClassItemData.ClassEquivalence(_) => throw new NotModeledException
      case value: ClassItemData.ClassValue if readsByteEscapesAsUTF8 && isRubyByteValue(value) =>
        throw new IRBuildingException("Invalid multibyte escape", locs(item))
      case value: ClassItemData.ClassValue => ClassSet(closeChars(valueUnits(value, flags, locs(item)), flags))

  /** Evaluates a union, where Ruby's byte escapes make characters (e.g. `[\xC3\xA9]` is `[é]`). */
  private def classUnion(items0: Seq[ClassItemData], flags: IRCharFlagSet)(using locs: ClassLocations): ClassSet =
    val items = flattenItems(items0)
    if !readsByteEscapesAsUTF8 then
      return items.foldLeft(ClassSet.empty)((set, item) => set.union(classItem(item, flags)))
    // Onigmo reads the bytes of a character as one also at a range endpoint (e.g. `[\xC3\xA0-\xC3\xA9]` is `[à-é]`).
    // The parser reads a range between bytes there (`\xA0-\xC3`), so the range is split at its hyphen and made again.
    val tokens = items.flatMap: item =>
      item match
        case ClassItemData.ClassRange(begin, end) if isRubyByteValue(begin) || isRubyByteValue(end) =>
          Seq(
            RubyClassToken.Value(classLit(begin, flags, locs(begin))),
            RubyClassToken.Hyphen,
            RubyClassToken.Value(classLit(end, flags, locs(end)))
          )
        case value: ClassItemData.ClassValue if isRubyByteValue(value) =>
          Seq(RubyClassToken.Value(classLit(value, flags, locs(item))))
        case _ => Seq(RubyClassToken.Other(item))
    val decoded = decodeRubyClassBytes(tokens)
    var result = ClassSet.empty
    var i = 0
    while i < decoded.length do
      decoded(i) match
        case RubyClassToken.Value(begin) if decoded.lift(i + 1).contains(RubyClassToken.Hyphen) =>
          val RubyClassToken.Value(end) = decoded(i + 2): @unchecked
          if begin.value > end.value then
            throw new IRBuildingException(
              "Range out of order in character class",
              SourceLocation(begin.loc.start, end.loc.end)
            )
          result = result.union(ClassSet(equivalence(flags).closeRange(CharSet.range(begin.value, end.value))))
          i += 3
        // A hyphen after a range is a character, as in `[a-c-e]`.
        case RubyClassToken.Hyphen =>
          result = result.union(ClassSet(closeChars(Seq('-'), flags)))
          i += 1
        case RubyClassToken.Value(lit) =>
          result = result.union(ClassSet(closeChars(Seq(lit.value), flags)))
          i += 1
        case RubyClassToken.Other(item) =>
          result = result.union(classItem(item, flags))
          i += 1
    result

  /** Decodes the byte escapes in a row of Ruby's class into code points. */
  private def decodeRubyClassBytes(tokens: Seq[RubyClassToken]): IndexedSeq[RubyClassToken] =
    val out = mutable.ArrayBuffer.empty[RubyClassToken]
    val lits = mutable.ArrayBuffer.empty[Lit]
    def flush(): Unit =
      out ++= mergeRubyBytes(lits.toIndexedSeq).map(RubyClassToken.Value(_))
      lits.clear()

    for token <- tokens do
      token match
        case RubyClassToken.Value(lit) => lits += lit
        case _                         =>
          flush()
          out += token
    flush()
    out.toIndexedSeq

  private def classLit(value: ClassItemData.ClassValue, flags: IRCharFlagSet, loc: SourceLocation): Lit = value match
    case ClassItemData.ClassLiteral(v)                                     => sourceLit(v, flags, loc)
    case ClassItemData.ClassBackslashValue(BackslashKind.Unknown(v))       => sourceLit(v, flags, loc)
    case ClassItemData.ClassBackslashValue(BackslashKind.Escape(style, v)) =>
      Lit(escapeValue(style, v, flags), Some(style), flags, loc)
    // Only Boost.Regex has it, whose values are read by `valueUnits`.
    // $COVERAGE-OFF$
    case ClassItemData.ClassBackslashValue(kind: BackslashKind.ControlBytes) =>
      throw new IllegalArgumentException(s"Not a character: $kind")
    // $COVERAGE-ON$

  private def valueUnits(value: ClassItemData.ClassValue, flags: IRCharFlagSet, loc: SourceLocation): Seq[UChar] =
    val units = value match
      case ClassItemData.ClassBackslashValue(BackslashKind.ControlBytes(_, bytes)) => bytes
      case _ => unitsOf(classLit(value, flags, loc))
    // A class item is one unit in UTF-16 mode, so a code point beyond it cannot be a class member.
    if mode == UnitMode.UTF16 && units.length != 1 then throw new NotModeledException
    units

  private def closeChars(values: Seq[UChar], flags: IRCharFlagSet): CharSet =
    equivalence(flags).closure(CharSet.of(values*))

  private def range(
      begin: ClassItemData.ClassValue,
      end: ClassItemData.ClassValue,
      flags: IRCharFlagSet,
      loc: SourceLocation
  ): ClassSet =
    // Boost.Regex's `c` (`collate`) compares the characters of a range by the locale's collation.
    if featureSet.collatesClassRange then throw new NotModeledException
    val b = valueUnits(begin, flags, loc)
    val e = valueUnits(end, flags, loc)
    // Perl's range with an endpoint above `0xFF` is between code points, and a byte string has only its bytes.
    if b.isEmpty || e.isEmpty then
      val (first, last) = (b.lastOption.getOrElse(begin.value), e.headOption.getOrElse(end.value))
      if first > last then throw new IRBuildingException("Range out of order in character class", loc)
      val eq = equivalence(flags)
      return ClassSet(
        eq.closure(CharSet.of((b.dropRight(1) ++ e.drop(1))*))
          .union(eq.closeRange(CharSet.range(first, last).intersect(universe)))
      )
    // Boost.Regex's range under `i` is between the case foldings of its ends (e.g. `(?i)[@-Z]` is `(?i)[@-z]`).
    if featureSet.matchesClassByFoldedInput && flags.ignoreCase then
      val folding = boostRegexFolding(mode)
      val (first, last) = (folding(b.last), folding(e.head))
      if first > last then throw new IRBuildingException("Range out of order in character class", loc)
      return foldInput(ClassSet(CharSet.range(first, last).union(CharSet.of((b.init ++ e.tail)*))), flags)
    // A range alone in a class has no neighbors to make a multibyte character with its byte escape.
    if readsByteEscapesAsUTF8 && Seq(begin, end).exists(isRubyByteValue) then
      throw new IRBuildingException("Invalid multibyte escape", loc)
    if b.last > e.head then throw new IRBuildingException("Range out of order in character class", loc)
    val eq = equivalence(flags)
    ClassSet(eq.closure(CharSet.of((b.init ++ e.tail)*)).union(eq.closeRange(CharSet.range(b.last, e.head))))

  private def isRubyByteValue(value: ClassItemData.ClassValue): Boolean = value match
    case ClassItemData.ClassBackslashValue(BackslashKind.Escape(style, v)) => isRubyByte(style, v)
    case _                                                                 => false

  /** Returns the characters that Boost.Regex's class item of the set matches under the flags, which tests the case
    * folding of the input against it (e.g. `(?i)\p{Lt}` matches nothing, since an `Lt` character folds to an `Ll` one).
    */
  private def foldInput(set: ClassSet, flags: IRCharFlagSet): ClassSet =
    if featureSet.matchesClassByFoldedInput && flags.ignoreCase then
      ClassSet(boostRegexFolding(mode).preimage(set.chars).intersect(universe))
    else set

  private def posix(name: String, flags: IRCharFlagSet, loc: SourceLocation): CharSet =
    val set = classes.posix(name, flags).getOrElse(throw new IRBuildingException("Unknown POSIX class name", loc))
    val restricted = set.intersect(universe)
    if flags.ignoreCase && featureSet.closesCaselessClassPOSIX then equivalence(flags).closure(restricted)
    else restricted

  // ---------------------------------------------------------------------------------------------------------------
  // Perl's extended classes

  /** Evaluates Perl's extended bracketed character class (perlrecharclass "Extended Bracketed Character Classes").
    *
    * Its operands use Unicode rules under `d` and `l`, and they match no folding to several characters (e.g. `[ß]` does
    * not match `ss` under `i`).
    */
  private def extendedClass(node: SyntaxNode, flags: IRCharFlagSet): CharSet =
    node.extendedItem match
      case ExtendedClassItem.Operand(item) =>
        validateDefinedProperty(item)
        val operandFlags = flags.charset match
          case IRCharset.Default | IRCharset.Locale => flags.copy(charset = IRCharset.Unicode)
          case _                                    => flags
        given ClassLocations = ClassLocations(node.child(0), node.loc)
        classItem(item, operandFlags).chars.intersect(universe)
      case ExtendedClassItem.Interpolation(_) =>
        val inner = interpolatedClass(node.child(0))
        // The capture analysis records the flags at every extended class.
        // $COVERAGE-OFF$
        val innerFlags = charFlagsOf(inner).getOrElse(throw new IllegalStateException(s"No flags: $inner"))
        // $COVERAGE-ON$
        extendedClass(inner.child(0), innerFlags)
      case ExtendedClassItem.Operation(kind, _, _) =>
        val l = extendedClass(node.child(0), flags)
        val r = extendedClass(node.child(1), flags)
        kind match
          case ExtendedClassOperatorKind.Ampersand                            => l.intersect(r)
          case ExtendedClassOperatorKind.Plus | ExtendedClassOperatorKind.Bar => l.union(r)
          case ExtendedClassOperatorKind.Minus                                => l.diff(r)
          case ExtendedClassOperatorKind.Caret                                => l.union(r).diff(l.intersect(r))
      case ExtendedClassItem.Complement(_) => extendedClass(node.child(0), flags).complement(universe)
      case ExtendedClassItem.Paren(_)      => extendedClass(node.child(0), flags)

  /** Returns the extended class node in the group of an interpolated extended class (e.g. `(?^u:(?[ \p{Thai} ]))`). */
  private def interpolatedClass(node: SyntaxNode): SyntaxNode =
    node.data match
      case NodeData.Group(_, _) => interpolatedClass(node.child(0))
      case NodeData.Sequence(_) =>
        interpolatedClass(node.dataChildren.filterNot(_.data.isInstanceOf[NodeData.Command]).head)
      case _ => node

  /** Validates the properties in an operand of Perl's extended class, where a name that may be a user-defined property
    * (e.g. `\p{IsVowel}`) must be defined on compiling, which IR does not know.
    */
  private def validateDefinedProperty(item: ClassItemData): Unit =
    item match
      case ClassItemData.ClassUnion(items)         => items.foreach(validateDefinedProperty)
      case ClassItemData.ClassNest(_, item)        => validateDefinedProperty(item)
      case ClassItemData.ClassBackslashClass(kind) =>
        val name = kind match
          case EscapeClassKind.UnicodeProperty(name)    => Some(name)
          case EscapeClassKind.NonUnicodeProperty(name) => Some(name)
          case _                                        => None
        if name.exists(name =>
            !name.startsWith(IRPropertyLookup.PerlPropertyPackage) && IRPropertyLookup.isPerlUserDefinedName(name)
          )
        then throw new NotModeledException
      case _ => ()

private[build] object IRCharResolver:

  private object Grammar:

    import BacktrackStrategy.Greedy
    def c(set: CharSet): IRNode = IRNode(IRNodeData.Chars(set))

    def star(node: IRNode): IRNode = IRNode(IRNodeData.Repeat(node, IRQuantifier.Unbounded(0, Greedy)))

    def plus(node: IRNode): IRNode = IRNode(IRNodeData.Repeat(node, IRQuantifier.Unbounded(1, Greedy)))

    def opt(node: IRNode): IRNode = IRNode(IRNodeData.Repeat(node, IRQuantifier.Bounded(0, 1, Greedy)))

    def seq(nodes: IRNode*): IRNode = IRNode(IRNodeData.Sequence(nodes))

    def alt(nodes: IRNode*): IRNode = IRNode(IRNodeData.Disjunction(nodes))

  /** NotModeledException is thrown for a construct that IR cannot represent, which becomes `Unsupported`. */
  final class NotModeledException extends Exception("not modeled")

  /** RubyClassToken is an item of Ruby's class, where a range with a byte escape endpoint is split at its hyphen. */
  private enum RubyClassToken:

    case Value(lit: Lit)
    case Hyphen
    case Other(item: ClassItemData)

  /** ClassLocations is the locations of the items of a class from its nodes, where the items of Ruby's `\u{...}` and of
    * Perl's expansion of a character have the location of the list, and an item made by the resolver has the location
    * of the class.
    */
  private[build] final class ClassLocations(root: SyntaxNode, default: SourceLocation):

    private val locs = new java.util.IdentityHashMap[ClassItemData, SourceLocation]

    private def add(node: SyntaxNode): Unit =
      def addItems(item: ClassItemData): Unit =
        locs.put(item, node.loc)
        item match
          case ClassItemData.ClassRange(begin, end) =>
            locs.put(begin, node.loc)
            locs.put(end, node.loc)
          case _ => ()
      node.item match
        case item @ (ClassItemData.ClassUnicodeList(_) | ClassItemData.ClassExpansion(_)) =>
          ClassList.items(item).foreach(addItems)
        case _ => ()
      locs.put(node.item, node.loc)
      node.children.foreach(add)

    add(root)

    def apply(item: ClassItemData): SourceLocation = Option(locs.get(item)).getOrElse(default)

  /** ClassList takes the items of Ruby's `\u{...}` and of Perl's expansion of a character. */
  private object ClassList:

    def items(item: ClassItemData): Seq[ClassItemData] = item match
      case ClassItemData.ClassUnicodeList(items) => items
      case ClassItemData.ClassExpansion(items)   => items
      case item                                  => Seq(item)

  /** Returns the items of a union, where the items of Ruby's `\u{...}` and of Perl's expansion of a character are among
    * the items beside them, with which Ruby's escapes of bytes make a character (e.g. `\xC3\xA9` of
    * `[\xC3\xA9-\u{E9 EA}]`).
    */
  private def flattenItems(items: Seq[ClassItemData]): Seq[ClassItemData] = items.flatMap(ClassList.items)

  /** Lit is a literal character before being resolved, which is its UTF-8 bytes in byte mode if `bytes` is true. */
  final case class Lit(
      value: Int,
      escape: Option[EscapeStyle],
      flags: IRCharFlagSet,
      loc: SourceLocation,
      bytes: Boolean = false
  )

  /** Checks whether the escape style gives a raw byte in Ruby (e.g. `\xFF`, `\377` and `\C-\M-a`). */
  def isRubyByteStyle(style: EscapeStyle): Boolean = style match
    case EscapeStyle.Hex2 | EscapeStyle.Hex1 | EscapeStyle.BareOctal | EscapeStyle.Octal | EscapeStyle.Meta |
        EscapeStyle.ControlDash | EscapeStyle.Control(_) =>
      true
    case _ => false

  def isRubyByte(style: EscapeStyle, value: Int): Boolean = isRubyByteStyle(style) && 0x80 <= value && value <= 0xff

  /** The value of a literal that has no unit in the mode, which never matches. */
  val NoUnit: Int = -1

  /** MaxMultiFoldings is the largest number of multi-character foldings in a part that are resolved as alternatives.
    *
    * A part with more of them throws [[MultiFoldingLimitException]], since the alternatives grow exponentially.
    */
  val MaxMultiFoldings: Int = 6

  /** The strings of two or more code points that some characters fold to (e.g. `ss` from `ß`). */
  lazy val multiFoldings: Seq[(UString, CharSet)] = FullCaseFolding.multiCodePointFoldings.toSeq.sortBy(_._1)

  /** rubyMultiFoldings is [[multiFoldings]] in the order of Onigmo's tables: by the length, and then by the folding. */
  lazy val rubyMultiFoldings: Seq[(UString, CharSet)] = multiFoldings.sortBy((key, _) => (key.length, key))

  def multiFolding(c: Int): Option[UString] = Some(FullCaseFolding(c)).filter(_.length >= 2)

  /** The characters that fold to several characters (e.g. `ß`). */
  lazy val multiFoldingChars: CharSet = CharSet.union(multiFoldings.map(_._2))

  /** `İ` (U+0130), whose full case folding is `i` and U+0307. */
  val DottedCapitalI: Int = 0x130

  /** Checks whether the escape class is a property, which is a class in Onigmo, but not a negated one. */
  def isProperty(kind: EscapeClassKind): Boolean = kind match
    case _: EscapeClassKind.UnicodeProperty | _: EscapeClassKind.UnicodeBareProperty |
        _: EscapeClassKind.UnicodePropertyValue =>
      true
    case _ => false

  /** Removes the parts of a node that never match (an empty set, and what needs one), or returns `None` for all. */
  def prune(node: IRNode): Option[IRNode] = node.data match
    case IRNodeData.Chars(set)      => Option.when(set.nonEmpty)(node)
    case IRNodeData.Sequence(nodes) =>
      val pruned = nodes.map(prune)
      Option.when(pruned.forall(_.isDefined))(node.copy(data = sequenceOf(pruned.flatten)))
    case IRNodeData.Disjunction(nodes) =>
      nodes.flatMap(prune) match
        case Seq()     => None
        case Seq(node) => Some(node)
        case nodes     => Some(node.copy(data = IRNodeData.Disjunction(nodes)))
    case IRNodeData.Repeat(inner, quantifier) =>
      val min = quantifier match
        case IRQuantifier.Exact(n)           => n
        case IRQuantifier.Bounded(min, _, _) => min
        case IRQuantifier.Unbounded(min, _)  => min
      prune(inner) match
        case Some(inner) => Some(node.copy(data = IRNodeData.Repeat(inner, quantifier)))
        case None        => Option.when(min == 0)(node.copy(data = IRNodeData.Empty))
    case _ => Some(node)

  def sequenceOf(nodes: Seq[IRNode]): IRNodeData = nodes match
    case Seq()     => IRNodeData.Empty
    case Seq(node) => node.data
    case nodes     => IRNodeData.Sequence(nodes)

  def isUnicodeNameLike(name: String): Boolean =
    name.nonEmpty && name.head.isLetter && name.head < 0x80 &&
      name.forall(c => c < 0x80 && (c.isLetterOrDigit || c == ' ' || c == '-'))

  /** Checks whether a class item may contain strings, as ECMAScript's `MayContainStrings`. */
  def mayContainStrings(item: ClassItemData): Boolean =
    item match
      case ClassItemData.ClassUnion(items)              => items.exists(mayContainStrings)
      case ClassItemData.ClassIntersection(left, right) => mayContainStrings(left) && mayContainStrings(right)
      case ClassItemData.ClassDiff(left, _)             => mayContainStrings(left)
      case ClassItemData.ClassNest(invert, item)        => !invert && mayContainStrings(item)
      case ClassItemData.ClassBackslashClass(EscapeClassKind.UnicodeProperty(name)) =>
        IRPropertyLookup.isJavaScriptStringProperty(name)
      case ClassItemData.ClassBackslashClass(EscapeClassKind.QuoteSet(strings)) => strings.exists(_.length != 1)
      case _                                                                    => false

  /** pythonKey is the key that Python's `re` compares characters by case-insensitively, `upper(lower(c))`. */
  lazy val pythonKey: CaseMapping =
    val domain = CaseMapping.SimpleUpper.domain.union(CaseMapping.SimpleLower.domain)
    val simple = domain.iterator.map(c => (c, CaseMapping.SimpleUpper(CaseMapping.SimpleLower(c))))
    // `re` compares lower cases, and also the lower cases sharing the upper case (`re._casefix`).
    // The upper case there is the full mapping, so the pairs whose upper case is two or more characters are added.
    val full = Seq(0x1fd3 -> 0x390, 0x1fe3 -> 0x3b0, 0xfb06 -> 0xfb05)
    CaseMapping.fromEntries(simple ++ full)

  /** dotNetKey is the key that .NET compares characters by case-insensitively, `ToLowerInvariant(c)`, where `U+0130` is
    * not lower-cased to `i`.
    */
  lazy val dotNetKey: CaseMapping = CaseMapping.SimpleLower.updated(Seq(0x130 -> 0x130))

  /** Returns the case folding of Boost.Regex in the unit mode: ASCII's over `char` (the C locale), and the simple case
    * folding in `u32regex`.
    */
  def boostRegexFolding(mode: UnitMode): CaseMapping =
    if mode == UnitMode.Byte then IRCaseEquivalence.asciiFold else CaseMapping.SimpleFold

  /** Determines the equivalence that a back-reference with the flags compares by.
    *
    * Perl's `/d` rules there are the rules of a native string, since the builder gives a reference `/u` instead when
    * Unicode rules apply.
    */
  def determineBackReferenceCaseEquivalence(
      kind: IRCaseEquivalenceKind,
      mode: UnitMode,
      flags: IRCharFlagSet
  ): IRCaseEquivalence =
    determineCaseEquivalence(
      kind,
      mode,
      flags,
      perlNative = kind == IRCaseEquivalenceKind.Perl && flags.charset == IRCharset.Default
    )

  /** Determines the equivalence of the family under the flags and the unit mode, where `perlNative` means Perl's `/d`
    * rules without a reason to use Unicode rules (see [[IRCaseEquivalence.PerlNative]]).
    */
  def determineCaseEquivalence(
      kind: IRCaseEquivalenceKind,
      mode: UnitMode,
      flags: IRCharFlagSet,
      perlNative: Boolean
  ): IRCaseEquivalence =
    import IRCaseEquivalence.*
    val asciiOnly = flags.charset match
      case IRCharset.ASCII(_, _, _, _, _) =>
        kind == IRCaseEquivalenceKind.Python || kind == IRCaseEquivalenceKind.PythonRegex
      // python-regex's `L` takes the C locale, which folds only ASCII letters.
      case IRCharset.Locale => kind == IRCaseEquivalenceKind.PythonRegex
      case _                => false
    if !flags.ignoreCase then Identity
    else
      kind match
        case IRCaseEquivalenceKind.JavaScript => Keyed(CaseMapping.ecmaScriptCanonicalize(mode), mode)
        case IRCaseEquivalenceKind.Java       => if flags.unicodeCase then JavaUnicode else JavaASCII
        case IRCaseEquivalenceKind.DotNet     => Keyed(dotNetKey, mode)
        case IRCaseEquivalenceKind.Python if asciiOnly || mode == UnitMode.Byte      => Keyed(asciiFold, mode)
        case IRCaseEquivalenceKind.Python                                            => Keyed(pythonKey, mode)
        case IRCaseEquivalenceKind.PythonRegex if asciiOnly || mode == UnitMode.Byte => Keyed(asciiFold, mode)
        case IRCaseEquivalenceKind.PythonRegex                                       => PythonRegex(mode)
        case IRCaseEquivalenceKind.Ruby if mode == UnitMode.Byte                     => Keyed(asciiFold, mode)
        case IRCaseEquivalenceKind.Ruby | IRCaseEquivalenceKind.ICU          => Keyed(CaseMapping.SimpleFold, mode)
        case IRCaseEquivalenceKind.BoostRegex                                => Keyed(boostRegexFolding(mode), mode)
        case IRCaseEquivalenceKind.Perl if flags.charset == IRCharset.Locale => PerlLocale(mode)
        case IRCaseEquivalenceKind.Perl if perlNative                        => PerlNative(mode)
        case IRCaseEquivalenceKind.Perl if flags.caselessRestrict => PCRERestrict(CaseMapping.SimpleFold, mode)
        case IRCaseEquivalenceKind.Perl                           => Keyed(CaseMapping.SimpleFold, mode)
        // PCRE folds non-ASCII characters only in UTF or UCP mode; PHP's `u` sets both.
        case IRCaseEquivalenceKind.PCRE if mode == UnitMode.Byte && !flags.unicodeClass => Keyed(asciiFold, mode)
        case IRCaseEquivalenceKind.PCRE                                                 =>
          val mapping = if flags.turkishCasing then CaseMapping.SimpleFoldTurkic else CaseMapping.SimpleFold
          if flags.caselessRestrict then PCRERestrict(mapping, mode) else Keyed(mapping, mode)

  /** Determines how a back-reference with the flags compares the capture with the input under the folding. */
  def determineBackReferenceFolding(
      kind: IRMultiCharFoldingKind,
      mode: UnitMode,
      flags: IRCharFlagSet
  ): IRBackReferenceFolding =
    import IRBackReferenceFolding.*
    val foldsDottedCapitalI = kind.foldsDottedCapitalI
    if !flags.ignoreCase || !flags.fullCaseFolding || !kind.foldsIn(mode) then Simple
    else if !kind.isRestrictedByCharset then Full(0, foldsDottedCapitalI)
    else
      flags.charset match
        case IRCharset.Default                            => Simple
        case IRCharset.Locale                             => Full(0x100, foldsDottedCapitalI)
        case _: IRCharset.ASCII if flags.caselessRestrict => Full(0x80, foldsDottedCapitalI)
        case _                                            => Full(0, foldsDottedCapitalI)
