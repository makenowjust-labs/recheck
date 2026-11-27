package codes.quine.labs.resyntax.printer

import codes.quine.labs.resyntax.ast.AssertKind
import codes.quine.labs.resyntax.ast.AssertNameStyle
import codes.quine.labs.resyntax.ast.BackReferenceStyle
import codes.quine.labs.resyntax.ast.BackslashKind
import codes.quine.labs.resyntax.ast.BacktrackControlKind
import codes.quine.labs.resyntax.ast.BacktrackStrategy
import codes.quine.labs.resyntax.ast.BoundaryModifier
import codes.quine.labs.resyntax.ast.ClassItemData
import codes.quine.labs.resyntax.ast.CommandKind
import codes.quine.labs.resyntax.ast.ConditionalTest
import codes.quine.labs.resyntax.ast.EscapeClassKind
import codes.quine.labs.resyntax.ast.EscapeStyle
import codes.quine.labs.resyntax.ast.FlagSet
import codes.quine.labs.resyntax.ast.FlagSetDiff
import codes.quine.labs.resyntax.ast.Green
import codes.quine.labs.resyntax.ast.GroupKind
import codes.quine.labs.resyntax.ast.NameStyle
import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.Quantifier
import codes.quine.labs.resyntax.ast.QuoteLiteral
import codes.quine.labs.resyntax.ast.Reference
import codes.quine.labs.resyntax.ast.Text
import codes.quine.labs.resyntax.ast.TextElement
import codes.quine.labs.resyntax.charset.UTF16Encoding
import codes.quine.labs.resyntax.charset.UnitMode
import codes.quine.labs.resyntax.dialect.Dialect
import codes.quine.labs.resyntax.parser.FeatureSet
import codes.quine.labs.resyntax.parser.PlainText
import codes.quine.labs.resyntax.parser.SourcePrescan

object Printer:

  /** Returns the source of the node in the dialect, which `Parser.parse` reads with the flags and the unit mode.
    *
    * A node with a text is written as its text, and a node without one is written from its data, which the parser reads
    * as the same node. In the extended mode, a space keeps apart the tokens that would be read together (e.g. `\1` and
    * `1`), but out of it they are written together and read as another node (e.g. `\11`).
    *
    * It throws `IllegalArgumentException` for a node without a text that has no source (e.g. a script run group in the
    * symbolic style).
    */
  def print(node: Green, flagSet: FlagSet, dialect: Dialect, mode: UnitMode): String =
    // The switches that the printer reads do not depend on the source.
    val featureSet = FeatureSet.from(SourcePrescan.from(""), dialect, flagSet, mode)
    val printer = new Printer(featureSet)
    node match
      case node: NodeData      => printer.writeNode(node)
      case item: ClassItemData => printer.writeClassItem(item)
    printer.result

  private val NotContinued: Char => Boolean = _ => false

  private def isDigit(c: Char): Boolean = '0' <= c && c <= '9'

  private def isHexDigit(c: Char): Boolean = isDigit(c) || 'a' <= c && c <= 'f' || 'A' <= c && c <= 'F'

  private def isLetter(c: Int): Boolean = 'a' <= c && c <= 'z' || 'A' <= c && c <= 'Z'

private[printer] final class Printer(featureSet: FeatureSet):

  import Printer.*

  private val out = new java.lang.StringBuilder

  /** Whether the extended mode is on, as the parser's `skipsComment`. */
  private var verbose: Boolean = featureSet.comment.skipsComment

  private var verboseMore: Boolean = featureSet.comment.verboseMore

  private var inClass: Boolean = false

  /** Tests whether the last token reads a character after it as its part (e.g. a digit after `\1`). */
  private var isContinuedBy: Char => Boolean = NotContinued

  /** Returns the source written so far. */
  def result: String = out.toString

  def writeNode(node: NodeData): Unit = node.text match
    case Some(text) => writeText(node, text)
    case None       =>
      node match
        case NodeData.Disjunction(nodes)        => writeAlternatives(nodes)
        case NodeData.Sequence(nodes)           => nodes.foreach(writeNode)
        case NodeData.Repeat(child, quantifier) =>
          writeNode(child)
          writeQuantifier(quantifier)
        case NodeData.Flagged(child, flags) =>
          writeNode(child)
          flags.foreach(writeNode)
        case NodeData.Group(kind, child)  => writeGroup(kind, child)
        case NodeData.Command(kind)       => writeCommand(kind)
        case NodeData.Caret()             => write("^")
        case NodeData.Dollar()            => write("$")
        case NodeData.Dot()               => write(".")
        case NodeData.Backslash(kind)     => writeBackslash(kind)
        case NodeData.Class(invert, item) => writeClass(invert, item)
        case NodeData.Literal(value)      => writeValue(value)
        case NodeData.UnicodeList(nodes)  => writeUnicodeList(nodes)
        case NodeData.Expansion(_)        =>
          throw new IllegalArgumentException(s"An expansion of a case command without a text: $node")

  /** Writes the text of a node, where its children are written in the context that the node makes for them. */
  private def writeText(node: Green, text: Text): Unit =
    for element <- text.elements do
      element match
        case TextElement.Piece(piece)   => write(piece)
        case TextElement.Trivia(trivia) => write(trivia.text)
        case TextElement.Child(index)   => writeChild(node, index)
    node match
      case NodeData.Command(CommandKind.InlineFlag(diff))   => applyFlagSetDiff(diff)
      case NodeData.Command(CommandKind.ResetFlag(flagSet)) => applyResetFlag(flagSet)
      case _                                                => ()
    isContinuedBy = continuation(node)

  /** Writes the child of the index of a node with a text. */
  private def writeChild(node: Green, index: Int): Unit =
    val child = node.children(index)
    node match
      case NodeData.Group(kind, _) =>
        scoped:
          applyGroupFlags(kind)
          writeGreen(child)
      case NodeData.Command(
            _: CommandKind.BranchReset | _: CommandKind.Conditional | _: CommandKind.AbsenceExpression |
            _: CommandKind.AbsenceStopper
          ) =>
        scoped(writeGreen(child))
      case NodeData.Class(_, _) =>
        inClass = true
        writeGreen(child)
        inClass = false
      case _ => writeGreen(child)

  private def writeGreen(node: Green): Unit = node match
    case node: NodeData      => writeNode(node)
    case item: ClassItemData => writeClassItem(item)

  /** Returns the characters that the last token of a node with a text reads as its part when they follow it. */
  private def continuation(node: Green): Char => Boolean =
    node.text.flatMap(_.elements.lastOption) match
      case Some(TextElement.Child(index)) => continuation(node.children(index))
      case Some(TextElement.Piece(_))     =>
        node match
          case NodeData.Repeat(_, quantifier)           => strategyContinuation(quantifier)
          case NodeData.Backslash(kind)                 => backslashContinuation(kind)
          case NodeData.Literal(value)                  => valueContinuation(value)
          case ClassItemData.ClassBackslashValue(kind)  => backslashContinuation(kind)
          case ClassItemData.ClassBackslashClass(klass) => escapeClassContinuation(klass)
          case ClassItemData.ClassLiteral(value)        => valueContinuation(value)
          case _                                        => NotContinued
      case _ => NotContinued

  /** Writes the text of a token, after a space where the extended mode needs one to keep it apart from the last one.
    *
    * `continuedBy` tells the characters that the token reads as its part when they follow it.
    */
  private def write(text: String, continuedBy: Char => Boolean = NotContinued): Unit =
    if text.headOption.exists(isContinuedBy) && isSeparable then out.append(' ')
    out.append(text)
    isContinuedBy = continuedBy

  /** Writes Ruby's `\u{...}`, whose code points are the escapes. */
  private def writeUnicodeList(nodes: Seq[NodeData]): Unit =
    val values = nodes.map:
      case NodeData.Backslash(BackslashKind.Escape(_, value)) => value
      case node => throw new IllegalArgumentException(s"A Unicode list has a node other than an escape: $node")
    write(s"\\u${PlainText.unicodeList(values)}")

  private def writeQuantifier(quantifier: Quantifier): Unit =
    write(quantifier.plainText, strategyContinuation(quantifier))

  /** Returns the characters that the parser reads as the `?` or `+` of the quantifier when they follow it, as its
    * `parseBacktrackStrategy` does (e.g. not `?` after Ruby's `{2}`, which `?` repeats again).
    */
  private def strategyContinuation(quantifier: Quantifier): Char => Boolean = quantifier match
    case _ if quantifier.strategy != BacktrackStrategy.Greedy                                   => NotContinued
    case Quantifier.Exact(_, _) if !featureSet.quantifier.allowsMeaninglessBacktrackStrategy    => NotContinued
    case Quantifier.Bounded(_, _, _) | Quantifier.Unbounded(_, _) | Quantifier.MaxBounded(_, _) =>
      c => c == '?' || c == '+' && featureSet.quantifier.hasPossessiveCurlyBacktrackStrategy
    case _ => c => c == '?' || c == '+' && featureSet.quantifier.hasPossessiveBacktrackStrategy

  /** Tests whether the parser skips a space here, as the extended mode does between tokens. */
  private def isSeparable: Boolean =
    if inClass then verbose && featureSet.comment.skipsCommentInClass || verboseMore else verbose

  /** Writes in a scope, whose inline flags do not reach after it as in the parser's `protectContext`. */
  private def scoped(body: => Unit): Unit =
    val savedVerbose = verbose
    val savedVerboseMore = verboseMore
    body
    verbose = savedVerbose
    verboseMore = savedVerboseMore

  /** Applies the inline flags as the parser's `applyFlagSetDiff`. */
  private def applyFlagSetDiff(diff: FlagSetDiff): Unit =
    if diff.added.verbose then
      verbose = true
      verboseMore = diff.added.verboseMore
    if diff.removed.exists(_.verbose) then
      verbose = false
      verboseMore = false

  /** Applies the reset flags as the parser's `applyResetFlag`. */
  private def applyResetFlag(flagSet: FlagSet): Unit =
    verbose = flagSet.verbose
    verboseMore = flagSet.verboseMore

  /** Applies the inline flags of a group to its body. */
  private def applyGroupFlags(kind: GroupKind): Unit = kind match
    case GroupKind.InlineFlag(diff)   => applyFlagSetDiff(diff)
    case GroupKind.ResetFlag(flagSet) => applyResetFlag(flagSet)
    case _                            => ()

  private def writeAlternatives(nodes: Seq[NodeData]): Unit =
    for (node, i) <- nodes.zipWithIndex do
      if i > 0 then write("|")
      writeNode(node)

  private def writeGroup(kind: GroupKind, child: NodeData): Unit =
    write(s"(${printGroupKind(kind)}")
    scoped:
      applyGroupFlags(kind)
      writeNode(child)
    write(")")

  private def printGroupKind(kind: GroupKind): String = kind match
    case GroupKind.IndexedCapture             => ""
    case GroupKind.NonCapture                 => "?:"
    case GroupKind.NamedCapture(style, name)  => s"?${printName(style, name)}"
    case GroupKind.Balance(style, name, test) => s"?${printName(style, s"${name.getOrElse("")}-$test")}"
    case GroupKind.PNamedCapture(name)        => s"?P<$name>"
    case GroupKind.PositiveLookAhead(style)   => printAssertName(style, Some("?="), "positive_lookahead", Some("pla"))
    case GroupKind.NegativeLookAhead(style)   => printAssertName(style, Some("?!"), "negative_lookahead", Some("nla"))
    case GroupKind.PositiveLookBehind(style)  => printAssertName(style, Some("?<="), "positive_lookbehind", Some("plb"))
    case GroupKind.NegativeLookBehind(style)  => printAssertName(style, Some("?<!"), "negative_lookbehind", Some("nlb"))
    case GroupKind.Atomic(style)              => printAssertName(style, Some("?>"), "atomic", None)
    case GroupKind.NonAtomicPositiveLookAhead(style) =>
      printAssertName(style, Some("?*"), "non_atomic_positive_lookahead", Some("napla"))
    case GroupKind.NonAtomicPositiveLookBehind(style) =>
      printAssertName(style, Some("?<*"), "non_atomic_positive_lookbehind", Some("naplb"))
    case GroupKind.ScriptRun(style)           => printAssertName(style, None, "script_run", Some("sr"))
    case GroupKind.AtomicScriptRun(style)     => printAssertName(style, None, "atomic_script_run", Some("asr"))
    case GroupKind.ScanSubstring(style, refs) =>
      val names = refs.map:
        case Reference.NamedReference(name) => s"<$name>"
        case ref                            => printReference(ref)
      printAssertName(style, None, "scan_substring", Some("scs")) + names.mkString("(", ",", ")")
    case GroupKind.InlineFlag(diff)   => s"?${printFlagSetDiff(diff, group = true)}:"
    case GroupKind.ResetFlag(flagSet) => s"?^${flagSet.letters}:"
    case GroupKind.Absence            => "?~"

  /** Returns the opening of a group in the style (e.g. `?=`, `*positive_lookahead:` or `*pla:`).
    *
    * It throws `IllegalArgumentException` for a style that the group does not have.
    */
  private def printAssertName(
      style: AssertNameStyle,
      symbolic: Option[String],
      alphabetic: String,
      abbrev: Option[String]
  ): String =
    val name = style match
      case AssertNameStyle.Symbolic   => symbolic
      case AssertNameStyle.Alphabetic => Some(s"*$alphabetic:")
      case AssertNameStyle.Abbrev     => abbrev.map(abbrev => s"*$abbrev:")
    name.getOrElse(throw new IllegalArgumentException(s"No $style name of the group: $alphabetic"))

  private def printName(style: NameStyle, name: String): String = style match
    case NameStyle.Angle => s"<$name>"
    case NameStyle.Quote => s"'$name'"
    case NameStyle.Curly => s"{$name}"
    case NameStyle.Bare  => name

  private def printReference(ref: Reference): String = ref match
    case Reference.IndexedReference(index) => index.toString
    case Reference.NamedReference(name)    => name
    // Boost.Regex's `\g{-0}` refers to the next group.
    case Reference.RelativeReference(1) if featureSet.reference.hasBackslashGKBackReference => "-0"
    case Reference.RelativeReference(n)                                                     => printSigned(n)
    case Reference.LeveledReference(base, level) => s"${printReference(base)}${printSigned(level)}"

  private def printSigned(n: Int): String = if n < 0 then n.toString else s"+$n"

  private def printFlagSetDiff(diff: FlagSetDiff, group: Boolean): String =
    PlainText.flagSetDiff(diff, group, verbose, featureSet)

  private def writeCommand(kind: CommandKind): Unit = kind match
    case CommandKind.InlineFlag(diff) =>
      write(s"(?${printFlagSetDiff(diff, group = false)})")
      applyFlagSetDiff(diff)
    case CommandKind.ResetFlag(flagSet) =>
      write(s"(?^${flagSet.letters})")
      applyResetFlag(flagSet)
    case CommandKind.PBackReference(name)             => write(s"(?P=$name)")
    case CommandKind.RCall                            => write("(?R)")
    case CommandKind.IndexedCall(index)               => write(s"(?$index)")
    case CommandKind.RelativeCall(offset)             => write(s"(?${printSigned(offset)})")
    case CommandKind.NamedCall(name)                  => write(s"(?&$name)")
    case CommandKind.PNamedCall(name)                 => write(s"(?P>$name)")
    case CommandKind.InlineCode(code)                 => write(s"(?{$code})")
    case CommandKind.EmbedCode(code)                  => write(s"(??{$code})")
    case CommandKind.Callout                          => write("(?C)")
    case CommandKind.CalloutInt(value)                => write(s"(?C$value)")
    case CommandKind.CalloutString(start, end, value) => write(s"(?C$start$value$end)")
    case CommandKind.BranchReset(nodes)               =>
      write("(?|")
      scoped(writeAlternatives(nodes))
      write(")")
    case CommandKind.Conditional(test, yes, no) =>
      write("(?")
      writeConditionalTest(test)
      scoped(writeNode(yes))
      for node <- no do
        write("|")
        scoped(writeNode(node))
      write(")")
    case CommandKind.BacktrackControl(kind, name) =>
      write(s"(*${kind.fold("")(printBacktrackControlKind)}${name.fold("")(name => s":$name")})")
    case CommandKind.AbsenceExpression(absent, exp) =>
      write("(?~|")
      scoped(writeNode(absent))
      write("|")
      scoped(writeNode(exp))
      write(")")
    case CommandKind.AbsenceStopper(absent) =>
      write("(?~|")
      scoped(writeNode(absent))
      write(")")
    case CommandKind.AbsenceRangeClear        => write("(?~|)")
    case CommandKind.StartOption(name, value) => write(s"(*$name${value.fold("")(value => s"=$value")})")
    case CommandKind.Fuzzy(node, constraint)  =>
      writeNode(node)
      write(s"{$constraint}")

  private def printBacktrackControlKind(kind: BacktrackControlKind): String = kind match
    case BacktrackControlKind.Accept => "ACCEPT"
    case BacktrackControlKind.Fail   => "FAIL"
    case BacktrackControlKind.F      => "F"
    case BacktrackControlKind.Mark   => "MARK"
    case BacktrackControlKind.Commit => "COMMIT"
    case BacktrackControlKind.Prune  => "PRUNE"
    case BacktrackControlKind.Skip   => "SKIP"
    case BacktrackControlKind.Then   => "THEN"

  private def writeConditionalTest(test: ConditionalTest): Unit = test match
    case ConditionalTest.Indexed(n)                       => write(s"($n)")
    case ConditionalTest.Relative(n)                      => write(s"(${printSigned(n)})")
    case ConditionalTest.Named(style, name)               => write(s"(${printName(style, name)})")
    case ConditionalTest.Referenced(style, ref)           => write(s"(${printName(style, printReference(ref))})")
    case ConditionalTest.RRecursion                       => write("(R)")
    case ConditionalTest.IndexedRecursion(n)              => write(s"(R$n)")
    case ConditionalTest.NamedRecursion(name)             => write(s"(R&$name)")
    case ConditionalTest.Define                           => write("(DEFINE)")
    case ConditionalTest.Version(lt, major, minor)        => write(s"(VERSION${if lt then ">" else ""}=$major.$minor)")
    case test: ConditionalTest.LookAround                 => writeLookAroundTest(test)
    case ConditionalTest.CalloutLookAround(callout, test) =>
      writeCommand(callout)
      writeLookAroundTest(test)

  private def writeLookAroundTest(test: ConditionalTest.LookAround): Unit =
    write(s"(${test.kind.fold("")(printGroupKind)}")
    scoped(writeNode(test.node))
    write(")")

  private def writeBackslash(kind: BackslashKind): Unit = kind match
    case kind: BackslashKind.BackslashValue            => writeBackslashValue(kind)
    case BackslashKind.EscapeClass(klass)              => writeEscapeClass(klass)
    case BackslashKind.EscapeBackReference(style, ref) =>
      style match
        case BackReferenceStyle.BareBackReference              => write(s"\\${printReference(ref)}", isDigit)
        case BackReferenceStyle.GBackReference(NameStyle.Bare) => write(s"\\g${printReference(ref)}", isDigit)
        case BackReferenceStyle.GBackReference(style)          => write(s"\\g${printName(style, printReference(ref))}")
        case BackReferenceStyle.KBackReference(style)          => write(s"\\k${printName(style, printReference(ref))}")
    case BackslashKind.EscapeCall(style, ref) => write(s"\\g${printName(style, printReference(ref))}")
    case BackslashKind.Assert(kind)           =>
      kind match
        case AssertKind.Boundary(None)       => write("\\b", _ == '{')
        case AssertKind.NonBoundary(None)    => write("\\B", _ == '{')
        case AssertKind.Boundary(Some(m))    => write(s"\\b${printBoundaryModifier(m)}")
        case AssertKind.NonBoundary(Some(m)) => write(s"\\B${printBoundaryModifier(m)}")
        case AssertKind.Cut                  => write("\\K")
        case AssertKind.Sticky               => write("\\G")
        case AssertKind.Begin                => write("\\A")
        case AssertKind.LowerEnd             => write("\\z")
        case AssertKind.UpperEnd             => write("\\Z")
        // Boost.Regex's start and end of a word are `\<` and `\>`, and python-regex's are `\m` and `\M`.
        case AssertKind.WordStart =>
          write(if featureSet.escape.hasBackslashAngleWordStartEnd then "\\<" else "\\m")
        case AssertKind.WordEnd =>
          write(if featureSet.escape.hasBackslashAngleWordStartEnd then "\\>" else "\\M")

  /** Returns the characters that the escape reads as its part when they follow it. */
  private def backslashContinuation(kind: BackslashKind): Char => Boolean = kind match
    case kind: BackslashKind.BackslashValue => valueEscapeContinuation(kind)
    case BackslashKind.EscapeClass(klass)   => escapeClassContinuation(klass)
    case BackslashKind.EscapeBackReference(
          BackReferenceStyle.BareBackReference | BackReferenceStyle.GBackReference(NameStyle.Bare),
          _
        ) =>
      isDigit
    case BackslashKind.Assert(AssertKind.Boundary(None) | AssertKind.NonBoundary(None)) => _ == '{'
    case _                                                                              => NotContinued

  private def printBoundaryModifier(modifier: BoundaryModifier): String = modifier match
    case BoundaryModifier.GModifier   => "{g}"
    case BoundaryModifier.GcbModifier => "{gcb}"
    case BoundaryModifier.LbModifier  => "{lb}"
    case BoundaryModifier.SbModifier  => "{sb}"
    case BoundaryModifier.WbModifier  => "{wb}"

  private def writeBackslashValue(kind: BackslashKind.BackslashValue): Unit =
    write(printBackslashValue(kind), valueEscapeContinuation(kind))

  private def valueEscapeContinuation(kind: BackslashKind.BackslashValue): Char => Boolean = kind match
    case BackslashKind.Escape(EscapeStyle.Hex1, _) => isHexDigit
    case BackslashKind.Escape(EscapeStyle.Hex0, _) => c => isHexDigit(c) || c == '{'
    // Ruby reads `\k<`, `\g<` and `\p{` as escapes, but `\k`, `\g` and `\p` before another character as letters.
    case BackslashKind.Unknown(value) if isLetter(value) => c => c == '{' || c == '<' || c == '\''
    case _                                               => NotContinued

  private def printBackslashValue(kind: BackslashKind.BackslashValue): String = kind match
    case BackslashKind.Unknown(value)       => s"\\${printValue(value)}"
    case BackslashKind.Escape(style, value) =>
      val letters = style match
        case EscapeStyle.Single(char) => char.toString
        case EscapeStyle.Control(_)   => "c"
        case EscapeStyle.ControlDash  => "C-"
        case EscapeStyle.Meta         => "M-"
        case EscapeStyle.Octal        => "o"
        // Java's bare octal escape starts with `\0`.
        case EscapeStyle.BareOctal => if featureSet.escape.hasBackslashZeroOctal then "0" else ""
        case EscapeStyle.UnicodeHex4 | EscapeStyle.UnicodeHex4Pair | EscapeStyle.UnicodeBracket => "u"
        case EscapeStyle.UnicodeHex8                                                            => "U"
        case EscapeStyle.NamedHex                                                               => "N"
        case EscapeStyle.Hex2 | EscapeStyle.Hex1 | EscapeStyle.Hex0 | EscapeStyle.HexBracket    => "x"
      s"\\$letters${PlainText.escape(style, value, featureSet)}"

  private def writeEscapeClass(klass: EscapeClassKind): Unit =
    val text = klass match
      case EscapeClassKind.Digit                                       => "d"
      case EscapeClassKind.NonDigit                                    => "D"
      case EscapeClassKind.Space                                       => "s"
      case EscapeClassKind.NonSpace                                    => "S"
      case EscapeClassKind.Word                                        => "w"
      case EscapeClassKind.NonWord                                     => "W"
      case EscapeClassKind.Horizontal | EscapeClassKind.HexDigit       => "h"
      case EscapeClassKind.NonHorizontal | EscapeClassKind.NonHexDigit => "H"
      case EscapeClassKind.POSIXBlank                                  => "h"
      case EscapeClassKind.Vertical                                    => "v"
      case EscapeClassKind.NonVertical                                 => "V"
      case EscapeClassKind.Lower                                       => "l"
      case EscapeClassKind.NonLower                                    => "L"
      case EscapeClassKind.Upper                                       => "u"
      case EscapeClassKind.NonUpper                                    => "U"
      case EscapeClassKind.NonNewline                                  => "N"
      case EscapeClassKind.GeneralNewline                              => "R"
      case EscapeClassKind.CharName(name)                              => s"N{$name}"
      case EscapeClassKind.CodeUnit                                    => "C"
      case EscapeClassKind.GraphemeCluster                             => "X"
      case EscapeClassKind.UnicodeProperty(name)                       => s"p{$name}"
      case EscapeClassKind.UnicodeBareProperty(name)                   => s"p$name"
      case EscapeClassKind.UnicodePropertyValue(name, value)           => s"p{$name=$value}"
      case EscapeClassKind.NonUnicodeProperty(name)                    => s"P{$name}"
      case EscapeClassKind.NonUnicodeBareProperty(name)                => s"P$name"
      case EscapeClassKind.NonUnicodePropertyValue(name, value)        => s"P{$name=$value}"
      case EscapeClassKind.NamedList(name)                             => s"L<$name>"
      case EscapeClassKind.QuoteSet(strings)                           =>
        strings.map(_.map(printQuoteLiteral).mkString).mkString("q{", "|", "}")
    write(s"\\$text", escapeClassContinuation(klass))

  private def escapeClassContinuation(klass: EscapeClassKind): Char => Boolean =
    if klass == EscapeClassKind.NonNewline then _ == '{' else NotContinued

  private def printQuoteLiteral(literal: QuoteLiteral): String = literal match
    case QuoteLiteral.QuoteValue(value)    => printValue(value)
    case QuoteLiteral.QuoteBackslash(kind) => printBackslashValue(kind)

  private def writeValue(value: Int): Unit =
    write(printValue(value), valueContinuation(value))

  private def valueContinuation(value: Int): Char => Boolean =
    if featureSet.readsAsUnicode && UTF16Encoding.isHighSurrogate(value) then UTF16Encoding.isLowSurrogate(_)
    else NotContinued

  /** Returns the text of a character, which is a code unit of UTF-16 in a dialect reading them. */
  private def printValue(value: Int): String = String(Character.toChars(value))

  private def writeClass(invert: Boolean, item: ClassItemData): Unit =
    if isICUPropertyClass(invert, item) then
      inClass = true
      writeClassItem(item)
      inClass = false
    else
      write(if invert then "[^" else "[")
      inClass = true
      writeClassItem(item)
      inClass = false
      write("]")

  /** Tests whether the class is ICU's `[:name:]` alone, which is written without the brackets of the class. */
  private def isICUPropertyClass(invert: Boolean, item: ClassItemData): Boolean =
    featureSet.charClass.hasICUClass && !invert && item.isInstanceOf[ClassItemData.ClassPOSIX]

  def writeClassItem(item: ClassItemData): Unit = item.text match
    case Some(text) => writeText(item, text)
    case None       =>
      item match
        case ClassItemData.ClassUnion(items)              => items.foreach(writeClassItem)
        case ClassItemData.ClassIntersection(left, right) =>
          writeClassItem(left)
          write("&&")
          writeClassItem(right)
        case ClassItemData.ClassDiff(left, right) =>
          writeClassItem(left)
          // .NET's subtraction is `-` before a nested class (e.g. `[a-z-[aeiou]]`).
          write(if featureSet.charClass.hasClassSubtraction then "-" else "--")
          writeClassItem(right)
        case ClassItemData.ClassNestIntersection(left, right) =>
          writeClassItem(left)
          write("&")
          writeClassItem(right)
        case ClassItemData.ClassNestDiff(left, right) =>
          writeClassItem(left)
          write("-")
          writeClassItem(right)
        case ClassItemData.ClassSymmetricDiff(left, right) =>
          writeClassItem(left)
          write("~~")
          writeClassItem(right)
        case ClassItemData.ClassExplicitUnion(left, right) =>
          writeClassItem(left)
          write("||")
          writeClassItem(right)
        case ClassItemData.ClassNest(invert, inner) if isICUPropertyClass(invert, inner) => writeClassItem(inner)
        case ClassItemData.ClassNest(invert, inner)                                      =>
          write(if invert then "[^" else "[")
          writeClassItem(inner)
          write("]")
        case ClassItemData.ClassPOSIX(invert, name)    => write(s"[:${if invert then "^" else ""}$name:]")
        case ClassItemData.ClassCollatingElement(name) => write(s"[.$name.]")
        case ClassItemData.ClassEquivalence(name)      => write(s"[=$name=]")
        case ClassItemData.ClassRange(begin, end)      =>
          writeClassItem(begin)
          write("-")
          writeClassItem(end)
        case ClassItemData.ClassBackslashClass(klass) => writeEscapeClass(klass)
        case ClassItemData.ClassBackslashValue(kind)  => writeBackslashValue(kind)
        case ClassItemData.ClassLiteral(value)        => writeValue(value)
        case ClassItemData.ClassUnicodeList(items)    => writeClassUnicodeList(items)
        case ClassItemData.ClassExpansion(_)          =>
          throw new IllegalArgumentException(s"An expansion of a case command without a text: $item")

  /** Writes Ruby's `\u{...}` in a class, with the values of the ranges at its ends beside it. */
  private def writeClassUnicodeList(items: Seq[ClassItemData]): Unit =
    items.head match
      case ClassItemData.ClassRange(begin, _) =>
        writeClassItem(begin)
        write("-")
      case _ => ()
    write(s"\\u${PlainText.classUnicodeList(items)}")
    items.last match
      case ClassItemData.ClassRange(_, end) =>
        write("-")
        writeClassItem(end)
      case _ => ()
