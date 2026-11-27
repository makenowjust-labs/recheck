package codes.quine.labs.resyntax.printer

import codes.quine.labs.resyntax.ast.AssertKind.*
import codes.quine.labs.resyntax.ast.AssertNameStyle.*
import codes.quine.labs.resyntax.ast.BackReferenceStyle.*
import codes.quine.labs.resyntax.ast.BackslashKind.*
import codes.quine.labs.resyntax.ast.BacktrackStrategy.*
import codes.quine.labs.resyntax.ast.ClassItemData.*
import codes.quine.labs.resyntax.ast.CommandKind.*
import codes.quine.labs.resyntax.ast.ConditionalTest
import codes.quine.labs.resyntax.ast.EscapeClassKind.*
import codes.quine.labs.resyntax.ast.EscapeStyle.*
import codes.quine.labs.resyntax.ast.FlagSet
import codes.quine.labs.resyntax.ast.FlagSetDiff
import codes.quine.labs.resyntax.ast.Green
import codes.quine.labs.resyntax.ast.GroupKind
import codes.quine.labs.resyntax.ast.NameStyle
import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.NodeData.*
import codes.quine.labs.resyntax.ast.Quantifier.*
import codes.quine.labs.resyntax.ast.Reference.*
import codes.quine.labs.resyntax.dialect.Dialect
import codes.quine.labs.resyntax.dialect.Dialect.*
import codes.quine.labs.resyntax.parser.Parser

class PrinterSuite extends munit.FunSuite:

  def print(node: Green, flags: String, dialect: Dialect): String =
    val flagSet = FlagSet.parse(flags, dialect)
    Printer.print(node, flagSet, dialect, Parser.determineUnitMode("", flagSet, dialect))

  def parse(s: String, flags: String, dialect: Dialect): NodeData =
    val flagSet = FlagSet.parse(flags, dialect)
    Parser.parse(s, flagSet, dialect, Parser.determineUnitMode(s, flagSet, dialect)).green match
      case data: NodeData => data
      case green          => fail(s"Not a pattern node: $green")

  /** Asserts that the parsed node is printed as its source. */
  def check(s: String, flags: String, dialects: Dialect*)(using loc: munit.Location): Unit =
    for dialect <- dialects do
      test(s"Printer.print: /$s/$flags in $dialect"):
        assertEquals(print(parse(s, flags, dialect), flags, dialect), s)

  /** Asserts that the node is printed as the text, which the parser reads as the node. */
  def checkPlain(data: NodeData, flags: String, dialect: Dialect)(expected: String)(using munit.Location): Unit =
    val flagSet = FlagSet.parse(flags, dialect)
    val mode = Parser.determineUnitMode(expected, flagSet, dialect)
    val printed = Printer.print(data, flagSet, dialect, mode)
    assertEquals(printed, expected)
    assertEquals(Parser.parse(printed, flagSet, dialect, mode).green, data, printed)

  val ref1: NodeData = Backslash(EscapeBackReference(BareBackReference, IndexedReference(1)))

  val verbose: NodeData = Command(InlineFlag(FlagSetDiff(FlagSet(verbose = true), None)))

  test("Printer.print: a space keeps the tokens apart in the extended mode"):
    assertEquals(print(Sequence(ref1, Literal('1')), "x", PCRE), "\\1 1")
    assertEquals(print(Sequence(ref1, Literal('1')), "", PCRE), "\\11")
    val relative = Backslash(EscapeBackReference(GBackReference(NameStyle.Bare), RelativeReference(-1)))
    assertEquals(print(Sequence(relative, Literal('2')), "x", PCRE), "\\g-1 2")
    assertEquals(print(Sequence(Backslash(Escape(Hex1, 4)), Literal('1')), "x", PCRE), "\\x4 1")
    assertEquals(print(Repeat(Backslash(Escape(Hex0, 0)), Exact(2, Greedy)), "x", Perl()), "\\x {2}")
    assertEquals(print(Sequence(Backslash(Unknown('k')), Literal('<')), "x", Ruby()), "\\k <")
    assertEquals(print(Sequence(Backslash(EscapeClass(NonNewline)), Literal('{')), "x", PCRE), "\\N {")
    assertEquals(print(Sequence(Backslash(Assert(Boundary(None))), Literal('{')), "x", Perl()), "\\b {")
    assertEquals(print(Sequence(Backslash(Assert(NonBoundary(None))), Literal('{')), "x", Perl()), "\\B {")
    assertEquals(print(Repeat(Repeat(Literal('a'), Plus(Greedy)), Question(Greedy)), "x", Ruby()), "a+ ?")
    assertEquals(print(Repeat(Repeat(Literal('a'), Plus(Greedy)), Question(Greedy)), "", Ruby()), "a+?")
    // Ruby reads `?` after `{2}`, and `+` after `{2}` and `{2,3}`, as another repeat.
    assertEquals(print(Repeat(Repeat(Literal('a'), Exact(2, Greedy)), Question(Greedy)), "x", Ruby()), "a{2}?")
    assertEquals(print(Repeat(Repeat(Literal('a'), Exact(2, Greedy)), Plus(Greedy)), "x", Ruby()), "a{2}+")
    assertEquals(print(Repeat(Repeat(Literal('a'), Bounded(2, 3, Greedy)), Plus(Greedy)), "x", Ruby()), "a{2,3}+")
    assertEquals(print(Repeat(Repeat(Literal('a'), Bounded(2, 3, Greedy)), Question(Greedy)), "x", Ruby()), "a{2,3} ?")
    assertEquals(print(Repeat(Repeat(Literal('a'), Plus(Lazy)), Question(Greedy)), "x", Ruby()), "a+??")
    assertEquals(print(Sequence(Literal(0xd83d), Literal(0xde00)), "x", Perl()), "\ud83d \ude00")
    assertEquals(print(Sequence(Literal(0xd83d), Literal(0xde00)), "x", DotNet), "\ud83d\ude00")

  test("Printer.print: a space keeps the tokens apart in a class where the extended mode skips it"):
    val klass = Class(false, ClassUnion(ClassBackslashValue(Escape(Hex1, 4)), ClassLiteral('1')))
    val verboseMore = Command(InlineFlag(FlagSetDiff(FlagSet(verbose = true, verboseMore = true), None)))
    assertEquals(print(Sequence(verboseMore, klass), "", PCRE), "(?xx)[\\x4 1]")
    assertEquals(print(Sequence(verbose, klass), "", PCRE), "(?x)[\\x41]")

  test("Printer.print: the inline flags change the extended mode where the parser reads them"):
    val sequence = Sequence(ref1, Literal('1'))
    val verboseA = Sequence(verbose, Literal('a'))
    val off = Command(InlineFlag(FlagSetDiff(FlagSet(), Some(FlagSet(verbose = true)))))
    assertEquals(print(Sequence(verbose, sequence, off, sequence), "", PCRE), "(?x)\\1 1(?-x)\\11")
    val group = Group(GroupKind.InlineFlag(FlagSetDiff(FlagSet(verbose = true), None)), sequence)
    assertEquals(print(Sequence(group, sequence), "", PCRE), "(?x:\\1 1)\\11")
    assertEquals(print(Sequence(Command(ResetFlag(FlagSet(verbose = true))), sequence), "", PCRE), "(?^x)\\1 1")
    val reset = Group(GroupKind.ResetFlag(FlagSet()), sequence)
    assertEquals(print(Sequence(reset, sequence), "x", PCRE), "(?^:\\11)\\1 1")
    assertEquals(print(Disjunction(verboseA, sequence), "", PCRE), "(?x)a|\\1 1")
    assertEquals(print(Sequence(Command(BranchReset(verboseA, sequence)), sequence), "", PCRE), "(?|(?x)a|\\1 1)\\11")
    val conditional = Conditional(ConditionalTest.Indexed(1), Sequence(verbose, sequence), sequence)
    assertEquals(print(Command(conditional), "", PCRE), "(?(1)(?x)\\1 1|\\11)")
    val lookAround = ConditionalTest.LookAround(GroupKind.PositiveLookAhead(Symbolic), verboseA)
    assertEquals(print(Command(Conditional(lookAround, sequence)), "", PCRE), "(?(?=(?x)a)\\11)")
    assertEquals(print(Command(AbsenceExpression(verboseA, sequence)), "", Ruby()), "(?~|(?x)a|\\11)")
    assertEquals(print(Sequence(Command(AbsenceStopper(verboseA)), sequence), "", Ruby()), "(?~|(?x)a)\\11")

  test("Printer.print: a node without written texts is written in the plain text"):
    checkPlain(Backslash(Escape(Hex2, 0x7f)), "", PCRE)("\\x7F")
    checkPlain(Backslash(Escape(UnicodeHex4, 0x0d)), "", Java)("\\u000D")
    checkPlain(Backslash(Escape(UnicodeHex4Pair, 0x1f600)), "", Java)("\\uD83D\\uDE00")
    checkPlain(Backslash(Escape(UnicodeHex8, 0x1f600)), "", Python())("\\U0001F600")
    checkPlain(Backslash(Escape(UnicodeBracket, 0x41)), "", Ruby())("\\u{41}")
    checkPlain(Backslash(Escape(HexBracket, 0x41)), "", PCRE)("\\x{41}")
    checkPlain(Backslash(Escape(Octal, 0x41)), "", PCRE)("\\o{101}")
    checkPlain(Backslash(Escape(NamedHex, 0x41)), "", Perl())("\\N{U+41}")
    checkPlain(Backslash(Escape(Control('A'), 0x01)), "", PCRE)("\\cA")
    checkPlain(Sequence(Backslash(Escape(BareOctal, 1)), Literal('1')), "", PCRE)("\\0011")
    checkPlain(Sequence(Backslash(Escape(BareOctal, 1)), Literal('1')), "", Java)("\\00011")
    val ruby = Sequence(
      Backslash(Escape(ControlDash, 0x7f)),
      Backslash(Escape(Control('\\'), 0x7f)),
      Backslash(Escape(Control('\\'), 0x81)),
      Backslash(Escape(Meta, 0xe1)),
      Backslash(Escape(Meta, 0x81))
    )
    checkPlain(ruby, "", Ruby())("\\C-\\x3F\\c\\x3F\\c\\x81\\M-\\x61\\M-\\x01")
    checkPlain(Repeat(Literal('a'), Bounded(1, 3, Lazy)), "", PCRE)("a{1,3}?")
    checkPlain(Repeat(Literal('a'), Unbounded(2, Possessive)), "", PCRE)("a{2,}+")
    val diff = FlagSetDiff(FlagSet(ignoreCase = true, multiline = true), Some(FlagSet(verbose = true)))
    checkPlain(Command(InlineFlag(diff)), "", PCRE)("(?im-x)")
    checkPlain(Command(ResetFlag(FlagSet(ascii = true, asciiRestrict = true))), "", Perl())("(?^aa)")
    checkPlain(Group(GroupKind.ResetFlag(FlagSet(ignoreCase = true)), Literal('a')), "", PCRE)("(?^i:a)")
    // .NET rejects `(?)`, and Java reads `(?:` as a non-capture group.
    checkPlain(Command(InlineFlag(FlagSetDiff(FlagSet(), None))), "", DotNet)("(?+)")
    checkPlain(Group(GroupKind.InlineFlag(FlagSetDiff(FlagSet(), None)), Literal('a')), "x", Java)("(? :a)")

  test("Printer.print: a group in a style that it does not have throws"):
    interceptMessage[IllegalArgumentException]("No Symbolic name of the group: script_run"):
      print(Group(GroupKind.ScriptRun(Symbolic), Literal('a')), "", PCRE)
    interceptMessage[IllegalArgumentException]("No Symbolic name of the group: atomic_script_run"):
      print(Group(GroupKind.AtomicScriptRun(Symbolic), Literal('a')), "", PCRE)
    interceptMessage[IllegalArgumentException]("No Symbolic name of the group: scan_substring"):
      print(Group(GroupKind.ScanSubstring(Symbolic, Seq(IndexedReference(1))), Literal('a')), "", PCRE)
    interceptMessage[IllegalArgumentException]("No Abbrev name of the group: atomic"):
      print(Group(GroupKind.Atomic(Abbrev), Literal('a')), "", PCRE)

  test("Printer.print: a union in a union is written as its items without a construct making one"):
    val klass = Class(false, ClassUnion(ClassLiteral('a'), ClassUnion(ClassLiteral('b'), ClassLiteral('c'))))
    assertEquals(print(klass, "", Ruby()), "[abc]")

  test("Printer.print: Ruby's `\\u{...}` of several code points is written with the quantifiers after it"):
    val escapes = Seq(0x41, 0x42).map(value => Escape(UnicodeBracket, value))
    checkPlain(Repeat(UnicodeList(escapes.map(Backslash(_))), Star(Lazy)), "", Ruby())("\\u{41 42}*?")
    checkPlain(Class(false, ClassUnicodeList(escapes.map(ClassBackslashValue(_)))), "", Ruby())("[\\u{41 42}]")
    interceptMessage[IllegalArgumentException]("A Unicode list has a node other than an escape: Dot()"):
      print(UnicodeList(Seq(Dot(), Backslash(escapes.last))), "", Ruby())

  test("Printer.print: Ruby's `\\u{...}` in a class is written with the values of the ranges at its ends"):
    val Seq(zero, one, a, b) =
      Seq(0x30, 0x31, 0x41, 0x42).map(value => ClassBackslashValue(Escape(UnicodeBracket, value)))
    val ends = ClassUnicodeList(Seq(ClassRange(ClassLiteral('0'), a), ClassRange(b, ClassLiteral('z'))))
    checkPlain(Class(false, ends), "", Ruby())("[0-\\u{41 42}-z]")
    val joined = ClassUnicodeList(Seq(zero, ClassRange(one, a), b))
    checkPlain(Class(false, joined), "", Ruby())("[\\u{30 31}-\\u{41 42}]")
    val message = "A Unicode list has an item other than a value or a range: ClassBackslashClass(Digit)"
    interceptMessage[IllegalArgumentException](message):
      print(Class(false, ClassUnicodeList(Seq(a, ClassBackslashClass(Digit)))), "", Ruby())

  test("Printer.print: an expansion of a case command without a text throws"):
    intercept[IllegalArgumentException](print(Expansion(Seq(Literal('S'), Literal('S'))), "", Perl()))
    intercept[IllegalArgumentException]:
      print(Class(false, ClassExpansion(Seq(ClassLiteral('S'), ClassLiteral('S')))), "", Perl())

  test("Printer.print: the inline flags of a node with a text change the extended mode"):
    for s <- Seq("\\L(?X)\\E", "\\L(?^X)\\E") do
      assertEquals(print(Sequence(parse(s, "", Perl()), ref1, Literal('1')), "", Perl()), s"$s\\1 1")

  // A parsed node is written as its source, with its trivia.
  check(" a # b\n\tc", "x", DotNet, Java, PCRE, Perl(), Python(), Ruby())
  check("( ?:a ) *", "x", Java)
  check("[\\Q]\\E]", "", Java, PCRE)
  check("[\\Q\\\\E]", "", Java, PCRE)
  check("[\\Q^a\\E]", "", Java, PCRE)
  check("[a^]", "", Java, PCRE)
  check("[\\Qa-b\\E]", "", Java, PCRE)
  check("[+-]", "", Java, PCRE)
  check("[\\Q[a\\E]", "", Java)
  check("[[a]", "", PCRE)
  check("[\\Q[:\\E]", "", PCRE)
  check("[\\Qa&&b\\E]", "", Java)
  check("[a&&b]", "", PCRE)
  check("[\\Qa b\\E]", "x", Java)
  check("[a b]", "", Java)
  check("[a\\u{ 41 42}]", "", Ruby())
  check("\\Uab\\E\\Q.\\E", "", Perl())
  check("x\\Ua|b\\Ey", "", Perl())
