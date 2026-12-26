package codes.quine.labs.resyntax.parser

import codes.quine.labs.resyntax.ast.AssertKind.*
import codes.quine.labs.resyntax.ast.BackReferenceStyle.*
import codes.quine.labs.resyntax.ast.BackslashKind.*
import codes.quine.labs.resyntax.ast.BacktrackStrategy.*
import codes.quine.labs.resyntax.ast.BoundaryModifier.*
import codes.quine.labs.resyntax.ast.ClassItemData
import codes.quine.labs.resyntax.ast.CommandKind
import codes.quine.labs.resyntax.ast.EscapeClassKind.*
import codes.quine.labs.resyntax.ast.EscapeStyle.*
import codes.quine.labs.resyntax.ast.ExpectedNodes.*
import codes.quine.labs.resyntax.ast.FlagSet
import codes.quine.labs.resyntax.ast.FlagSetDiff
import codes.quine.labs.resyntax.ast.GroupKind.*
import codes.quine.labs.resyntax.ast.NameStyle.*
import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.Quantifier.*
import codes.quine.labs.resyntax.ast.Reference.*
import codes.quine.labs.resyntax.dialect.Dialect.*

class ParserBackslashSuite extends munit.FunSuite with ParserHelper:

  val escapeA: NodeData = Backslash(Escape(UnicodeBracket, 0x41))

  val escapeB: NodeData = Backslash(Escape(UnicodeBracket, 0x42))

  /** Returns the item of an escape of Ruby's `\u{...}` in a class. */
  def classEscape(value: Int): ClassItemData.ClassBackslashValue = ClassBackslashValue(Escape(UnicodeBracket, value))

  /** Returns the range of the class items. */
  def classRange(begin: ClassItemData.ClassValue, end: ClassItemData.ClassValue): ClassItemData.ClassRange =
    ClassRange(begin, end)

  // Java skips whitespace and comments in an escape except right after the backslash (checked with Java).
  checkSameTree("\\p {L}", "\\p{L}", "x", Java())(Backslash(EscapeClass(UnicodeProperty("L"))))
  checkSameTree("\\p{ L}", "\\p{L}", "x", Java())(Backslash(EscapeClass(UnicodeProperty("L"))))
  checkSameTree("\\P #c\nL", "\\PL", "x", Java())(Backslash(EscapeClass(NonUnicodeBareProperty("L"))))
  checkSameTree("\\b {g}", "\\b{g}", "x", Java())(Backslash(Assert(Boundary(Some(GModifier)))))
  checkSameTree("\\b{g }", "\\b{g}", "x", Java())(Backslash(Assert(Boundary(Some(GModifier)))))
  error("\\b{ g}", "x", Java())("Incomplete quantifier at 2")
  checkSameTree("(?<na>x)\\k <n a >", "(?<na>x)\\k<na>", "x", Java()):
    Sequence(
      Group(NamedCapture(Angle, "na"), Literal('x')),
      Backslash(EscapeBackReference(KBackReference(Angle), NamedReference("na")))
    )
  checkSameTree(s"${"(a)" * 12}\\1 2", s"${"(a)" * 12}\\12", "x", Java()):
    Sequence(
      Seq.fill(12)(Group(IndexedCapture, Literal('a'))) :+
        Backslash(EscapeBackReference(BareBackReference, IndexedReference(12)))*
    )
  check("(a)\\1 2", "x", Java()):
    val ref = Backslash(EscapeBackReference(BareBackReference, IndexedReference(1)))
    Sequence(Group(IndexedCapture, Literal('a')), ref, Literal('2'))
  checkSameTree("(a)\\1 *", "(a)\\1*", "x", Java()):
    val ref = Backslash(EscapeBackReference(BareBackReference, IndexedReference(1)))
    Sequence(Group(IndexedCapture, Literal('a')), Repeat(ref, Star(Greedy)))
  checkSameTree("\\N {LATIN SMALL LETTER A}", "\\N{LATIN SMALL LETTER A}", "x", Java()):
    Backslash(EscapeClass(CharName("LATIN SMALL LETTER A")))
  checkSameTree("\\c A", "\\cA", "x", Java())(Backslash(Escape(Control('A'), 0x01)))
  checkSameTree("\\0 1 2", "\\0012", "x", Java())(Backslash(Escape(BareOctal, 0x0a)))
  checkSameTree("\\x4 1", "\\x41", "x", Java())(Backslash(Escape(Hex2, 0x41)))
  checkSameTree("\\x {4 1 }", "\\x{41}", "x", Java())(Backslash(Escape(HexBracket, 0x41)))
  checkSameTree("\\u 00 #c\n41", "\\u0041", "x", Java())(Backslash(Escape(UnicodeHex4, 0x41)))
  checkSameTree("\\uD83D \\uDE00", "\\uD83D\\uDE00", "x", Java())(Backslash(Escape(UnicodeHex4Pair, 0x1f600)))
  checkSameTree("\\uD83D \\u0041", "\\uD83D\\u0041", "x", Java()):
    Sequence(Backslash(Escape(UnicodeHex4, 0xd83d)), Backslash(Escape(UnicodeHex4, 0x41)))
  check("\\uD83D\\u{41}", "u", JavaScript()):
    Sequence(Backslash(Escape(UnicodeHex4, 0xd83d)), Backslash(Escape(UnicodeBracket, 0x41)))
  check("\\ a", "x", Java())(Sequence(Backslash(Unknown(' ')), Literal('a')))
  // Java reads `\uD83D\ uDE00` as a surrogate pair, which recheck does not reproduce.
  check("\\uD83D\\ uDE00", "x", Java()):
    Sequence((Seq(Backslash(Escape(UnicodeHex4, 0xd83d)), Backslash(Unknown(' '))) ++ "uDE00".map(c => Literal(c)))*)
  // .NET rejects an unknown escape of a character of `RegexCharClass.IsBoundaryWordChar` (checked with .NET).
  error("\\\u0301", "", DotNet())("Invalid backslash escape at 1")
  check("\\\u2160", "", DotNet())(Backslash(Unknown(0x2160)))
  // It reads a UTF-16 unit, so a supplementary letter is not one.
  check("\\\ud835\udc9c", "", DotNet())(Backslash(Unknown(0x1d49c)))

  // Backslash
  check("\\a", "", DotNet(), Java(), PCRE(), Perl(), Python(), Ruby())(Backslash(Escape(Single('a'), 0x07)))
  check("\\b", "", All*)(Backslash(Assert(Boundary(None))))
  check("\\b{g}", "", Java(), Perl())(Backslash(Assert(Boundary(Some(GModifier)))))
  check("\\b{gcb}", "", Perl())(Backslash(Assert(Boundary(Some(GcbModifier)))))
  check("\\b{lb}", "", Perl())(Backslash(Assert(Boundary(Some(LbModifier)))))
  check("\\b{sb}", "", Perl())(Backslash(Assert(Boundary(Some(SbModifier)))))
  check("\\b{wb}", "", Perl())(Backslash(Assert(Boundary(Some(WbModifier)))))
  check("\\cA", "", DotNet(), Java(), JavaScript(), PCRE(), Perl(), Ruby())(Backslash(Escape(Control('A'), 0x01)))
  check("\\cz", "", DotNet(), JavaScript(), PCRE(), Perl(), Ruby())(Backslash(Escape(Control('z'), 0x1a)))
  check("\\cz", "", Java())(Backslash(Escape(Control('z'), 0x3a)))
  check("\\c\uD83C\uDD70", "", Java())(Backslash(Escape(Control(0x1f170), 0x1f130)))
  check("\\c\uD83C\uDD70", "", BoostRegex(BoostRegex.Type.U32Regex))(Backslash(Escape(Control(0x1f170), 0x10)))
  check("\\c1", "", Java(), PCRE(), Perl())(Backslash(Escape(Control('1'), 0x71)))
  check("\\c1", "", Ruby())(Backslash(Escape(Control('1'), 0x11)))
  error("\\c1", "", DotNet())("Invalid backslash escape at 2")
  error("\\c1", "u", JavaScript())("Invalid backslash escape at 2")
  check("\\c1", "", JavaScript())(Sequence(Backslash(Unknown('c')), Literal('1')))
  check("[\\c1]", "", JavaScript())(Class(false, ClassBackslashValue(Escape(Control('1'), 0x11))))
  check("\\c?", "", PCRE(), Perl(), Ruby())(Backslash(Escape(Control('?'), 0x7f)))
  check("\\c{", "", Java(), PCRE())(Backslash(Escape(Control('{'), 0x3b)))
  check("\\c{", "", Ruby())(Backslash(Escape(Control('{'), 0x1b)))
  error("\\c{", "", Perl())("Invalid backslash escape at 2")
  error("\\c", "", DotNet(), Java(), PCRE(), Perl(), Ruby())("Invalid backslash escape at 2")
  checkSameTree("\\c\\\\", "\\c\\x1C", "", Ruby())(Backslash(Escape(Control('\\'), 0x1c)))
  checkSameTree("\\C-a", "\\C-\\x01", "", Ruby())(Backslash(Escape(ControlDash, 0x01)))
  checkSameTree("\\C-j\\C-\\x0A", "\\C-\\x0A\\C-\\x0A", "", Ruby()):
    Sequence(Backslash(Escape(ControlDash, 0x0a)), Backslash(Escape(ControlDash, 0x0a)))
  checkSameTree("\\M-a", "\\M-\\x61", "", Ruby())(Backslash(Escape(Meta, 0xe1)))
  checkSameTree("\\M-\\C-a", "\\M-\\x01", "", Ruby())(Backslash(Escape(Meta, 0x81)))
  error("\\C-", "", Ruby())("Invalid backslash escape at 3")
  check("\\C", "", PCRE())(Backslash(EscapeClass(CodeUnit)))
  error("\\C", "", Perl())("Invalid backslash escape at 1")
  error("[\\C]", "", PCRE())("Invalid backslash escape at 2")
  check("\\c@", "", DotNet(), Java(), PCRE(), Perl(), Ruby())(Backslash(Escape(Control('@'), 0x00)))
  check("\\c_", "", DotNet(), Java(), PCRE(), Perl(), Ruby())(Backslash(Escape(Control('_'), 0x1f)))
  check("\\d", "", All*)(Backslash(EscapeClass(Digit)))
  check("\\e", "", DotNet(), Java(), PCRE(), Perl(), Ruby())(Backslash(Escape(Single('e'), 0x1b)))
  check("\\f", "", All*)(Backslash(Escape(Single('f'), 0x0c)))
  check("\\g1", "", PCRE(), Perl())(Backslash(EscapeBackReference(GBackReference(Bare), IndexedReference(1))))
  check("\\g+1", "", PCRE())(Backslash(EscapeBackReference(GBackReference(Bare), RelativeReference(1))))
  error("\\g+1", "", Perl())("Invalid backslash escape at 2")
  error("\\g-0", "", PCRE(), Perl())("Invalid backslash escape at 3")
  check("\\g-1", "", PCRE(), Perl())(Backslash(EscapeBackReference(GBackReference(Bare), RelativeReference(-1))))
  check("\\g{1}", "", PCRE(), Perl())(Backslash(EscapeBackReference(GBackReference(Curly), IndexedReference(1))))
  check("\\g{+1}", "", PCRE())(Backslash(EscapeBackReference(GBackReference(Curly), RelativeReference(1))))
  error("\\g{+1}", "", Perl())("Invalid identifier at 3")
  error("\\g{-0}", "", PCRE(), Perl())("Invalid backslash escape at 4")
  check("\\g{-1}", "", PCRE(), Perl())(Backslash(EscapeBackReference(GBackReference(Curly), RelativeReference(-1))))
  check("\\g{foo}", "", PCRE(), Perl())(Backslash(EscapeBackReference(GBackReference(Curly), NamedReference("foo"))))
  check("\\g{é}", "", Perl())(Backslash(EscapeBackReference(GBackReference(Curly), NamedReference("é"))))
  check("\\g<1>", "", PCRE(), Ruby())(Backslash(EscapeCall(Angle, IndexedReference(1))))
  check("\\g<+1>", "", PCRE(), Ruby())(Backslash(EscapeCall(Angle, RelativeReference(1))))
  check("\\g<-1>", "", PCRE(), Ruby())(Backslash(EscapeCall(Angle, RelativeReference(-1))))
  check("\\g<foo>", "", PCRE(), Ruby())(Backslash(EscapeCall(Angle, NamedReference("foo"))))
  check("\\g'1'", "", PCRE(), Ruby())(Backslash(EscapeCall(Quote, IndexedReference(1))))
  check("\\g'+1'", "", PCRE(), Ruby())(Backslash(EscapeCall(Quote, RelativeReference(1))))
  check("\\g'-1'", "", PCRE(), Ruby())(Backslash(EscapeCall(Quote, RelativeReference(-1))))
  check("\\g'foo'", "", PCRE(), Ruby())(Backslash(EscapeCall(Quote, NamedReference("foo"))))
  check("\\g<a-b+1>", "", Ruby())(Backslash(EscapeCall(Angle, NamedReference("a-b+1"))))
  error("\\g<+0>", "", PCRE(), Ruby())("Invalid backslash escape at 4")
  error("\\g<a)b>", "", Ruby())("Invalid identifier at 4")
  check("\\h", "", Java(), PCRE(), Perl())(Backslash(EscapeClass(Horizontal)))
  check("\\h", "", Ruby())(Backslash(EscapeClass(HexDigit)))
  check("\\k<foo>", "", DotNet(), Java(), PCRE(), Perl(), Ruby()):
    Backslash(EscapeBackReference(KBackReference(Angle), NamedReference("foo")))
  check("\\k<1>", "", Ruby())(Backslash(EscapeBackReference(KBackReference(Angle), IndexedReference(1))))
  error("(?<n>a)\\1", "", Ruby())("Numbered reference with named capture at 8")
  error("\\1(?'n'a)", "", Ruby())("Numbered reference with named capture at 1")
  error("(?<n>a)\\k<1>", "", Ruby())("Numbered reference with named capture at 10")
  error("(?<n>a)\\k'-1'", "", Ruby())("Numbered reference with named capture at 10")
  error("(?<n>a)\\g<1>", "", Ruby())("Numbered reference with named capture at 10")
  error("(?<n>a)\\g<+1>", "", Ruby())("Numbered reference with named capture at 10")
  error("(?<n>a)(?(1)b)", "", Ruby())("Numbered reference with named capture at 10")
  check("(?<n>a)\\g<0>", "", Ruby()):
    Sequence(Group(NamedCapture(Angle, "n"), Literal('a')), Backslash(EscapeCall(Angle, IndexedReference(0))))
  check("(?<n>a)\\k<n+0>", "", Ruby()):
    Sequence(
      Group(NamedCapture(Angle, "n"), Literal('a')),
      Backslash(EscapeBackReference(KBackReference(Angle), LeveledReference(NamedReference("n"), 0)))
    )
  check("(?<n>a)(a)\\1", "", PCRE(), Perl()):
    Sequence(
      Group(NamedCapture(Angle, "n"), Literal('a')),
      Group(IndexedCapture, Literal('a')),
      Backslash(EscapeBackReference(BareBackReference, IndexedReference(1)))
    )
  check("\\k<+1>", "", Ruby())(Backslash(EscapeBackReference(KBackReference(Angle), NamedReference("+1"))))
  check("\\k<-1>", "", Ruby())(Backslash(EscapeBackReference(KBackReference(Angle), RelativeReference(-1))))
  check("\\k<1+0>", "", Ruby()):
    Backslash(EscapeBackReference(KBackReference(Angle), LeveledReference(IndexedReference(1), 0)))
  check("\\k<1-1>", "", Ruby()):
    Backslash(EscapeBackReference(KBackReference(Angle), LeveledReference(IndexedReference(1), -1)))
  check("\\k<-1+0>", "", Ruby()):
    Backslash(EscapeBackReference(KBackReference(Angle), LeveledReference(RelativeReference(-1), 0)))
  check("\\k<a.b+0>", "", Ruby()):
    Backslash(EscapeBackReference(KBackReference(Angle), LeveledReference(NamedReference("a.b"), 0)))
  error("\\k<a-b>", "", Ruby())("Invalid backslash escape at 5")
  error("\\k<0>", "", Ruby())("Invalid backslash escape at 3")
  error("\\k<-0>", "", Ruby())("Invalid backslash escape at 4")
  check("\\k<0>", "", DotNet())(Backslash(EscapeBackReference(KBackReference(Angle), NamedReference("0"))))
  error("\\k<1a>", "", DotNet())("Invalid backslash escape at 4")
  error("\\k<a_b>", "", Java())("Invalid backslash escape at 4")
  check("\\k<é>", "", DotNet(), Perl(), Ruby())(
    Backslash(EscapeBackReference(KBackReference(Angle), NamedReference("é")))
  )
  error("\\k<é>", "", Java(), PCRE())("Invalid identifier at 3")
  check("\\k<x>", "", JavaScript())(Sequence(Backslash(Unknown('k')), Literal('<'), Literal('x'), Literal('>')))
  check("(?<foo>)\\k<foo>", "", JavaScript()):
    Sequence(
      Group(NamedCapture(Angle, "foo"), Sequence()),
      Backslash(EscapeBackReference(KBackReference(Angle), NamedReference("foo")))
    )
  // The escapes in a group name are not kept.
  checkSameTree("(?<AB>)\\k<\\u0041\\u{42}>", "(?<AB>)\\k<AB>", "", JavaScript()):
    Sequence(
      Group(NamedCapture(Angle, "AB"), Sequence()),
      Backslash(EscapeBackReference(KBackReference(Angle), NamedReference("AB")))
    )
  check("\\k'foo'", "", DotNet(), PCRE(), Perl(), Ruby()):
    Backslash(EscapeBackReference(KBackReference(Quote), NamedReference("foo")))
  check("\\k'1'", "", Ruby())(Backslash(EscapeBackReference(KBackReference(Quote), IndexedReference(1))))
  check("\\k'+1'", "", Ruby())(Backslash(EscapeBackReference(KBackReference(Quote), NamedReference("+1"))))
  check("\\k'-1'", "", Ruby())(Backslash(EscapeBackReference(KBackReference(Quote), RelativeReference(-1))))
  check("\\k'1+0'", "", Ruby()):
    Backslash(EscapeBackReference(KBackReference(Quote), LeveledReference(IndexedReference(1), 0)))
  check("\\k'1-1'", "", Ruby()):
    Backslash(EscapeBackReference(KBackReference(Quote), LeveledReference(IndexedReference(1), -1)))
  error("\\k<1>", "", PCRE(), Perl())("Invalid identifier at 3")
  checkSameTree("\\k{ foo }", "\\k{foo}", "", PCRE(), Perl()):
    Backslash(EscapeBackReference(KBackReference(Curly), NamedReference("foo")))
  error("\\k{foo}", "", DotNet(), Java())("Invalid backslash escape at 2")
  error("\\k'foo'", "", Java())("Invalid backslash escape at 2")
  check("\\kx", "", Ruby())(Sequence(Backslash(Unknown('k')), Literal('x')))
  checkSameTree("\\g{ 1 }", "\\g{1}", "", PCRE(), Perl()):
    Backslash(EscapeBackReference(GBackReference(Curly), IndexedReference(1)))
  check("\\g1", "", Ruby())(Sequence(Backslash(Unknown('g')), Literal('1')))
  checkSameTree("\\la", "a", "", Perl())(Literal('a'))
  checkPerlString("\\l", "")(Backslash(Unknown('l')))
  check("\\n", "", All*)(Backslash(Escape(Single('n'), 0x0a)))
  checkSameTree("\\o{010}", "\\o{10}", "", PCRE(), Perl())(Backslash(Escape(Octal, 0x08)))
  check("\\p{Letter}", "", DotNet(), Java(), PCRE(), Perl(), Ruby())(Backslash(EscapeClass(UnicodeProperty("Letter"))))
  check("\\p{Letter}", "u", JavaScript())(Backslash(EscapeClass(UnicodeProperty("Letter"))))
  check("\\p{_a1}", "u", JavaScript())(Backslash(EscapeClass(UnicodeProperty("_a1"))))
  error("\\p{1}", "u", JavaScript())("Invalid identifier at 3")
  check("\\p{Script=Hira}", "", DotNet(), Java(), PCRE(), Perl(), Ruby()):
    Backslash(EscapeClass(UnicodePropertyValue("Script", "Hira")))
  check("\\p{Script=Hira}", "u", JavaScript())(Backslash(EscapeClass(UnicodePropertyValue("Script", "Hira"))))
  check("\\pL", "", Java(), PCRE(), Perl())(Backslash(EscapeClass(UnicodeBareProperty("L"))))
  check("\\pL", "", Ruby())(Sequence(Backslash(Unknown('p')), Literal('L')))
  check("[\\p]", "", Ruby())(Class(false, ClassBackslashValue(Unknown('p'))))
  error("\\pL", "", DotNet())("Invalid backslash escape at 2")
  // The negation by `^`, the blanks and the separator of a property name are not kept.
  checkSameTree("\\p{^L}", "\\P{L}", "", PCRE(), Perl(), Ruby())(Backslash(EscapeClass(NonUnicodeProperty("L"))))
  checkSameTree("\\P{^L}", "\\p{L}", "", PCRE(), Perl(), Ruby())(Backslash(EscapeClass(UnicodeProperty("L"))))
  // .NET reads a property name as it is, and IR rejects an unknown one.
  check("\\p{^L}", "", DotNet())(Backslash(EscapeClass(UnicodeProperty("^L"))))
  // .NET's block names have hyphens (e.g. `IsLatin-1Supplement`).
  check("\\p{IsLatin-1Supplement}", "", DotNet())(Backslash(EscapeClass(UnicodeProperty("IsLatin-1Supplement"))))
  check("\\p{block=Basic Latin}", "", Java())(Backslash(EscapeClass(UnicodePropertyValue("block", "Basic Latin"))))
  checkSameTree("\\p{ L& }", "\\p{L&}", "", PCRE(), Perl())(Backslash(EscapeClass(UnicodeProperty("L&"))))
  checkSameTree("\\p{Bc:EN}", "\\p{Bc=EN}", "", PCRE(), Perl()):
    Backslash(EscapeClass(UnicodePropertyValue("Bc", "EN")))
  // `::` follows a package name in Perl.
  check("\\p{Foo::IsBar}", "", Perl())(Backslash(EscapeClass(UnicodeProperty("Foo::IsBar"))))
  check("\\p{utf8 ::Alpha}", "", Perl())(Backslash(EscapeClass(UnicodeProperty("utf8 ::Alpha"))))
  check("\\P{utf8::gc=Lu}", "", Perl())(Backslash(EscapeClass(NonUnicodePropertyValue("utf8::gc", "Lu"))))
  check("\\p{utf8: :Alpha}", "", Perl())(Backslash(EscapeClass(UnicodePropertyValue("utf8", ":Alpha"))))
  check("\\p{utf8:::Alpha}", "", Perl())(Backslash(EscapeClass(UnicodePropertyValue("utf8::", "Alpha"))))
  // Ruby reads a property name as it is, which only `=` separates, and IR rejects an unknown one.
  check("\\p{ L& }", "", Ruby())(Backslash(EscapeClass(UnicodeProperty(" L& "))))
  check("\\p{ ^L}", "", Ruby())(Backslash(EscapeClass(UnicodeProperty(" ^L"))))
  checkSameTree("\\p{^In CB = Linker}", "\\P{In CB = Linker}", "", Ruby()):
    Backslash(EscapeClass(NonUnicodePropertyValue("In CB ", " Linker")))
  check("\\p{Bc:EN}", "", Ruby())(Backslash(EscapeClass(UnicodeProperty("Bc:EN"))))
  error("\\p{}", "", PCRE(), Perl(), Ruby())("Invalid backslash escape at 3")
  error("\\p{L", "", PCRE(), Perl(), Ruby())("Invalid backslash escape at 4")
  check("\\r", "", All*)(Backslash(Escape(Single('r'), 0x0d)))
  check("\\s", "", All*)(Backslash(EscapeClass(Space)))
  check("\\t", "", All*)(Backslash(Escape(Single('t'), 0x09)))
  checkSameTree("\\ua", "A", "", Perl())(Literal('A'))
  checkPerlString("\\u", "")(Backslash(Unknown('u')))
  check("\\uABCD", "", DotNet(), Java(), JavaScript(), Python(), Ruby())(Backslash(Escape(UnicodeHex4, 0xabcd)))
  check("\\u{ABCDE}", "u", JavaScript())(Backslash(Escape(UnicodeBracket, 0xabcde)))
  check("\\uA", "", JavaScript())(Sequence(Backslash(Unknown('u')), Literal('A')))
  error("\\uA", "", DotNet(), Java(), Python(), Ruby())("Invalid backslash escape at 2")
  check("\\u{41}", "", Ruby())(Backslash(Escape(UnicodeBracket, 0x41)))
  // Ruby expands `\u{...}` of several code points into their escapes before reading the pattern.
  check("\\u{41 42}", "", Ruby())(UnicodeList(Seq(escapeA, escapeB)))
  checkSameTree("\\u{ 41  42 }", "\\u{41 42}", "", Ruby())(UnicodeList(Seq(escapeA, escapeB)))
  check("[\\u{41 42}]", "", Ruby())(Class(false, ClassUnicodeList(Seq(classEscape(0x41), classEscape(0x42)))))
  check("(\\u{41 42})", "", Ruby())(Group(IndexedCapture, UnicodeList(Seq(escapeA, escapeB))))
  // Ruby reads `\c`, `\C-` and `\M-` before the expansion, and takes only the escapes of a byte after them.
  error("\\C-\\u{41 42}", "", Ruby())("Invalid backslash escape at 3")
  error("\\C-\\u{41}", "", Ruby())("Invalid backslash escape at 3")
  error("\\c\\u{41}", "", Ruby())("Invalid backslash escape at 2")
  error("\\M-\\u{41}", "", Ruby())("Invalid backslash escape at 3")
  error("[\\C-\\u{41}]", "", Ruby())("Invalid backslash escape at 4")
  error("\\C-\\u0041", "", Ruby())("Invalid backslash escape at 3")
  error("\\C-\\.", "", Ruby())("Invalid backslash escape at 3")
  error("[\\C-\\b]", "", Ruby())("Invalid backslash escape at 4")
  checkSameTree("\\C-\\t\\M-\\101", "\\C-\\x09\\M-\\x41", "", Ruby()):
    Sequence(Backslash(Escape(ControlDash, 0x09)), Backslash(Escape(Meta, 0xc1)))
  // A range in a class takes the escape at an end of the list.
  check("[\\u{41 42}-z]", "", Ruby()):
    Class(false, ClassUnicodeList(Seq(classEscape(0x41), classRange(classEscape(0x42), ClassLiteral('z')))))
  check("[A-\\u{41 42}]", "", Ruby()):
    Class(false, ClassUnicodeList(Seq(classRange(ClassLiteral('A'), classEscape(0x41)), classEscape(0x42))))
  check("[0-\\u{41 42}-z]", "", Ruby()):
    val ranges = Seq(classRange(ClassLiteral('0'), classEscape(0x41)), classRange(classEscape(0x42), ClassLiteral('z')))
    Class(false, ClassUnicodeList(ranges))
  checkSameTree("[\\u{30 31}-\\u{41  42}]", "[\\u{30 31}-\\u{41 42}]", "", Ruby()):
    val items = Seq(classEscape(0x30), classRange(classEscape(0x31), classEscape(0x41)), classEscape(0x42))
    Class(false, ClassUnicodeList(items))
  check("[\\u{30 31}-\\u{41 42}-\\u{43 44}]", "", Ruby()):
    val ranges = Seq(classRange(classEscape(0x31), classEscape(0x41)), classRange(classEscape(0x42), classEscape(0x43)))
    Class(false, ClassUnicodeList(classEscape(0x30) +: ranges :+ classEscape(0x44)))
  check("[[a]-\\u{41 42}-D]", "", Ruby()):
    val list = ClassUnicodeList(Seq(classEscape(0x41), classRange(classEscape(0x42), ClassLiteral('D'))))
    Class(false, ClassUnion(ClassNest(false, ClassLiteral('a')), ClassLiteral('-'), list))
  check("[\\u{41 42}-[a]]", "", Ruby()):
    val list = ClassUnicodeList(Seq(classEscape(0x41), classEscape(0x42)))
    Class(false, ClassUnion(list, ClassLiteral('-'), ClassNest(false, ClassLiteral('a'))))
  error("[a-\\u{41 42}]", "", Ruby())("Out of order class range at 1")
  error("[\\u{41 42}-\\w]", "", Ruby())("Invalid class range at 1")
  error("[\\w-\\u{41 42}]", "", Ruby())("Invalid class range at 1")
  // So a quantifier after it repeats the last code point, which the IR builder takes.
  check("\\u{41 42}*", "", Ruby())(Repeat(UnicodeList(Seq(escapeA, escapeB)), Star(Greedy)))
  checkSameTree("\\u{41 42}+ *", "\\u{41 42}+*", "x", Ruby()):
    Repeat(Repeat(UnicodeList(Seq(escapeA, escapeB)), Plus(Greedy)), Star(Greedy))
  // Ruby separates the code points by ASCII spaces, and reads at most six digits for each.
  checkSameTree("\\u{\n41\t\r\u000b\f42\n}", "\\u{41 42}", "", Ruby())(UnicodeList(Seq(escapeA, escapeB)))
  checkSameTree("\\u{41\n42}", "\\u{41 42}", "x", Ruby())(UnicodeList(Seq(escapeA, escapeB)))
  checkSameTree("\\u{000041}", "\\u{41}", "", Ruby())(Backslash(Escape(UnicodeBracket, 0x41)))
  error("\\u{0000041}", "", Ruby())("Invalid backslash escape at 3")
  error("\\u{41\u00a042}", "", Ruby())("Invalid backslash escape at 5")
  error("\\u{41\u001c42}", "", Ruby())("Invalid backslash escape at 5")
  error("\\u{}", "", Ruby())("Invalid backslash escape at 4")
  error("\\u{110000}", "u", JavaScript())("Code point too large at 3")
  error("\\u{110000}", "", Ruby())("Code point too large at 3")
  error("\\uD800", "", Ruby())("Invalid Unicode escape at 1")
  check("\\uD83D\\uDE00", "", Java())(Backslash(Escape(UnicodeHex4Pair, 0x1f600)))
  check("\\uD83D\\uDE00", "u", JavaScript())(Backslash(Escape(UnicodeHex4Pair, 0x1f600)))
  check("\\uD83D\\uDE00", "", DotNet(), JavaScript(), Python()):
    Sequence(Backslash(Escape(UnicodeHex4, 0xd83d)), Backslash(Escape(UnicodeHex4, 0xde00)))
  error("\\U00110000", "", Python())("Code point too large at 1")
  check("\\v", "", Java(), PCRE(), Perl())(Backslash(EscapeClass(Vertical)))
  check("\\v", "", DotNet(), JavaScript(), Python(), Ruby())(Backslash(Escape(Single('v'), 0x0b)))
  check("\\w", "", All*)(Backslash(EscapeClass(Word)))
  check("\\xAB", "", All*)(Backslash(Escape(Hex2, 0xab)))
  // The case of the hex digits is not kept.
  checkSameTree("\\x7f", "\\x7F", "", All*)(Backslash(Escape(Hex2, 0x7f)))
  checkSameTree("\\u000d", "\\u000D", "", DotNet(), Java(), JavaScript(), Python(), Ruby()):
    Backslash(Escape(UnicodeHex4, 0x0d))
  checkSameTree("\\U0001f600", "\\U0001F600", "", Python())(Backslash(Escape(UnicodeHex8, 0x1f600)))
  checkSameTree("\\uD83D\\ude00", "\\uD83D\\uDE00", "", Java())(Backslash(Escape(UnicodeHex4Pair, 0x1f600)))
  checkSameTree("\\uD83D\\ude00", "\\uD83D\\uDE00", "u", JavaScript())(Backslash(Escape(UnicodeHex4Pair, 0x1f600)))
  checkSameTree("\\u{0041}", "\\u{41}", "u", JavaScript())(Backslash(Escape(UnicodeBracket, 0x41)))
  checkSameTree("\\u{0041}", "\\u{41}", "", Ruby())(Backslash(Escape(UnicodeBracket, 0x41)))
  checkSameTree("\\x{0041}", "\\x{41}", "", Java(), PCRE(), Perl())(Backslash(Escape(HexBracket, 0x41)))
  checkSameTree("\\o{0101}", "\\o{101}", "", PCRE(), Perl())(Backslash(Escape(Octal, 0x41)))
  checkSameTree("\\N{U+0041}", "\\N{U+41}", "", Perl())(Backslash(Escape(NamedHex, 0x41)))
  checkSameTree("\\01", "\\001", "", PCRE(), Python())(Backslash(Escape(BareOctal, 1)))
  check("\\xA", "", PCRE(), Perl(), Ruby())(Backslash(Escape(Hex1, 0x0a)))
  check("\\x", "", Perl())(Backslash(Escape(Hex0, 0x00)))
  check("\\xG", "", JavaScript())(Sequence(Backslash(Unknown('x')), Literal('G')))
  error("\\xG", "", DotNet(), Java(), PCRE(), Python(), Ruby())("Invalid backslash escape at 2")
  error("\\xA", "", DotNet(), Java(), Python())("Invalid backslash escape at 2")
  checkSameTree("\\x{}", "\\x{0}", "", Perl())(Backslash(Escape(HexBracket, 0x00)))
  error("\\x{}", "", Java(), PCRE())("Invalid backslash escape at 3")
  checkSameTree("\\x{ 41 }", "\\x{41}", "", PCRE(), Perl())(Backslash(Escape(HexBracket, 0x41)))
  checkSameTree("\\x{4G}", "\\x{4}", "", Perl())(Backslash(Escape(HexBracket, 0x04)))
  error("\\x{4G}", "", Java(), PCRE())("Invalid backslash escape at 4")
  // Perl skips an underscore before a digit (checked with Perl).
  checkSameTree("\\x{4_1}", "\\x{41}", "", Perl())(Backslash(Escape(HexBracket, 0x41)))
  checkSameTree("\\x{_41_}", "\\x{41}", "", Perl())(Backslash(Escape(HexBracket, 0x41)))
  checkSameTree("\\x{4__1}", "\\x{4}", "", Perl())(Backslash(Escape(HexBracket, 0x04)))
  checkSameTree("\\o{1_01}", "\\o{101}", "", Perl())(Backslash(Escape(Octal, 0x41)))
  error("\\x{4_1}", "", PCRE())("Invalid backslash escape at 4")
  error("\\x{100}", "", PCRE())("Code point too large at 3")
  check("\\x{10FFFF}", "u", PCRE())(Backslash(Escape(HexBracket, 0x10ffff)))
  // PCRE2 disallows a surrogate in UTF mode.
  error("\\x{D800}", "u", PCRE())("Invalid Unicode escape at 3")
  error("\\o{154000}", "u", PCRE())("Invalid Unicode escape at 3")
  error("\\N{U+DFFF}", "u", PCRE())("Invalid Unicode escape at 5")
  error("\\x{110000}", "", Java())("Code point too large at 3")
  check("\\x{110000}", "", Perl())(Backslash(Escape(HexBracket, 0x110000)))
  checkSameTree("\\o{8}", "\\o{0}", "", Perl())(Backslash(Escape(Octal, 0x00)))
  error("\\o{8}", "", PCRE())("Invalid backslash escape at 3")
  error("\\o{}", "", PCRE(), Perl())("Invalid backslash escape at 3")
  check("\\x{ABCD}", "", Java(), Perl())(Backslash(Escape(HexBracket, 0xabcd)))
  check("\\x{ABCD}", "u", PCRE())(Backslash(Escape(HexBracket, 0xabcd)))
  check("\\z", "", DotNet(), Java(), PCRE(), Perl(), Python(), Ruby())(Backslash(Assert(LowerEnd)))
  check("\\B", "", All*)(Backslash(Assert(NonBoundary(None))))
  check("\\B{g}", "", Perl())(Backslash(Assert(NonBoundary(Some(GModifier)))))
  check("\\B{gcb}", "", Perl())(Backslash(Assert(NonBoundary(Some(GcbModifier)))))
  check("\\B{lb}", "", Perl())(Backslash(Assert(NonBoundary(Some(LbModifier)))))
  check("\\B{wb}", "", Perl())(Backslash(Assert(NonBoundary(Some(WbModifier)))))
  check("\\B{sb}", "", Perl())(Backslash(Assert(NonBoundary(Some(SbModifier)))))
  check("\\D", "", All*)(Backslash(EscapeClass(NonDigit)))
  // A quoting or case command is a trivia.
  checkSameTree("\\E", "", "", PCRE())(Sequence())
  checkSameTree("a\\E", "a", "", Perl())(Literal('a'))
  checkPerlString("\\E", "")(Backslash(Unknown('E')))
  checkSameTree("\\FA", "a", "", Perl())(Literal('a'))
  checkPerlString("\\F", "")(Backslash(Unknown('F')))
  check("\\G", "", DotNet(), Java(), PCRE(), Perl(), Ruby())(Backslash(Assert(Sticky)))
  check("\\H", "", Java(), PCRE(), Perl())(Backslash(EscapeClass(NonHorizontal)))
  check("\\H", "", Ruby())(Backslash(EscapeClass(NonHexDigit)))
  check("\\K", "", PCRE(), Perl(), Ruby())(Backslash(Assert(Cut)))
  checkSameTree("\\LA", "a", "", Perl())(Literal('a'))
  checkPerlString("\\L", "")(Backslash(Unknown('L')))
  check("\\P{Letter}", "", DotNet(), Java(), PCRE(), Perl(), Ruby())(
    Backslash(EscapeClass(NonUnicodeProperty("Letter")))
  )
  check("\\P{Letter}", "u", JavaScript())(Backslash(EscapeClass(NonUnicodeProperty("Letter"))))
  check("\\P{Script=Hira}", "", DotNet(), Java(), PCRE(), Perl(), Ruby()):
    Backslash(EscapeClass(NonUnicodePropertyValue("Script", "Hira")))
  check("\\P{Script=Hira}", "u", JavaScript())(Backslash(EscapeClass(NonUnicodePropertyValue("Script", "Hira"))))
  check("\\PL", "", Java(), PCRE(), Perl(), BoostRegex())(Backslash(EscapeClass(NonUnicodeBareProperty("L"))))
  // `\Q` and `\E` are trivia, and the characters between them are literals.
  checkSameTree("\\Qab\\E", "ab", "", Java(), PCRE())(Sequence(Literal('a'), Literal('b')))
  checkSameTree("\\Qab", "ab", "", Java(), PCRE())(Sequence(Literal('a'), Literal('b')))
  check("\\Q\\\\\\E", "", Java(), PCRE())(Sequence(Literal('\\'), Literal('\\')))
  checkSameTree("\\Q\\E", "", "", Java(), PCRE())(Sequence())
  check("(\\Q)\\E)", "x", Java())(Group(IndexedCapture, Literal(')')))
  // A quantifier after `\E` repeats the last character, and the one after an empty quote or `\E` out of a quote the
  // node before them.
  checkSameTree("\\Qab\\E*", "ab*", "", Java(), PCRE())(Sequence(Literal('a'), Repeat(Literal('b'), Star(Greedy))))
  checkSameTree("\\Qab\\E #c\n{2}", "ab{2}", "x", Java()):
    Sequence(Literal('a'), Repeat(Literal('b'), Exact(2, Greedy)))
  checkSameTree("\\Qa\\E*{2}", "a*", "", Java())(Repeat(Literal('a'), Star(Greedy)))
  checkSameTree("\\Qa\\E* {2}", "a*", "x", Java())(Repeat(Literal('a'), Star(Greedy)))
  error("\\Qa\\E**", "", Java(), PCRE())("Nested quantifier at 6")
  checkSameTree("a\\Q\\E*", "a*", "", Java(), PCRE())(Repeat(Literal('a'), Star(Greedy)))
  checkSameTree("a\\E+", "a+", "", PCRE())(Repeat(Literal('a'), Plus(Greedy)))
  error("\\Q\\E*", "", Java(), PCRE())("Nothing to repeat at 4")
  // Perl's lexer applies the commands of a regex literal to its text, and the commands are trivia.
  checkSameTree("\\Qa.\\E", "a\\.", "", Perl())(Sequence(Literal('a'), Backslash(Escape(Single('.'), '.'))))
  checkSameTree("\\Q\\d\\E", "\\\\d", "", Perl())(Sequence(Backslash(Escape(Single('\\'), '\\')), Literal('d')))
  checkSameTree("\\Q(\\E", "\\(", "", Perl())(Backslash(Escape(Single('('), '(')))
  checkSameTree("\\U\\d", "\\D", "", Perl())(Backslash(EscapeClass(NonDigit)))
  checkSameTree("x\\Uab\\Ey", "xABy", "", Perl())(Sequence(Literal('x'), Literal('A'), Literal('B'), Literal('y')))
  checkSameTree("\\Ua*\\E", "A*", "", Perl())(Repeat(Literal('A'), Star(Greedy)))
  checkSameTree("\\Uab\\E*", "AB*", "", Perl())(Sequence(Literal('A'), Repeat(Literal('B'), Star(Greedy))))
  checkSameTree("\\Ua\\Qb.\\E\\E", "AB\\.", "", Perl()):
    Sequence(Literal('A'), Literal('B'), Backslash(Escape(Single('.'), '.')))
  // `\u` and `\l` change only the next character.
  checkSameTree("\\u2028", "2028", "", Perl())(Sequence(Literal('2'), Literal('0'), Literal('2'), Literal('8')))
  checkSameTree("\\uab\\E", "Ab", "", Perl())(Sequence(Literal('A'), Literal('b')))
  checkSameTree("\\ua*", "A*", "", Perl())(Repeat(Literal('A'), Star(Greedy)))
  checkSameTree("\\ua\\ub", "AB", "", Perl())(Sequence(Literal('A'), Literal('B')))
  checkSameTree("\\u\\lab", "Ab", "", Perl())(Sequence(Literal('A'), Literal('b')))
  checkSameTree("\\U\\uab\\E", "AB", "", Perl())(Sequence(Literal('A'), Literal('B')))
  // The lexer swaps `\L\u` and `\U\l`.
  checkSameTree("\\L\\uAB\\E", "Ab", "", Perl())(Sequence(Literal('A'), Literal('b')))
  checkSameTree("\\U\\lab\\E", "aB", "", Perl())(Sequence(Literal('a'), Literal('B')))
  // A command can be in a node, and its range can cross the nodes.
  checkSameTree("\\x\\U4a\\E", "\\x4A", "", Perl())(Backslash(Escape(Hex2, 0x4a)))
  checkSameTree("x\\Ua|b\\Ey", "xA|By", "", Perl()):
    Disjunction(Sequence(Literal('x'), Literal('A')), Sequence(Literal('B'), Literal('y')))
  checkSameTree("(\\Ua)\\E", "(A)", "", Perl())(Group(IndexedCapture, Literal('A')))
  checkSameTree("a\\Ub{2\\E}", "aB{2}", "", Perl())(Sequence(Literal('a'), Repeat(Literal('B'), Exact(2, Greedy))))
  checkSameTree("\\Ua\\Lb", "Ab", "", Perl())(Sequence(Literal('A'), Literal('b')))
  checkSameTree("\\U\\Qab\\E\\E*", "AB*", "", Perl())(Sequence(Literal('A'), Repeat(Literal('B'), Star(Greedy))))
  // The lexer skips an empty command.
  checkSameTree("a\\U\\Eb", "ab", "", Perl())(Sequence(Literal('a'), Literal('b')))
  // A character that a command makes several of is an expansion, whose last character a quantifier repeats.
  check("\\Uß", "", Perl())(Expansion(Seq(Literal('S'), Literal('S'))))
  check("a\\Uß*", "", Perl())(
    Sequence(Literal('a'), Repeat(Expansion(Seq(Literal('S'), Literal('S'))), Star(Greedy)))
  )
  // An escape that takes the first of the characters is in the expansion.
  check("\\c\\Uß+", "", Perl())(
    Repeat(Expansion(Seq(Backslash(Escape(Control('S'), 0x13)), Literal('S'))), Plus(Greedy))
  )
  check("\\x4\\Uﬀ", "", Perl())(Expansion(Seq(Backslash(Escape(Hex2, 0x4f)), Literal('F'))))
  check("\\c\\Uﬃ", "", Perl())(
    Expansion(Seq(Backslash(Escape(Control('F'), 0x06)), Literal('F'), Literal('I')))
  )
  check("\\Q\\Q.\\E\\E", "", Perl())(
    Expansion(Seq('\\', '.').map(c => Backslash(Escape(Single(c), c))))
  )
  check("[\\Uß]", "", Perl())(Class(false, ClassExpansion(Seq(ClassLiteral('S'), ClassLiteral('S')))))
  check("[\\c\\Uﬃ]", "", Perl()):
    val f = ClassBackslashValue(Escape(Control('F'), 0x06))
    Class(false, ClassExpansion(Seq(f, ClassLiteral('F'), ClassLiteral('I'))))
  check("[\\x4\\Uﬀ-J]", "", Perl()):
    val o = ClassBackslashValue(Escape(Hex2, 0x4f))
    Class(false, ClassExpansion(Seq(o, ClassRange(ClassLiteral('F'), ClassLiteral('J')))))
  check("[\\Q\\Q.\\E\\E]", "", Perl()):
    Class(false, ClassExpansion(Seq('\\', '.').map(c => ClassBackslashValue(Escape(Single(c), c)))))
  check("\\Q\\Q\\Q.\\E\\E\\E+", "", Perl())(
    Repeat(Expansion(Seq('\\', '\\', '\\', '.').map(c => Backslash(Escape(Single(c), c)))), Plus(Greedy))
  )
  check("[\\Q\\Q\\Q.\\E\\E\\E]", "", Perl()):
    Class(false, ClassExpansion(Seq('\\', '\\', '\\', '.').map(c => ClassBackslashValue(Escape(Single(c), c)))))
  // A delimiter, a quantifier and a blank are not.
  check("\\c\\Q|\\Ea", "", Perl())(Disjunction(Seq(Backslash(Escape(Control('\\'), 0x1c)), Literal('a'))))
  check("\\c\\Q+\\E", "", Perl())(Repeat(Backslash(Escape(Control('\\'), 0x1c)), Plus(Greedy)))
  check("\\c\\Q\\Q{\\E\\E2}", "", Perl()):
    val backslashes = Expansion(Seq(Backslash(Escape(Control('\\'), 0x1c)), Backslash(Escape(Single('\\'), '\\'))))
    Repeat(backslashes, Exact(2, Greedy))
  check("\\c\\Q\\Q{\\E\\E1,2,3}", "", Perl()):
    val backslashes = Seq(Backslash(Escape(Control('\\'), 0x1c)), Backslash(Escape(Single('\\'), '\\')))
    Sequence(Expansion(backslashes :+ Literal('{')) +: "1,2,3}".map(Literal(_)))
  check("\\c\\Q \\Ea", "x", Perl())(Sequence(Seq(Backslash(Escape(Control('\\'), 0x1c)), Literal('a'))))
  check("\\c\\Q\\E\\Q\\Q \\E\\Ea", "x", Perl()):
    val backslashes = Expansion(Seq(Backslash(Escape(Control('\\'), 0x1c)), Backslash(Escape(Single('\\'), '\\'))))
    Sequence(Seq(backslashes, Literal('a')))
  check("[\\c\\Q]\\E", "", Perl())(Class(false, ClassBackslashValue(Escape(Control('\\'), 0x1c))))
  check("[\\c\\Q-\\Ez]", "", Perl()):
    Class(false, ClassRange(ClassBackslashValue(Escape(Control('\\'), 0x1c)), ClassLiteral('z')))
  check("[\\c\\Q-\\E]", "", Perl()):
    Class(false, ClassExpansion(Seq(ClassBackslashValue(Escape(Control('\\'), 0x1c)), ClassLiteral('-'))))
  check("[\\c\\Q-\\E ]", "xx", Perl()):
    Class(false, ClassExpansion(Seq(ClassBackslashValue(Escape(Control('\\'), 0x1c)), ClassLiteral('-'))))
  check("[\\c\\Q-\\E z]", "xx", Perl()):
    Class(false, ClassRange(ClassBackslashValue(Escape(Control('\\'), 0x1c)), ClassLiteral('z')))
  check("[\\c\\Q-\\E\\d]", "", Perl()):
    val hyphen = ClassExpansion(Seq(ClassBackslashValue(Escape(Control('\\'), 0x1c)), ClassLiteral('-')))
    Class(false, ClassUnion(hyphen, ClassBackslashClass(Digit)))
  // A `-` after the end of a range is a character, but not after another value.
  check("[\\x01-\\c\\Q-\\Ez]", "", Perl()):
    val range = ClassRange(ClassBackslashValue(Escape(Hex2, 1)), ClassBackslashValue(Escape(Control('\\'), 0x1c)))
    Class(false, ClassUnion(ClassExpansion(Seq(range, ClassLiteral('-'))), ClassLiteral('z')))
  error("[\\c\\Q-\\E\\c\\Q\\Q-\\E\\E ]", "", Perl())("Out of order class range at 1")
  check("[\\c\\Q \\Ea]", "", Perl()):
    val space = ClassExpansion(Seq(ClassBackslashValue(Escape(Control('\\'), 0x1c)), ClassLiteral(' ')))
    Class(false, ClassUnion(space, ClassLiteral('a')))
  check("[\\c\\Q \\Ea]", "xx", Perl()):
    Class(false, ClassUnion(ClassBackslashValue(Escape(Control('\\'), 0x1c)), ClassLiteral('a')))
  // The other nodes, and the bytes of a character that `\Q` quotes twice, are not.
  for (s, dialect, pos) <- Seq(
      ("\\p\\Uß", Perl(), 4),
      ("[\\p\\Uß]", Perl(), 5),
      ("\\Q\\Qé", Perl(utf8 = false), 4),
      ("[\\Q\\Qé\\E\\E]", Perl(utf8 = false), 5)
    )
  do
    test(s"Parser.parse: /$s/ in $dialect splits a character"):
      interceptMessage[SplitCharacterException](s"Character split across nodes at $pos")(parse(s, "", dialect))
  checkPerlString("\\Qa.\\E", "")(Sequence(Backslash(Unknown('Q')), Literal('a'), Dot(), Backslash(Unknown('E'))))
  checkPerlString("\\U\\d", "")(Sequence(Backslash(Unknown('U')), Backslash(EscapeClass(Digit))))
  check("\\N", "", PCRE(), Perl())(Backslash(EscapeClass(NonNewline)))
  error("\\N", "", Java(), Python())("Invalid backslash escape at 2")
  check("\\N{2}", "", PCRE(), Perl())(Repeat(Backslash(EscapeClass(NonNewline)), Exact(2, Greedy)))
  check("\\N{ ,\t2 }", "", PCRE(), Perl())(Repeat(Backslash(EscapeClass(NonNewline)), MaxBounded(2, Greedy)))
  error("\\N{1,2,3}", "", PCRE())("Invalid backslash escape at 3")
  check("\\N{1,2,3}", "", Perl())(Backslash(EscapeClass(CharName("1,2,3"))))
  check("\\N{U+41}", "", Perl())(Backslash(Escape(NamedHex, 0x41)))
  check("\\N{U+41}", "u", PCRE())(Backslash(Escape(NamedHex, 0x41)))
  error("\\N{U+41}", "", PCRE())("Invalid backslash escape at 3")
  error("\\N{U+}", "", Perl())("Invalid backslash escape at 5")
  // Perl skips an underscore only between digits here (checked with Perl).
  checkSameTree("\\N{U+0_0_4_1}", "\\N{U+41}", "", Perl())(Backslash(Escape(NamedHex, 0x41)))
  error("\\N{U+_41}", "", Perl())("Invalid backslash escape at 5")
  error("\\N{U+41_}", "", Perl())("Invalid backslash escape at 7")
  error("\\N{U+4__1}", "", Perl())("Invalid backslash escape at 6")
  error("\\N{U+4_1}", "u", PCRE())("Invalid backslash escape at 6")
  // PCRE and Perl skip the blanks after `{` and before `}` (checked with PCRE and Perl).
  for s <- Seq("\\N{ U+41}", "\\N{U+41 }", "\\N{ \tU+41\t }") do
    checkSameTree(s, "\\N{U+41}", "", Perl())(Backslash(Escape(NamedHex, 0x41)))
    checkSameTree(s, "\\N{U+41}", "u", PCRE())(Backslash(Escape(NamedHex, 0x41)))
  error("\\N{U+ 41}", "", Perl())("Invalid backslash escape at 5")
  error("\\N{U+4 1}", "", Perl())("Invalid backslash escape at 7")
  check("\\N{ LATIN SMALL LETTER A }", "", Perl())(Backslash(EscapeClass(CharName(" LATIN SMALL LETTER A "))))

  def namedHex(value: Int): NodeData = Backslash(Escape(NamedHex, value))
  def classNamedHex(value: Int): ClassItemData.ClassValue = ClassBackslashValue(Escape(NamedHex, value))
  val classAB: ClassItemData = ClassNamedSequence(classNamedHex(0x41), classNamedHex(0x42))
  check("\\N{U+41.42}", "", Perl())(NamedSequence(namedHex(0x41), namedHex(0x42)))
  checkSameTree("\\N{ U+4_1.0_42.43 }", "\\N{U+41.42.43}", "", Perl()):
    NamedSequence(namedHex(0x41), namedHex(0x42), namedHex(0x43))
  check("\\N{U+41.42}*", "", Perl())(Repeat(NamedSequence(namedHex(0x41), namedHex(0x42)), Star(Greedy)))
  error("\\N{U+41.42}", "u", PCRE())("Invalid backslash escape at 7")
  error("\\N{U+41.}", "", Perl())("Invalid backslash escape at 8")
  error("\\N{U+.41}", "", Perl())("Invalid backslash escape at 5")
  error("\\N{U+41..42}", "", Perl())("Invalid backslash escape at 8")
  error("\\N{U+41 .42}", "", Perl())("Invalid backslash escape at 8")
  error("\\N{U+41. 42}", "", Perl())("Invalid backslash escape at 8")
  check("[\\N{U+41.42}]", "", Perl())(Class(false, classAB))
  check("[-\\N{U+41.42}C]", "", Perl())(Class(false, ClassUnion(ClassLiteral('-'), classAB, ClassLiteral('C'))))
  check("[\\N{U+41.42} - C]", "xx", Perl()):
    Class(false, ClassUnion(classAB, ClassLiteral('-'), ClassLiteral('C')))
  // Perl takes only the first code point in a negated class, at an end of a range and before `-`.
  check("[^\\N{U+41.42}]", "", Perl())(Class(true, classNamedHex(0x41)))
  check("[\\N{U+41.42}-C]", "", Perl())(Class(false, ClassRange(classNamedHex(0x41), ClassLiteral('C'))))
  check("[A-\\N{U+43.41}]", "", Perl())(Class(false, ClassRange(ClassLiteral('A'), classNamedHex(0x43))))
  check("[\\N{U+41.42}-]", "", Perl())(Class(false, ClassUnion(classNamedHex(0x41), ClassLiteral('-'))))
  check("\\N{LATIN SMALL LETTER A}", "", Java(), Perl(), Python())(
    Backslash(EscapeClass(CharName("LATIN SMALL LETTER A")))
  )
  check("[\\N{LATIN SMALL LETTER A}]", "", Java(), Perl(), Python()):
    Class(false, ClassBackslashClass(CharName("LATIN SMALL LETTER A")))
  error("\\N{}", "", Java(), Perl(), Python())("Invalid backslash escape at 3")
  check("\\R", "", Java(), PCRE(), Perl(), Ruby())(Backslash(EscapeClass(GeneralNewline)))
  check("\\S", "", All*)(Backslash(EscapeClass(NonSpace)))
  check("\\U000ABCDE", "", Python())(Backslash(Escape(UnicodeHex8, 0xabcde)))
  check("\\V", "", Java(), PCRE(), Perl())(Backslash(EscapeClass(NonVertical)))
  check("\\W", "", All*)(Backslash(EscapeClass(NonWord)))
  check("\\X", "", Java(), PCRE(), Perl(), Ruby())(Backslash(EscapeClass(GraphemeCluster)))
  check("\\Z", "", DotNet(), Java(), PCRE(), Perl(), Python(), Ruby())(Backslash(Assert(UpperEnd)))
  check("\\010", "", DotNet(), JavaScript(), PCRE(), Perl(), Python(), Ruby())(Backslash(Escape(BareOctal, 8)))
  checkSameTree("\\010", "\\0010", "", Java())(Backslash(Escape(BareOctal, 8)))
  checkSameTree("\\0", "\\000", "", DotNet(), JavaScript(), PCRE(), Perl(), Python(), Ruby())(
    Backslash(Escape(BareOctal, 0))
  )
  error("\\0", "", Java())("Invalid octal escape at 2")
  check("\\0", "u", JavaScript())(Backslash(Escape(Single('0'), 0)))
  check("[\\0]", "v", JavaScript())(Class(false, ClassBackslashValue(Escape(Single('0'), 0))))
  error("\\00", "u", JavaScript())("Invalid backslash escape at 1")
  checkSameTree("\\0477", "\\00477", "", Java())(Sequence(Backslash(Escape(BareOctal, 39)), Literal('7')))
  check("\\0377", "", Java())(Backslash(Escape(BareOctal, 0xff)))
  check("[\\8]", "", JavaScript(), PCRE(), Perl(), Ruby())(Class(false, ClassBackslashValue(Unknown('8'))))
  error("[\\8]", "", DotNet(), Java(), Python())("Invalid backslash escape at 2")
  error("[\\1]", "", Java())("Invalid backslash escape at 2")
  checkSameTree("[\\1]", "[\\001]", "", DotNet(), JavaScript(), PCRE(), Perl(), Python(), Ruby()):
    Class(false, ClassBackslashValue(Escape(BareOctal, 1)))
  check("\\400", "", DotNet(), Perl())(Backslash(Escape(BareOctal, 0x100)))
  check("\\400", "u", PCRE())(Backslash(Escape(BareOctal, 0x100)))
  error("\\400", "", PCRE(), Python(), Ruby())("Octal escape value too large at 1")
  checkSameTree("\\10", "\\010", "", DotNet(), PCRE(), Perl(), Ruby())(Backslash(Escape(BareOctal, 8)))
  checkSameTree("\\18", "\\0018", "", DotNet(), PCRE(), Perl(), Ruby()):
    Sequence(Backslash(Escape(BareOctal, 1)), Literal('8'))
  check("\\123", "", Python())(Backslash(Escape(BareOctal, 83)))
  check("\\128", "", Python())(
    Sequence(Backslash(EscapeBackReference(BareBackReference, IndexedReference(12))), Literal('8'))
  )
  check("()\\11", "", Java()):
    Sequence(
      Group(IndexedCapture, Sequence()),
      Backslash(EscapeBackReference(BareBackReference, IndexedReference(1))),
      Literal('1')
    )
  // Java, PCRE, Perl and Ruby read `\10` by the capture groups opened before it, and .NET by all of them.
  locally:
    val empty = Group(IndexedCapture, Sequence())
    val ref1 = Backslash(EscapeBackReference(BareBackReference, IndexedReference(1)))
    val ref10 = Backslash(EscapeBackReference(BareBackReference, IndexedReference(10)))
    val octal10 = Backslash(Escape(BareOctal, 8))
    checkSameTree("()" * 9 + "\\10()", "()" * 9 + "\\010()", "", PCRE(), Perl(), Ruby()):
      Sequence(Seq.fill(9)(empty) ++ Seq(octal10, empty)*)
    check("()" * 9 + "\\10()", "", Java())(Sequence(Seq.fill(9)(empty) ++ Seq(ref1, Literal('0'), empty)*))
    check("()" * 9 + "\\10()", "", DotNet())(Sequence(Seq.fill(9)(empty) ++ Seq(ref10, empty)*))
    // .NET's `e` reads the most digits that make a group opened before it.
    check("()" * 9 + "\\10()", "e", DotNet())(Sequence(Seq.fill(9)(empty) ++ Seq(ref1, Literal('0'), empty)*))
    check("()" * 10 + "\\10", "e", DotNet())(Sequence(Seq.fill(10)(empty) :+ ref10*))
    check("()" * 9 + "(\\10)", "", DotNet(), Java(), PCRE(), Perl(), Ruby())(
      Sequence(Seq.fill(9)(empty) :+ Group(IndexedCapture, ref10)*)
    )
    check("(?<a>)" + "()" * 9 + "\\10", "", Java())(
      Sequence(Group(NamedCapture(Angle, "a"), Sequence()) +: Seq.fill(9)(empty) :+ ref10*)
    )
    error("(?<a>)" + "()" * 9 + "\\10", "", Ruby())("Numbered reference with named capture at 25")
    // A branch reset counts its alternative with the most groups, and a plain group does not count with `n`.
    checkSameTree("(?|()|()())" + "()" * 7 + "\\10", "(?|()|()())" + "()" * 7 + "\\010", "", PCRE())(
      Sequence(Command(CommandKind.BranchReset(empty, Sequence(empty, empty))) +: Seq.fill(7)(empty) :+ octal10*)
    )
    check("(?|()()|())" + "()" * 8 + "\\10", "", PCRE(), Perl())(
      Sequence(Command(CommandKind.BranchReset(Sequence(empty, empty), empty)) +: Seq.fill(8)(empty) :+ ref10*)
    )
    val enable = Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(explicitCapture = true), None)))
    val disable = Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(), Some(FlagSet(explicitCapture = true)))))
    checkSameTree("(?n)" + "()" * 10 + "\\10", "(?n)" + "()" * 10 + "\\010", "", PCRE(), Perl()):
      Sequence((enable +: Seq.fill(10)(empty) :+ octal10)*)
    checkSameTree("()" * 10 + "\\10", "()" * 10 + "\\010", "n", Perl())(Sequence(Seq.fill(10)(empty) :+ octal10*))
    checkSameTree("(?n)" + "()" * 9 + "(?-n)()\\10", "(?n)" + "()" * 9 + "(?-n)()\\010", "", PCRE(), Perl()):
      Sequence(((enable +: Seq.fill(9)(empty)) ++ Seq(disable, empty, octal10))*)
  error("()\\2", "u", JavaScript())("Invalid back-reference at 3")
  check("\\2147483648", "", JavaScript()):
    Sequence(
      Backslash(Escape(BareOctal, 0x8c)),
      Literal('7'),
      Literal('4'),
      Literal('8'),
      Literal('3'),
      Literal('6'),
      Literal('4'),
      Literal('8')
    )
  check("()\\99999999999", "", Ruby()):
    Sequence(Group(IndexedCapture, Sequence()) +: Backslash(Unknown('9')) +: Seq.fill(10)(Literal('9'))*)
  check("()\\89", "", Ruby())(Sequence(Group(IndexedCapture, Sequence()), Backslash(Unknown('8')), Literal('9')))
  check("\\9", "", Ruby())(Backslash(EscapeBackReference(BareBackReference, IndexedReference(9))))
  checkSameTree("\\412", "\\0412", "", JavaScript())(Sequence(Backslash(Escape(BareOctal, 33)), Literal('2')))
  // .NET's `e` reads a back-reference to no group opened before it as an octal escape, which stops below 0o400, or as
  // the character.
  checkSameTree("\\1()", "\\001()", "e", DotNet()):
    Sequence(Backslash(Escape(BareOctal, 1)), Group(IndexedCapture, Sequence()))
  // .NET numbers the named groups after the unnamed ones: `(?<n>a)\2(b)` reads `\2` as `n`, and `(a)(?<n>a)\2(c)` reads
  // it as U+0002 before `(c)`, the second group.
  locally:
    val n = Group(NamedCapture(Angle, "n"), Literal('a'))
    val ref1 = Backslash(EscapeBackReference(BareBackReference, IndexedReference(1)))
    val ref2 = Backslash(EscapeBackReference(BareBackReference, IndexedReference(2)))
    check("(?<n>a)\\2(b)", "e", DotNet())(Sequence(n, ref2, Group(IndexedCapture, Literal('b'))))
    checkSameTree("(a)(?<n>a)\\2(c)", "(a)(?<n>a)\\002(c)", "e", DotNet()):
      Sequence(
        Group(IndexedCapture, Literal('a')),
        n,
        Backslash(Escape(BareOctal, 2)),
        Group(IndexedCapture, Literal('c'))
      )
    check("(?<2>a)\\2", "e", DotNet())(Sequence(Group(NamedCapture(Angle, "2"), Literal('a')), ref2))
    check("(a)" * 12 + "\\13", "e", DotNet()):
      Sequence(Seq.fill(12)(Group(IndexedCapture, Literal('a'))) ++ Seq(ref1, Literal('3'))*)
  checkSameTree("\\412", "\\0412", "e", DotNet())(Sequence(Backslash(Escape(BareOctal, 33)), Literal('2')))
  check("\\8", "e", DotNet())(Backslash(Unknown('8')))
  check("[\\8]", "e", DotNet())(Class(false, ClassBackslashValue(Unknown('8'))))
  check("\\q", "e", DotNet())(Backslash(Unknown('q')))
  check("\\_", "e", DotNet())(Backslash(Unknown('_')))
  error("\\q", "", DotNet())("Invalid backslash escape at 1")
  check("()\\1", "", All*):
    Sequence(Group(IndexedCapture, Sequence()), Backslash(EscapeBackReference(BareBackReference, IndexedReference(1))))
  check("\\1", "", DotNet(), Java(), PCRE(), Perl(), Python(), Ruby()):
    Backslash(EscapeBackReference(BareBackReference, IndexedReference(1)))
  error("\\1", "u", JavaScript())("Invalid back-reference at 1")
  for c <- "/|+*?{}()^$.\\[]" do check(s"\\$c", "", All*)(Backslash(Escape(Single(c), c.toInt)))
  check("\\y", "", JavaScript(), Perl(), Ruby())(Backslash(Unknown('y')))
  check("\\:", "", All*)(Backslash(Unknown(':')))
  check("\\_", "", Java(), JavaScript(), PCRE(), Perl(), Python(), Ruby())(Backslash(Unknown('_')))
  error("\\_", "", DotNet())("Invalid backslash escape at 1")
  error("\\é", "", DotNet())("Invalid backslash escape at 1")
  error("\\:", "u", JavaScript())("Invalid backslash escape at 1")
  error("\\&", "u", JavaScript())("Invalid backslash escape at 1")
  error("\\-", "u", JavaScript())("Invalid backslash escape at 1")
  check("[\\-]", "u", JavaScript())(Class(false, ClassBackslashValue(Unknown('-'))))
  error("[\\:]", "u", JavaScript())("Invalid backslash escape at 2")
  check("[\\:]", "v", JavaScript())(Class(false, ClassBackslashValue(Unknown(':'))))
  check("[\\&]", "v", JavaScript())(Class(false, ClassBackslashValue(Escape(Single('&'), '&'))))
  error("\\E", "", Java())("Invalid backslash escape at 1")
  error("\\M-\\d", "", Ruby())("Invalid backslash escape at 3")
  error("\\gx", "", PCRE(), Perl())("Invalid backslash escape at 2")
  error("\\kx", "", DotNet(), Java(), PCRE(), Perl())("Invalid backslash escape at 2")
  // JavaScript without `u` reads `\x` without two hexadecimal digits as `x` (Annex B).
  check("\\x1", "", JavaScript())(Sequence(Backslash(Unknown('x')), Literal('1')))

  // python-regex's `\g<...>`, `\N{...}` and `\p{...}` are the letters when they are broken.
  check("\\g<1>", "", PythonRegex())(Backslash(EscapeBackReference(GBackReference(Angle), IndexedReference(1))))
  check("\\g<x>", "", PythonRegex())(Backslash(EscapeBackReference(GBackReference(Angle), NamedReference("x"))))
  checkSameTree("\\g <1 >", "\\g<1>", "x", PythonRegex()):
    Backslash(EscapeBackReference(GBackReference(Angle), IndexedReference(1)))
  check("\\g<0>", "", PythonRegex())(Sequence(Backslash(Unknown('g')), Literal('<'), Literal('0'), Literal('>')))
  check("\\g<a-b>", "", PythonRegex()):
    Sequence(Backslash(Unknown('g')), Literal('<'), Literal('a'), Literal('-'), Literal('b'), Literal('>'))
  check("\\g<-1>", "", PythonRegex()):
    Sequence(Backslash(Unknown('g')), Literal('<'), Literal('-'), Literal('1'), Literal('>'))
  check("\\g", "", PythonRegex())(Backslash(Unknown('g')))
  error("[\\g]", "", PythonRegex())("Invalid backslash escape at 2")
  check("\\N{LATIN SMALL LETTER A}", "", PythonRegex(), PythonRegex(Python.Type.Bytes)):
    Backslash(EscapeClass(CharName("LATIN SMALL LETTER A")))
  check("\\N", "", PythonRegex())(Backslash(Unknown('N')))
  check("\\N{x", "", PythonRegex())(Sequence(Backslash(Unknown('N')), Literal('{'), Literal('x')))
  check("[\\N]", "", PythonRegex())(Class(false, ClassBackslashValue(Unknown('N'))))
  check("\\p{L}", "", PythonRegex())(Backslash(EscapeClass(UnicodeProperty("L"))))
  checkSameTree("\\p{^L}", "\\P{L}", "", PythonRegex())(Backslash(EscapeClass(NonUnicodeProperty("L"))))
  checkSameTree("\\P{^L}", "\\p{L}", "", PythonRegex())(Backslash(EscapeClass(UnicodeProperty("L"))))
  checkSameTree("\\P{sc:Latin}", "\\P{sc=Latin}", "", PythonRegex()):
    Backslash(EscapeClass(NonUnicodePropertyValue("sc", "Latin")))
  check("\\p{NV=1/2}", "", PythonRegex())(Backslash(EscapeClass(UnicodePropertyValue("NV", "1/2"))))
  check("\\p{Lowercase Letter}", "", PythonRegex())(Backslash(EscapeClass(UnicodeProperty("Lowercase Letter"))))
  checkSameTree("\\p { L }", "\\p{L}", "x", PythonRegex())(Backslash(EscapeClass(UnicodeProperty("L"))))
  check("\\pL", "", PythonRegex())(Backslash(EscapeClass(UnicodeBareProperty("L"))))
  checkSameTree("\\P L", "\\PL", "x", PythonRegex())(Backslash(EscapeClass(NonUnicodeBareProperty("L"))))
  check("\\pX", "", PythonRegex())(Sequence(Backslash(Unknown('p')), Literal('X')))
  check("\\P", "", PythonRegex())(Backslash(Unknown('P')))
  check("\\p{L", "", PythonRegex())(Sequence(Backslash(Unknown('p')), Literal('{'), Literal('L')))
  // The literal `{` after the letter starts a fuzzy constraint (e.g. `{s` as the constraint `s`).
  error("\\p{sc=}", "", PythonRegex())("Expected } at 4")
  // python-regex's other escapes.
  check("\\L<x>", "", PythonRegex())(Backslash(EscapeClass(NamedList("x"))))
  checkSameTree("\\L <1 >", "\\L<1>", "x", PythonRegex())(Backslash(EscapeClass(NamedList("1"))))
  error("\\L", "", PythonRegex())("Invalid backslash escape at 2")
  error("[\\L]", "", PythonRegex())("Invalid backslash escape at 2")
  check("\\h", "", PythonRegex())(Backslash(EscapeClass(POSIXBlank)))
  error("\\H", "", PythonRegex())("Invalid backslash escape at 1")
  check("\\m", "", PythonRegex())(Backslash(Assert(WordStart)))
  check("\\M", "", PythonRegex())(Backslash(Assert(WordEnd)))
  error("[\\m]", "", PythonRegex())("Invalid escape sequence at 1")
  error("\\m", "", Python())("Invalid backslash escape at 1")
  check("\\777", "", PythonRegex())(Backslash(Escape(BareOctal, 0x1ff)))
  check("\\u0100", "", PythonRegex(Python.Type.Bytes))(Backslash(Escape(UnicodeHex4, 0x100)))
  error("\\e", "", PythonRegex())("Invalid backslash escape at 1")
  check("\\_", "", PythonRegex())(Backslash(Unknown('_')))

  // ICU's escapes: an unknown letter is the letter, and `\cX` is the low five bits of `X`.
  check("\\y\\K\\g\\E", "", ICU())(Sequence("yKgE".map(c => Backslash(Unknown(c)))*))
  check("\\ca\\c?", "", ICU())(Sequence(Backslash(Escape(Control('a'), 0x01)), Backslash(Escape(Control('?'), 0x1f))))
  check("a\\c", "", ICU())(Sequence(Literal('a'), Backslash(Unknown('c'))))
  check("\\x4g", "", ICU())(Sequence(Backslash(Escape(Hex1, 0x04)), Literal('g')))
  check("\\x4 1", "x", ICU())(Sequence(Backslash(Escape(Hex1, 0x04)), Literal('1')))
  check("\\U0001F600", "", ICU())(Backslash(Escape(UnicodeHex8, 0x1f600)))
  check("\\p{gc=L}", "", ICU())(Backslash(EscapeClass(UnicodeProperty("gc=L"))))
  checkSameTree("\\P { L }", "\\P{ L }", "x", ICU())(Backslash(EscapeClass(NonUnicodeProperty(" L "))))
  error("\\pL", "", ICU())("Invalid backslash escape at 2")
  error("\\p{L", "", ICU())("Invalid backslash escape at 4")
  error("\\0", "", ICU())("Invalid octal escape at 2")
  // ICU reads the digits of a back-reference while the number is below the groups so far.
  check("(a)\\10", "", ICU()):
    Sequence(
      Group(IndexedCapture, Literal('a')),
      Backslash(EscapeBackReference(BareBackReference, IndexedReference(1))),
      Literal('0')
    )
  check(s"${"(a)" * 10}\\11", "", ICU()):
    Sequence(
      (Seq.fill(10)(Group(IndexedCapture, Literal('a'))) :+
        Backslash(EscapeBackReference(BareBackReference, IndexedReference(11))))*
    )

  // Boost.Regex's escapes: an unknown letter is the letter, and `\cX` is `X` modulo 32.
  val U32Regex: BoostRegex = BoostRegex(BoostRegex.Type.U32Regex)
  check("\\y\\j\\o\\E", "", BoostRegex())(Sequence("yjoE".map(c => Backslash(Unknown(c)))*))
  check("\\c1\\c?", "", BoostRegex())(
    Sequence(Backslash(Escape(Control('1'), 0x11)), Backslash(Escape(Control('?'), 0x1f)))
  )
  error("a\\c", "", BoostRegex())("Invalid backslash escape at 3")
  check("\\l\\u\\L\\U", "", BoostRegex()):
    Sequence(
      Backslash(EscapeClass(Lower)),
      Backslash(EscapeClass(Upper)),
      Backslash(EscapeClass(NonLower)),
      Backslash(EscapeClass(NonUpper))
    )
  // The AST does not keep `` \` `` and `\'`, which are `\A` and `\z`.
  checkSameTree("\\<\\>\\`\\'", "\\<\\>\\A\\z", "", BoostRegex()):
    Sequence(
      Backslash(Assert(WordStart)),
      Backslash(Assert(WordEnd)),
      Backslash(Assert(Begin)),
      Backslash(Assert(LowerEnd))
    )
  check("\\<\\>\\`\\'", "", JavaScript(), Java(), DotNet(), PCRE(), Perl(), Ruby(), ICU()):
    Sequence("<>`'".map(c => Backslash(Unknown(c)))*)
  check("\\x4g", "", BoostRegex())(Sequence(Backslash(Escape(Hex1, 0x04)), Literal('g')))
  error("\\x", "", BoostRegex())("Invalid backslash escape at 2")
  // `char` reads a number as `std::istream` does, and its `\x{...}` is at most `\x{7f}`, since `char` is signed.
  checkSameTree("\\x{ +41}\\x 41\\x{0x41}\\x{0X41}\\x80", "\\x{41}\\x041\\x{41}\\x{41}\\x80", "", BoostRegex()):
    Sequence(
      Backslash(Escape(HexBracket, 0x41)),
      Backslash(Escape(Hex2, 0x04)),
      Literal('1'),
      Backslash(Escape(HexBracket, 0x41)),
      Backslash(Escape(HexBracket, 0x41)),
      Backslash(Escape(Hex2, 0x80))
    )
  error("\\x{ 41 }", "", BoostRegex())("Invalid backslash escape at 6")
  error("\\x{-1}", "", BoostRegex())("Invalid backslash escape at 3")
  error("\\x-1", "", BoostRegex())("Invalid backslash escape at 2")
  error("\\x{80}", "", BoostRegex())("Code point too large at 3")
  // `u32regex` reads the digits of Unicode (e.g. the fullwidth `\uff21`), and a code point up to `INT32_MAX`.
  checkSameTree(
    "\\x{100}\\x{\uff21\uff22}\\x{\uff41\uff42}\\x{7fffffff}",
    "\\x{100}\\x{AB}\\x{AB}\\x{7FFFFFFF}",
    "",
    U32Regex
  ):
    Sequence(
      Backslash(Escape(HexBracket, 0x100)),
      Backslash(Escape(HexBracket, 0xab)),
      Backslash(Escape(HexBracket, 0xab)),
      Backslash(Escape(HexBracket, 0x7fffffff))
    )
  error("\\x{ 41}", "", U32Regex)("Invalid backslash escape at 3")
  error("\\x{\uff47}", "", U32Regex)("Invalid backslash escape at 3")
  error("\\x{80000000}", "", U32Regex)("Code point too large at 3")
  // `\0` reads at most three octal digits after it, and the others are back-references of one digit.
  checkSameTree("\\0\\0123\\0128", "\\0000\\0123\\00128", "", BoostRegex()):
    Sequence(
      Backslash(Escape(BareOctal, 0)),
      Backslash(Escape(BareOctal, 0x53)),
      Backslash(Escape(BareOctal, 0x0a)),
      Literal('8')
    )
  error("\\0400", "", BoostRegex())("Octal escape value too large at 1")
  error("\\0200", "", BoostRegex())("Octal escape value too large at 1")
  check("\\0777", "", U32Regex)(Backslash(Escape(BareOctal, 0x1ff)))
  check("(a)\\10", "", BoostRegex()):
    Sequence(
      Group(IndexedCapture, Literal('a')),
      Backslash(EscapeBackReference(BareBackReference, IndexedReference(1))),
      Literal('0')
    )
  // `\g` and `\k` are the same back-reference, whose brackets are `{}`, `<>` or `''`.
  check("\\g1\\k-1\\g{12}\\k<n>\\g'n'\\k{}", "", BoostRegex()):
    Sequence(
      Backslash(EscapeBackReference(GBackReference(Bare), IndexedReference(1))),
      Backslash(EscapeBackReference(KBackReference(Bare), RelativeReference(-1))),
      Backslash(EscapeBackReference(GBackReference(Curly), IndexedReference(12))),
      Backslash(EscapeBackReference(KBackReference(Angle), NamedReference("n"))),
      Backslash(EscapeBackReference(GBackReference(Quote), NamedReference("n"))),
      Backslash(EscapeBackReference(KBackReference(Curly), NamedReference("")))
    )
  // `\g{-0}` refers to the next group, and `char` reads a number as `std::istream` does.
  checkSameTree("\\g{-0}\\g 1\\k{+2}\\g- 1", "\\g{-0}\\g1\\k{2}\\g-1", "", BoostRegex()):
    Sequence(
      Backslash(EscapeBackReference(GBackReference(Curly), RelativeReference(1))),
      Backslash(EscapeBackReference(GBackReference(Bare), IndexedReference(1))),
      Backslash(EscapeBackReference(KBackReference(Curly), IndexedReference(2))),
      Backslash(EscapeBackReference(GBackReference(Bare), RelativeReference(-1)))
    )
  check("\\g{ -1}", "", BoostRegex())(Backslash(EscapeBackReference(GBackReference(Curly), NamedReference(" -1"))))
  error("\\g{-a}", "", BoostRegex())("Invalid backslash escape at 4")
  error("\\g0", "", BoostRegex())("Invalid backslash escape at 2")
  error("\\g 1", "", U32Regex)("Invalid backslash escape at 2")
  error("\\gn", "", BoostRegex())("Invalid backslash escape at 2")
  error("\\k", "", BoostRegex())("Invalid backslash escape at 2")
  error("\\g{1x}", "", BoostRegex())("Invalid backslash escape at 4")
  error("\\k<n", "", BoostRegex())("Invalid backslash escape at 4")
  // `\p` takes a name of one character or in braces, which the IR builder looks up.
  check("\\pL\\P{Lu}\\p{ L u }", "", BoostRegex()):
    Sequence(
      Backslash(EscapeClass(UnicodeBareProperty("L"))),
      Backslash(EscapeClass(NonUnicodeProperty("Lu"))),
      Backslash(EscapeClass(UnicodeProperty(" L u ")))
    )
  check("\\p\u00e9", "", U32Regex)(Backslash(EscapeClass(UnicodeBareProperty("\u00e9"))))
  error("\\p", "", BoostRegex())("Invalid backslash escape at 2")
  error("\\p{L", "", BoostRegex())("Invalid backslash escape at 4")
  check("\\N{newline}\\C\\R\\X", "", BoostRegex()):
    Sequence(
      Backslash(EscapeClass(CharName("newline"))),
      Backslash(EscapeClass(CodeUnit)),
      Backslash(EscapeClass(GeneralNewline)),
      Backslash(EscapeClass(GraphemeCluster))
    )
  error("\\N", "", BoostRegex())("Invalid backslash escape at 2")
