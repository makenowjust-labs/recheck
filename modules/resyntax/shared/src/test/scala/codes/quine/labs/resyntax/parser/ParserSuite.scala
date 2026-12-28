package codes.quine.labs.resyntax.parser

import codes.quine.labs.resyntax.ast.AssertKind.*
import codes.quine.labs.resyntax.ast.BackReferenceStyle.*
import codes.quine.labs.resyntax.ast.BackslashKind.*
import codes.quine.labs.resyntax.ast.BacktrackStrategy.*
import codes.quine.labs.resyntax.ast.CommandKind.InlineFlag
import codes.quine.labs.resyntax.ast.CommandKind.StartOption
import codes.quine.labs.resyntax.ast.EscapeClassKind.*
import codes.quine.labs.resyntax.ast.EscapeStyle.*
import codes.quine.labs.resyntax.ast.ExpectedNodes.*
import codes.quine.labs.resyntax.ast.FlagSet
import codes.quine.labs.resyntax.ast.FlagSetDiff
import codes.quine.labs.resyntax.ast.GroupKind.*
import codes.quine.labs.resyntax.ast.Quantifier.*
import codes.quine.labs.resyntax.ast.Reference.*
import codes.quine.labs.resyntax.charset.UnitMode
import codes.quine.labs.resyntax.dialect.Dialect.*

class ParserSuite extends munit.FunSuite with ParserHelper:

  // Top
  error(")", "", All*)("Unmatched ')' at 0")

  // Comment
  checkSameTree(" ", "", "x", DotNet(), Java(), PCRE(), Perl(), Python(), Ruby())(Sequence())
  checkSameTree("# foo", "", "x", DotNet(), Java(), PCRE(), Perl(), Python(), Ruby())(Sequence())
  checkSameTree("# \\\nfoo", "", "x", Python())(Sequence())
  // Checked with Python.
  error("#\\", "x", Python())("Invalid backslash escape at 1")
  // The whitespace and the comment ends are checked with .NET, Java(), PHP with PCRE2, Perl, Python and Ruby.
  checkSameTree("a\t\n\f\r b", "ab", "x", DotNet(), Java(), PCRE(), Perl(), Python(), Ruby()):
    Sequence(Literal('a'), Literal('b'))
  checkSameTree("a\u000bb", "ab", "x", DotNet(), Java(), PCRE(), Perl(), Python())(Sequence(Literal('a'), Literal('b')))
  check("a\u000bb", "x", Ruby())(Sequence(Literal('a'), Literal(0x0b), Literal('b')))
  check("\u00a0*", "x", DotNet(), Java(), Perl(), Python(), Ruby())(Repeat(Literal(0xa0), Star(Greedy)))
  check("\u00a0*", "xu", PCRE())(Repeat(Literal(0xa0), Star(Greedy)))
  checkSameTree("a\u0085\u200e\u200f\u2028\u2029b", "ab", "x", Perl()):
    Sequence(Literal('a'), Literal('b'))
  checkSameTree("a\u0085\u200e\u200f\u2028\u2029b", "ab", "xu", PCRE()):
    Sequence(Literal('a'), Literal('b'))
  check("a\u2028b", "x", DotNet(), Java(), Python(), Ruby())(Sequence(Literal('a'), Literal(0x2028), Literal('b')))
  check("\u0085*", "x", DotNet(), Java(), Python(), Ruby())(Repeat(Literal(0x85), Star(Greedy)))
  error("\u0085*", "x", Perl())("Nothing to repeat at 1")
  error("\u0085*", "xu", PCRE())("Nothing to repeat at 1")
  // In a byte mode, U+0085 is the bytes C2 85, whose byte 85 the engines skip as whitespace.
  check("\u0085*", "x", PCRE(), Perl(utf8 = false))(Repeat(ByteLiteral(0xc2), Star(Greedy)))
  checkSameTree("#c\r)", "", "x", DotNet(), PCRE(), Perl(), Python(), Ruby())(Sequence())
  error("#c\r)", "x", Java())("Unmatched ')' at 3")
  checkSameTree("#c\r)", "", "xd", Java())(Sequence())
  checkSameTree("(?d)#c\r)", "(?d)", "x", Java()):
    Command(InlineFlag(FlagSetDiff(FlagSet(hasIndices = true), None)))
  error("#c\u0085)", "x", Java())("Unmatched ')' at 3")
  checkSameTree("#c\u2028*", "\u2028*", "x", Java())(Repeat(Literal(0x2028), Star(Greedy)))
  checkSameTree("#c\u0000a", "\u0000a", "x", Java())(Sequence(Literal(0x00), Literal('a')))
  checkSameTree("#c\u0000a", "", "x", DotNet(), PCRE(), Perl(), Python(), Ruby())(Sequence())
  checkSameTree("(*NUL)#c\u0000a", "(*NUL)a", "x", PCRE())(Sequence(Command(StartOption("NUL", None)), Literal('a')))
  checkSameTree("(*CR)#c\n)", "(*CR)", "xu", PCRE())(Command(StartOption("CR", None)))
  error("(*CR)#c\r)", "xu", PCRE())("Unmatched ')' at 8")
  checkSameTree("(*CRLF)#c\r)", "(*CRLF)", "x", PCRE())(Command(StartOption("CRLF", None)))
  error("(*CRLF)#c\r\n)", "x", PCRE())("Unmatched ')' at 11")
  error("(*ANY)#c\u0085)", "xu", PCRE())("Unmatched ')' at 9")
  checkSameTree("(*CR)(*LF)#c\r)", "(*CR)(*LF)", "x", PCRE()):
    Sequence(Command(StartOption("CR", None)), Command(StartOption("LF", None)))
  // Java turns the extended mode on and off in the middle of a pattern.
  checkSameTree("(?x)a b(?-x) c", "(?x)ab(?-x) c", "", Java()):
    Sequence(
      Command(InlineFlag(FlagSetDiff(FlagSet(verbose = true), None))),
      Literal('a'),
      Literal('b'),
      Command(InlineFlag(FlagSetDiff(FlagSet(), Some(FlagSet(verbose = true))))),
      Literal(' '),
      Literal('c')
    )

  // Disjunction:
  check("a|b", "", All*)(Disjunction(Literal('a'), Literal('b')))

  // Sequence:
  check("ab", "", All*)(Sequence(Literal('a'), Literal('b')))
  check("\uD83D\uDE00", "", Java(), Perl(), Python(), Ruby())(Literal(0x1f600))
  check("\uD83D\uDE00", "", DotNet(), JavaScript())(Sequence(Literal(0xd83d), Literal(0xde00)))
  check("\uD83D\uDE00", "u", PCRE())(Literal(0x1f600))
  // A source read by its bytes has its characters, whose bytes the IR builder takes.
  check("\uD83D\uDE00", "", PCRE())(Literal(0x1f600))

  // Repeat:
  check("a*", "", All*)(Repeat(Literal('a'), Star(Greedy)))
  check("a*?", "", All*)(Repeat(Literal('a'), Star(Lazy)))
  check("a*+", "", Java(), PCRE(), Perl(), Python(), Ruby())(Repeat(Literal('a'), Star(Possessive)))
  check("a+", "", All*)(Repeat(Literal('a'), Plus(Greedy)))
  check("a+?", "", All*)(Repeat(Literal('a'), Plus(Lazy)))
  check("a++", "", Java(), PCRE(), Perl(), Python(), Ruby())(Repeat(Literal('a'), Plus(Possessive)))
  check("a?", "", All*)(Repeat(Literal('a'), Question(Greedy)))
  check("a??", "", All*)(Repeat(Literal('a'), Question(Lazy)))
  check("a?+", "", Java(), PCRE(), Perl(), Python(), Ruby())(Repeat(Literal('a'), Question(Possessive)))
  check("a{2}", "", All*)(Repeat(Literal('a'), Exact(2, Greedy)))
  check("a{2}?", "", DotNet(), Java(), JavaScript(), PCRE(), Perl(), Python())(Repeat(Literal('a'), Exact(2, Lazy)))
  check("a{2}?", "", Ruby())(Repeat(Repeat(Literal('a'), Exact(2, Greedy)), Question(Greedy)))
  check("a{2}+", "", Java(), PCRE(), Perl(), Python())(Repeat(Literal('a'), Exact(2, Possessive)))
  check("a{2}+", "", Ruby())(Repeat(Repeat(Literal('a'), Exact(2, Greedy)), Plus(Greedy)))
  check("a{2,}", "", All*)(Repeat(Literal('a'), Unbounded(2, Greedy)))
  check("a{2,}?", "", All*)(Repeat(Literal('a'), Unbounded(2, Lazy)))
  check("a{2,}+", "", Java(), PCRE(), Perl(), Python())(Repeat(Literal('a'), Unbounded(2, Possessive)))
  check("a{2,}+", "", Ruby())(Repeat(Repeat(Literal('a'), Unbounded(2, Greedy)), Plus(Greedy)))
  check("a{2,3}", "", All*)(Repeat(Literal('a'), Bounded(2, 3, Greedy)))
  check("a{2,3}?", "", All*)(Repeat(Literal('a'), Bounded(2, 3, Lazy)))
  check("a{2,3}+", "", Java(), PCRE(), Perl(), Python())(Repeat(Literal('a'), Bounded(2, 3, Possessive)))
  check("a{2,3}+", "", Ruby())(Repeat(Repeat(Literal('a'), Bounded(2, 3, Greedy)), Plus(Greedy)))
  // Ruby repeats these repeats again also in the extended mode.
  check("a{2}?", "x", Ruby())(Repeat(Repeat(Literal('a'), Exact(2, Greedy)), Question(Greedy)))
  check("a{2}+", "x", Ruby())(Repeat(Repeat(Literal('a'), Exact(2, Greedy)), Plus(Greedy)))
  check("a{2,3}+", "x", Ruby())(Repeat(Repeat(Literal('a'), Bounded(2, 3, Greedy)), Plus(Greedy)))
  check("a{65535}", "", All*)(Repeat(Literal('a'), Exact(65535, Greedy)))
  error("a{65536}", "", PCRE())("Number too big in {} quantifier at 2")
  check("a{,100000}", "", Ruby())(Repeat(Literal('a'), MaxBounded(100000, Greedy)))
  error("a{,100001}", "", Ruby())("Number too big in {} quantifier at 3")
  check("a{2147483646}", "", DotNet(), Java(), JavaScript(), Perl(), Python())(
    Repeat(Literal('a'), Exact(2147483646, Greedy))
  )
  error("a{2147483647}", "", Perl())("Number too big in {} quantifier at 2")
  check("a{1,2147483647}", "", DotNet(), Java(), JavaScript(), Python())(
    Repeat(Literal('a'), Bounded(1, 2147483647, Greedy))
  )
  error("a{1,2147483648}", "", DotNet(), Java())("Number too big in {} quantifier at 4")
  checkSameTree("a{4294967294}", "a{2147483647}", "", JavaScript(), Python()):
    Repeat(Literal('a'), Exact(Int.MaxValue, Greedy))
  error("a{4294967295}", "", Python())("Number too big in {} quantifier at 2")
  checkSameTree("a{99999999999999999999}", "a{2147483647}", "", JavaScript()):
    Repeat(Literal('a'), Exact(Int.MaxValue, Greedy))
  checkSameTree("a{02}b{1,03}", "a{2}b{1,3}", "", All*):
    Sequence(Repeat(Literal('a'), Exact(2, Greedy)), Repeat(Literal('b'), Bounded(1, 3, Greedy)))
  check("a{3,2}", "", Perl())(Repeat(Literal('a'), Bounded(3, 2, Greedy)))
  error("a{3,2}", "", DotNet(), Java(), JavaScript(), PCRE(), Python(), Ruby())(
    "Numbers out of order in {} quantifier at 1"
  )
  check("a{,3}", "", PCRE(), Perl(), Python(), Ruby())(Repeat(Literal('a'), MaxBounded(3, Greedy)))
  check("a{,3}?", "", PCRE(), Perl(), Python(), Ruby())(Repeat(Literal('a'), MaxBounded(3, Lazy)))
  check("a{,3}+", "", PCRE(), Perl(), Python())(Repeat(Literal('a'), MaxBounded(3, Possessive)))
  check("a{,3}+", "", Ruby())(Repeat(Repeat(Literal('a'), MaxBounded(3, Greedy)), Plus(Greedy)))
  check("a{", "", DotNet(), JavaScript(), PCRE(), Perl(), Python(), Ruby())(Sequence(Literal('a'), Literal('{')))
  check("a{,3}", "", DotNet(), JavaScript())(
    Sequence(Literal('a'), Literal('{'), Literal(','), Literal('3'), Literal('}'))
  )
  check("a{,}", "", DotNet(), JavaScript(), PCRE(), Perl(), Ruby()):
    Sequence(Literal('a'), Literal('{'), Literal(','), Literal('}'))
  checkSameTree("a{,}", "a{0,}", "", Python())(Repeat(Literal('a'), Unbounded(0, Greedy)))
  checkSameTree("a{,}?", "a{0,}?", "", Python())(Repeat(Literal('a'), Unbounded(0, Lazy)))
  checkSameTree("a{,}+", "a{0,}+", "", Python())(Repeat(Literal('a'), Unbounded(0, Possessive)))
  check("a{ ,}", "", Python())(Sequence(Literal('a'), Literal('{'), Literal(' '), Literal(','), Literal('}')))
  error("{,}", "", Python())("Nothing to repeat at 3")
  checkSameTree("a {,}", "a{0,}", "x", Python())(Repeat(Literal('a'), Unbounded(0, Greedy)))
  check("a{, }", "x", Python())(Sequence(Literal('a'), Literal('{'), Literal(','), Literal('}')))
  check("a{,3x", "", PCRE(), Perl(), Python(), Ruby()):
    Sequence(Literal('a'), Literal('{'), Literal(','), Literal('3'), Literal('x'))
  checkSameTree("a{ 2 }", "a{2}", "", PCRE(), Perl())(Repeat(Literal('a'), Exact(2, Greedy)))
  checkSameTree("a{ 2 , 3 }", "a{2,3}", "", PCRE(), Perl())(Repeat(Literal('a'), Bounded(2, 3, Greedy)))
  checkSameTree("a{\t2,\t}", "a{2,}", "", PCRE(), Perl())(Repeat(Literal('a'), Unbounded(2, Greedy)))
  checkSameTree("a{ ,3}", "a{,3}", "", PCRE(), Perl())(Repeat(Literal('a'), MaxBounded(3, Greedy)))
  check("a{ 2}", "", DotNet(), JavaScript(), Python(), Ruby()):
    Sequence(Literal('a'), Literal('{'), Literal(' '), Literal('2'), Literal('}'))
  error("a{", "", Java())("Incomplete quantifier at 1")
  check("\\d{", "", DotNet(), JavaScript(), PCRE(), Python(), Ruby())(
    Sequence(Backslash(EscapeClass(Digit)), Literal('{'))
  )
  error("\\d{", "", Perl())("Unescaped left brace at 2")
  // Perl's lexer removes the commands of a regex literal, so the regex compiler does not see them before `{`.
  checkSameTree("\\E{x", "{x", "", Perl())(Sequence(Literal('{'), Literal('x')))
  checkSameTree("\\u{", "{", "", Perl())(Literal('{'))
  checkSameTree("a\\u{3}", "a{3}", "", Perl())(Repeat(Literal('a'), Exact(3, Greedy)))
  errorPerlString("\\E{x", "")("Unescaped left brace at 2")
  errorPerlString("\\u{", "")("Unescaped left brace at 2")
  error("\\\\p{x", "", Perl())("Unescaped left brace at 3")
  error("a\\c\\p{x", "", Perl())("Unescaped left brace at 5")
  check("\\\\pa{", "", Perl()):
    Sequence(Backslash(Escape(Single('\\'), '\\')), Literal('p'), Literal('a'), Literal('{'))
  check("\\\\p{", "", PCRE())(Sequence(Backslash(Escape(Single('\\'), '\\')), Literal('p'), Literal('{')))
  check("\\x41{", "", Perl())(Sequence(Backslash(Escape(Hex2, 0x41)), Literal('{')))
  check("\\-{", "", Perl())(Sequence(Backslash(Unknown('-')), Literal('{')))
  check("\\d{2}", "", All*)(Repeat(Backslash(EscapeClass(Digit)), Exact(2, Greedy)))
  error("a{", "u", JavaScript())("Incomplete quantifier at 1")
  error("*", "", All*)("Nothing to repeat at 0")
  check("a**", "", Ruby())(Repeat(Repeat(Literal('a'), Star(Greedy)), Star(Greedy)))
  error("a**", "", DotNet(), Java(), JavaScript(), PCRE(), Perl(), Python())("Nested quantifier at 2")
  error("a*++", "", Java(), PCRE(), Perl(), Python())("Nested quantifier at 3")
  // Java ignores a curly quantifier that follows another quantifier or nothing.
  checkSameTree("a{2}{3}", "a{2}", "", Java())(Repeat(Literal('a'), Exact(2, Greedy)))
  checkSameTree("a*?{2,}+", "a*?", "", Java())(Repeat(Literal('a'), Star(Lazy)))
  error("a{2}{3}", "", DotNet(), JavaScript(), PCRE(), Perl(), Python())("Nested quantifier at 7")
  error("a{2}*", "", Java())("Nested quantifier at 4")
  checkSameTree("({1})", "()", "", Java())(Group(IndexedCapture, Sequence()))
  checkSameTree("( {2,})", "()", "x", Java())(Group(IndexedCapture, Sequence()))
  check("({1})", "", Perl())(Group(IndexedCapture, Sequence(Literal('{'), Literal('1'), Literal('}'))))
  error("({1})", "", DotNet(), JavaScript(), PCRE(), Python(), Ruby())("Nothing to repeat at 4")
  checkSameTree("a *", "a*", "x", DotNet(), Java(), PCRE(), Perl(), Python(), Ruby())(
    Repeat(Literal('a'), Star(Greedy))
  )
  checkSameTree("a{2} {3}", "a{2}", "x", Java())(Repeat(Literal('a'), Exact(2, Greedy)))
  checkSameTree("a| {1}", "a|", "x", Java())(Disjunction(Literal('a'), Sequence()))
  checkSameTree("a| {1}", "a|{1}", "x", Perl()):
    Disjunction(Literal('a'), Sequence(Literal('{'), Literal('1'), Literal('}')))
  error("a*+", "", DotNet(), JavaScript())("Nested quantifier at 2")
  check("^*", "", DotNet(), Java(), Perl(), Ruby())(Repeat(Caret(), Star(Greedy)))
  error("^*", "", JavaScript(), PCRE(), Python())("Nothing to repeat at 1")
  check("$+", "", DotNet(), Java(), Perl(), Ruby())(Repeat(Dollar(), Plus(Greedy)))
  error("$*", "", JavaScript(), PCRE(), Python())("Nothing to repeat at 1")
  check("\\b?", "", DotNet(), Java(), Perl(), Ruby())(Repeat(Backslash(Assert(Boundary(None))), Question(Greedy)))
  error("\\b?", "", JavaScript(), PCRE(), Python())("Nothing to repeat at 2")
  check("\\A{2}", "", DotNet(), Java(), Perl(), Ruby())(Repeat(Backslash(Assert(Begin)), Exact(2, Greedy)))
  error("\\A{2}", "", PCRE(), Python())("Nothing to repeat at 5")
  error("(?=a)*", "u", JavaScript())("Nothing to repeat at 5")
  error("(?<=a)*", "", JavaScript())("Nothing to repeat at 6")
  check("}", "", All*)(Literal('}'))
  error("}", "u", JavaScript())("Incomplete quantifier at 0")
  checkSameTree("a(?#x)*", "a*", "", DotNet(), PCRE(), Perl(), Python(), Ruby())(Repeat(Literal('a'), Star(Greedy)))
  checkSameTree("a(?#x)(?#y)+", "a+", "", DotNet(), PCRE(), Perl(), Python(), Ruby())(
    Repeat(Literal('a'), Plus(Greedy))
  )
  checkSameTree("a(?#x){2}", "a{2}", "", DotNet(), PCRE(), Perl(), Python(), Ruby()):
    Repeat(Literal('a'), Exact(2, Greedy))
  checkSameTree("a(?#x)b", "ab", "", DotNet(), PCRE(), Perl(), Python(), Ruby())(Sequence(Literal('a'), Literal('b')))
  error("(?#x)*", "", DotNet(), PCRE(), Perl(), Python(), Ruby())("Nothing to repeat at 5")
  error("(?#x){2}", "", DotNet(), PCRE(), Python(), Ruby())("Nothing to repeat at 8")
  checkSameTree("(?#x){2}", "{2}", "", Perl())(Sequence(Literal('{'), Literal('2'), Literal('}')))
  error("a(?i)(?#x)*", "", DotNet(), PCRE(), Perl(), Ruby())("Nothing to repeat at 10")
  checkSameTree("a+(?#x)?", "a+?", "", DotNet(), PCRE(), Perl(), Ruby())(Repeat(Literal('a'), Plus(Lazy)))
  error("a+(?#x)?", "", Python())("Nested quantifier at 7")
  checkSameTree("a+(?#x)+", "a++", "", PCRE(), Perl(), Ruby())(Repeat(Literal('a'), Plus(Possessive)))
  error("a+(?#x)+", "", DotNet())("Nested quantifier at 7")
  checkSameTree("a{2}(?#x)?", "a{2}?", "", DotNet(), PCRE(), Perl())(Repeat(Literal('a'), Exact(2, Lazy)))
  checkSameTree("a{2}(?#x)?", "a{2}?", "", Ruby()):
    Repeat(Repeat(Literal('a'), Exact(2, Greedy)), Question(Greedy))
  error("a{2}(?#x)?", "", Python())("Nested quantifier at 9")
  checkSameTree("a+ ?", "a+?", "x", DotNet(), Java(), PCRE(), Perl())(Repeat(Literal('a'), Plus(Lazy)))
  checkSameTree("a+ #x\n?", "a+?", "x", DotNet(), Java(), PCRE(), Perl())(Repeat(Literal('a'), Plus(Lazy)))
  checkSameTree("a{1,2} ?", "a{1,2}?", "x", DotNet(), Java(), PCRE(), Perl())(Repeat(Literal('a'), Bounded(1, 2, Lazy)))
  check("a+ ?", "x", Ruby())(Repeat(Repeat(Literal('a'), Plus(Greedy)), Question(Greedy)))
  error("a+ ?", "x", Python())("Nested quantifier at 3")
  // Java skips whitespace and comments in `{n,m}` except before the first digit (checked with Java).
  checkSameTree("a{1 0}", "a{10}", "x", Java())(Repeat(Literal('a'), Exact(10, Greedy)))
  checkSameTree("a{1 ,2 }", "a{1,2}", "x", Java())(Repeat(Literal('a'), Bounded(1, 2, Greedy)))
  checkSameTree("a{1,#c\n}", "a{1,}", "x", Java())(Repeat(Literal('a'), Unbounded(1, Greedy)))
  error("a{ 1}", "x", Java())("Incomplete quantifier at 1")

  // Caret
  check("^", "", All*)(Caret())

  // Dollar
  check("$", "", All*)(Dollar())

  // Dot
  check(".", "", All*)(Dot())

  test("Parser.parse: the unit mode of the input and the encoding of the source"):
    import SourceEncoding.*
    val cases = Seq(
      ("a", "", JavaScript(), UnitMode.UTF16, Text),
      ("a", "u", JavaScript(), UnitMode.UTF16CodePoint, Text),
      ("a", "v", JavaScript(), UnitMode.UTF16CodePoint, Text),
      ("a", "", Java(), UnitMode.UTF16CodePoint, Text),
      ("a", "", DotNet(), UnitMode.UTF16, Text),
      ("a", "", Python(), UnitMode.CodePoint, Text),
      ("a", "", Python(Python.Type.Bytes), UnitMode.Byte, Latin1),
      ("a", "", Ruby(), UnitMode.ScalarValue, Text),
      ("a", "n", Ruby(), UnitMode.Byte, UTF8),
      ("a", "", Ruby(Ruby.Encoding.ASCII8Bit), UnitMode.Byte, UTF8),
      ("a", "", Perl(), UnitMode.CodePoint, Text),
      ("a", "", Perl(utf8 = false), UnitMode.Byte, UTF8),
      ("a", "", PCRE(), UnitMode.Byte, UTF8),
      ("a", "u", PCRE(), UnitMode.ScalarValue, Text),
      ("(*UTF)a", "", PCRE(), UnitMode.ScalarValue, Text),
      ("(*NOTEMPTY)(*UTF8)a|b", "", PCRE(), UnitMode.ScalarValue, Text)
    )
    for (source, flags, dialect, unitMode, encoding) <- cases do
      val result = parse(source, flags, dialect)
      assertEquals((result.unitMode, result.sourceEncoding), (unitMode, encoding), (source, flags, dialect))

  test("Parser.parse: a high surrogate without a low surrogate after it is a code point by itself"):
    assertEquals(parse("\uD800a", "u", JavaScript()).root.green, Sequence(Literal(0xd800), Literal('a')))

  // python-regex reads `{,}` as `*`, and repeats the node before inline flags and comments.
  checkSameTree("a{,}", "a{0,}", "", PythonRegex())(Repeat(Literal('a'), Unbounded(0, Greedy)))
  // The inline flags between the node and its quantifier apply after the repeat.
  check("a(?i)*", "", PythonRegex()):
    val flag = Command(InlineFlag(FlagSetDiff(FlagSet(ignoreCase = true), None)))
    Repeat(Flagged(Literal('a'), Seq(flag)), Star(Greedy))
  error("(?i)*", "", PythonRegex())("Nothing to repeat at 4")
  error("a*(?#x)?", "", PythonRegex())("Nested quantifier at 7")
  // python-regex skips the whitespace of `str.isspace` in `V1`, the ASCII one in `V0`, and the comments in the extended
  // mode also in a construct.
  checkSameTree("a{ 1, 2 }", "a{1,2}", "x", PythonRegex())(Repeat(Literal('a'), Bounded(1, 2, Greedy)))
  checkSameTree("a* ?", "a*?", "x", PythonRegex())(Repeat(Literal('a'), Star(Lazy)))
  checkSameTree("a\u3000\u001cb", "ab", "xV1", PythonRegex())(Sequence(Literal('a'), Literal('b')))
  check("a\u3000\u001cb", "x", PythonRegex()):
    Sequence(Literal('a'), Literal(0x3000), Literal(0x1c), Literal('b'))
  checkSameTree("a\u00a0b", "ab", "xV1", PythonRegex(Python.Type.Bytes))(Sequence(Literal('a'), Literal('b')))
  check("a\u00a0b", "x", PythonRegex(Python.Type.Bytes))(Sequence(Literal('a'), Literal(0xa0), Literal('b')))
  checkSameTree("a#\u0085b", "a", "x", PythonRegex())(Literal('a'))
  checkSameTree("a\u2005b", "ab", "xV1", PythonRegex())(Sequence(Literal('a'), Literal('b')))
  checkSameTree("a\u2005b(?V1)", "ab(?V1)", "x", PythonRegex()):
    Sequence(Literal('a'), Literal('b'), Command(InlineFlag(FlagSetDiff(FlagSet(version1 = true), None))))
  check("a\u2005b", "x", PythonRegex())(Sequence(Literal('a'), Literal(0x2005), Literal('b')))
  error("( ?:a)", "x", PythonRegex())("Nothing to repeat at 2")
  checkSameTree("\\1 23", "\\123", "x", PythonRegex())(Backslash(Escape(BareOctal, 0x53)))
  checkSameTree("\\1 2", "\\12", "x", PythonRegex()):
    Backslash(EscapeBackReference(BareBackReference, IndexedReference(12)))

  // ICU repeats `^` and `$`, but not the other zero-width assertions, and repeats a literal across `\Q\E`.
  check("^*$?", "", ICU())(Sequence(Repeat(Caret(), Star(Greedy)), Repeat(Dollar(), Question(Greedy))))
  error("\\b*", "", ICU())("Nothing to repeat at 2")
  checkSameTree("a\\Q\\E*", "a*", "", ICU())(Repeat(Literal('a'), Star(Greedy)))
  error("a{16777216}", "", ICU())("Number too big in {} quantifier at 2")
  error("a}", "", ICU())("Incomplete quantifier at 1")
  error("a{2}{3}", "", ICU())("Nested quantifier at 7")
  error("a{,2}", "", ICU())("Incomplete quantifier at 1")

  // Boost.Regex's quantifiers skip any whitespace in braces, and `N` (`newline_alt`) reads `\n` as `|`.
  checkSameTree("a{ 1 ,\n2 }", "a{1,2}", "", BoostRegex())(Repeat(Literal('a'), Bounded(1, 2, Greedy)))
  check("a{,2}", "", BoostRegex())(Sequence(Literal('a'), Literal('{'), Literal(','), Literal('2'), Literal('}')))
  checkSameTree("a{1\n}", "a{1}", "N", BoostRegex())(Repeat(Literal('a'), Exact(1, Greedy)))
  // `char` reads a number as `std::istream` does, and a negative maximum is none.
  checkSameTree("a{+2}b{1,-2}", "a{2}b{1,}", "", BoostRegex()):
    Sequence(Repeat(Literal('a'), Exact(2, Greedy)), Repeat(Literal('b'), Unbounded(1, Greedy)))
  check("a{-1}", "", BoostRegex())(Sequence(Literal('a'), Literal('{'), Literal('-'), Literal('1'), Literal('}')))
  check("a{99999999999999999999}", "", BoostRegex()):
    Sequence(Literal('a') +: Literal('{') +: "99999999999999999999}".map(Literal(_))*)
  // `u32regex` reads the digits of Unicode (e.g. the fullwidth `\uff12`), but no sign, so `+` repeats `{`.
  checkSameTree("a{\uff12}", "a{2}", "", BoostRegex(BoostRegex.Type.U32Regex)):
    Repeat(Literal('a'), Exact(2, Greedy))
  check("a{b}", "", BoostRegex(BoostRegex.Type.U32Regex)):
    Sequence(Literal('a'), Literal('{'), Literal('b'), Literal('}'))
  check("a{+2}", "", BoostRegex(BoostRegex.Type.U32Regex)):
    Sequence(Literal('a'), Repeat(Literal('{'), Plus(Greedy)), Literal('2'), Literal('}'))
  // `u32regex` reads a number above `INTMAX_MAX / 10` as none after its digits, which makes the maximum none.
  checkSameTree("a{1,9223372036854775807}", "a{1,}", "", BoostRegex(BoostRegex.Type.U32Regex)):
    Repeat(Literal('a'), Unbounded(1, Greedy))
  error("a**", "", BoostRegex())("Nested quantifier at 2")
  // The extended mode skips only whitespace before `?` and `+` of a quantifier.
  checkSameTree("a* ?b+ +", "a*?b++", "x", BoostRegex()):
    Sequence(Repeat(Literal('a'), Star(Lazy)), Repeat(Literal('b'), Plus(Possessive)))
  error("a* #c\n?", "x", BoostRegex())("Nested quantifier at 6")
  // `(?i)` is an empty group, which a quantifier repeats.
  check("a(?i)+", "", BoostRegex()):
    Sequence(Literal('a'), Repeat(Command(InlineFlag(FlagSetDiff(FlagSet(ignoreCase = true), None))), Plus(Greedy)))
  error("\\b*", "", BoostRegex())("Nothing to repeat at 2")
  error("^*", "", BoostRegex())("Nothing to repeat at 1")
  // The AST does not keep whether an alternative ends with `|` or `\n`.
  checkSameTree("a\nb", "a|b", "N", BoostRegex())(Disjunction(Literal('a'), Literal('b')))
  checkSameTree("a\n b #c\nd", "a|bd", "Nx", BoostRegex())(
    Disjunction(Literal('a'), Sequence(Literal('b'), Literal('d')))
  )
  check("a\nb", "", BoostRegex())(Sequence(Literal('a'), Literal('\n'), Literal('b')))
  // The extended mode skips VT, and in `u32regex` the spaces of ICU, but ends a comment at a line terminator.
  checkSameTree("a\u000bb#c\fd", "abd", "x", BoostRegex())(Sequence(Literal('a'), Literal('b'), Literal('d')))
  checkSameTree("a\u3000b#c\u0085d", "abd", "x", BoostRegex(BoostRegex.Type.U32Regex)):
    Sequence(Literal('a'), Literal('b'), Literal('d'))
  // Over `char`, the source is read by its bytes, whose bytes the IR builder takes.
  check("\u00e9", "", BoostRegex())(Literal(0xe9))
