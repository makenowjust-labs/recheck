package codes.quine.labs.resyntax.parser

import codes.quine.labs.resyntax.ast.AssertKind.*
import codes.quine.labs.resyntax.ast.BackReferenceStyle.*
import codes.quine.labs.resyntax.ast.BackslashKind.*
import codes.quine.labs.resyntax.ast.BacktrackStrategy.*
import codes.quine.labs.resyntax.ast.CommandKind.InlineFlag
import codes.quine.labs.resyntax.ast.CommandKind.StartOption
import codes.quine.labs.resyntax.ast.EscapeClassKind.*
import codes.quine.labs.resyntax.ast.EscapeStyle.*
import codes.quine.labs.resyntax.ast.FlagSet
import codes.quine.labs.resyntax.ast.FlagSetDiff
import codes.quine.labs.resyntax.ast.GroupKind.*
import codes.quine.labs.resyntax.ast.NodeData.*
import codes.quine.labs.resyntax.ast.Quantifier.*
import codes.quine.labs.resyntax.ast.Reference.*
import codes.quine.labs.resyntax.charset.UnitMode
import codes.quine.labs.resyntax.dialect.Dialect.*

class ParserSuite extends munit.FunSuite with ParserHelper:

  // Top
  error(")", "", All*)("Unmatched ')' at 0")

  // Comment
  checkPrinted(" ", "", "x", DotNet, Java, PCRE, Perl(), Python(), Ruby())(Sequence())
  checkPrinted("# foo", "", "x", DotNet, Java, PCRE, Perl(), Python(), Ruby())(Sequence())
  checkPrinted("# \\\nfoo", "", "x", Python())(Sequence())
  // Checked with Python.
  error("#\\", "x", Python())("Invalid backslash escape at 1")
  // The whitespace and the comment ends are checked with .NET, Java, PHP with PCRE2, Perl, Python and Ruby.
  checkPrinted("a\t\n\f\r b", "ab", "x", DotNet, Java, PCRE, Perl(), Python(), Ruby()):
    Sequence(Literal('a'), Literal('b'))
  checkPrinted("a\u000bb", "ab", "x", DotNet, Java, PCRE, Perl(), Python())(Sequence(Literal('a'), Literal('b')))
  check("a\u000bb", "x", Ruby())(Sequence(Literal('a'), Literal(0x0b), Literal('b')))
  check("\u00a0*", "x", DotNet, Java, Perl(), Python(), Ruby())(Repeat(Literal(0xa0), Star(Greedy)))
  check("\u00a0*", "xu", PCRE)(Repeat(Literal(0xa0), Star(Greedy)))
  checkPrinted("a\u0085\u200e\u200f\u2028\u2029b", "ab", "x", Perl()):
    Sequence(Literal('a'), Literal('b'))
  checkPrinted("a\u0085\u200e\u200f\u2028\u2029b", "ab", "xu", PCRE):
    Sequence(Literal('a'), Literal('b'))
  check("a\u2028b", "x", DotNet, Java, Python(), Ruby())(Sequence(Literal('a'), Literal(0x2028), Literal('b')))
  check("\u0085*", "x", DotNet, Java, Python(), Ruby())(Repeat(Literal(0x85), Star(Greedy)))
  error("\u0085*", "x", Perl())("Nothing to repeat at 1")
  error("\u0085*", "xu", PCRE)("Nothing to repeat at 1")
  // In a byte mode, U+0085 is the bytes C2 85, whose byte 85 the engines skip as whitespace, which is not reproduced.
  check("\u0085*", "x", PCRE, Perl(utf8 = false))(Repeat(Literal(0x85), Star(Greedy)))
  checkPrinted("#c\r)", "", "x", DotNet, PCRE, Perl(), Python(), Ruby())(Sequence())
  error("#c\r)", "x", Java)("Unmatched ')' at 3")
  checkPrinted("#c\r)", "", "xd", Java)(Sequence())
  checkPrinted("(?d)#c\r)", "(?d)", "x", Java):
    Command(InlineFlag(FlagSetDiff(FlagSet(hasIndices = true), None)))
  error("#c\u0085)", "x", Java)("Unmatched ')' at 3")
  checkPrinted("#c\u2028*", "\u2028*", "x", Java)(Repeat(Literal(0x2028), Star(Greedy)))
  checkPrinted("#c\u0000a", "\u0000a", "x", Java)(Sequence(Literal(0x00), Literal('a')))
  checkPrinted("#c\u0000a", "", "x", DotNet, PCRE, Perl(), Python(), Ruby())(Sequence())
  checkPrinted("(*NUL)#c\u0000a", "(*NUL)a", "x", PCRE)(Sequence(Command(StartOption("NUL", None)), Literal('a')))
  checkPrinted("(*CR)#c\n)", "(*CR)", "xu", PCRE)(Command(StartOption("CR", None)))
  error("(*CR)#c\r)", "xu", PCRE)("Unmatched ')' at 8")
  checkPrinted("(*CRLF)#c\r)", "(*CRLF)", "x", PCRE)(Command(StartOption("CRLF", None)))
  error("(*CRLF)#c\r\n)", "x", PCRE)("Unmatched ')' at 11")
  error("(*ANY)#c\u0085)", "xu", PCRE)("Unmatched ')' at 9")
  checkPrinted("(*CR)(*LF)#c\r)", "(*CR)(*LF)", "x", PCRE):
    Sequence(Command(StartOption("CR", None)), Command(StartOption("LF", None)))
  // Java turns the extended mode on and off in the middle of a pattern.
  checkPrinted("(?x)a b(?-x) c", "(?x)ab(?-x) c", "", Java):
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
  check("\uD83D\uDE00", "", Java, Perl(), Python(), Ruby())(Literal(0x1f600))
  check("\uD83D\uDE00", "", DotNet, JavaScript)(Sequence(Literal(0xd83d), Literal(0xde00)))
  check("\uD83D\uDE00", "u", PCRE)(Literal(0x1f600))
  // A source read by its bytes has its characters, whose bytes the IR builder takes.
  check("\uD83D\uDE00", "", PCRE)(Literal(0x1f600))

  // Repeat:
  check("a*", "", All*)(Repeat(Literal('a'), Star(Greedy)))
  check("a*?", "", All*)(Repeat(Literal('a'), Star(Lazy)))
  check("a*+", "", Java, PCRE, Perl(), Python(), Ruby())(Repeat(Literal('a'), Star(Possessive)))
  check("a+", "", All*)(Repeat(Literal('a'), Plus(Greedy)))
  check("a+?", "", All*)(Repeat(Literal('a'), Plus(Lazy)))
  check("a++", "", Java, PCRE, Perl(), Python(), Ruby())(Repeat(Literal('a'), Plus(Possessive)))
  check("a?", "", All*)(Repeat(Literal('a'), Question(Greedy)))
  check("a??", "", All*)(Repeat(Literal('a'), Question(Lazy)))
  check("a?+", "", Java, PCRE, Perl(), Python(), Ruby())(Repeat(Literal('a'), Question(Possessive)))
  check("a{2}", "", All*)(Repeat(Literal('a'), Exact(2, Greedy)))
  check("a{2}?", "", DotNet, Java, JavaScript, PCRE, Perl(), Python())(Repeat(Literal('a'), Exact(2, Lazy)))
  check("a{2}?", "", Ruby())(Repeat(Repeat(Literal('a'), Exact(2, Greedy)), Question(Greedy)))
  check("a{2}+", "", Java, PCRE, Perl(), Python())(Repeat(Literal('a'), Exact(2, Possessive)))
  check("a{2}+", "", Ruby())(Repeat(Repeat(Literal('a'), Exact(2, Greedy)), Plus(Greedy)))
  check("a{2,}", "", All*)(Repeat(Literal('a'), Unbounded(2, Greedy)))
  check("a{2,}?", "", All*)(Repeat(Literal('a'), Unbounded(2, Lazy)))
  check("a{2,}+", "", Java, PCRE, Perl(), Python())(Repeat(Literal('a'), Unbounded(2, Possessive)))
  check("a{2,}+", "", Ruby())(Repeat(Repeat(Literal('a'), Unbounded(2, Greedy)), Plus(Greedy)))
  check("a{2,3}", "", All*)(Repeat(Literal('a'), Bounded(2, 3, Greedy)))
  check("a{2,3}?", "", All*)(Repeat(Literal('a'), Bounded(2, 3, Lazy)))
  check("a{2,3}+", "", Java, PCRE, Perl(), Python())(Repeat(Literal('a'), Bounded(2, 3, Possessive)))
  check("a{2,3}+", "", Ruby())(Repeat(Repeat(Literal('a'), Bounded(2, 3, Greedy)), Plus(Greedy)))
  // Ruby's repeat of these repeats is written without a space in the extended mode too.
  check("a{2}?", "x", Ruby())(Repeat(Repeat(Literal('a'), Exact(2, Greedy)), Question(Greedy)))
  check("a{2}+", "x", Ruby())(Repeat(Repeat(Literal('a'), Exact(2, Greedy)), Plus(Greedy)))
  check("a{2,3}+", "x", Ruby())(Repeat(Repeat(Literal('a'), Bounded(2, 3, Greedy)), Plus(Greedy)))
  check("a{65535}", "", All*)(Repeat(Literal('a'), Exact(65535, Greedy)))
  error("a{65536}", "", PCRE)("Number too big in {} quantifier at 2")
  check("a{,100000}", "", Ruby())(Repeat(Literal('a'), MaxBounded(100000, Greedy)))
  error("a{,100001}", "", Ruby())("Number too big in {} quantifier at 3")
  check("a{2147483646}", "", DotNet, Java, JavaScript, Perl(), Python())(
    Repeat(Literal('a'), Exact(2147483646, Greedy))
  )
  error("a{2147483647}", "", Perl())("Number too big in {} quantifier at 2")
  check("a{1,2147483647}", "", DotNet, Java, JavaScript, Python())(Repeat(Literal('a'), Bounded(1, 2147483647, Greedy)))
  error("a{1,2147483648}", "", DotNet, Java)("Number too big in {} quantifier at 4")
  checkPrinted("a{4294967294}", "a{2147483647}", "", JavaScript, Python()):
    Repeat(Literal('a'), Exact(Int.MaxValue, Greedy))
  error("a{4294967295}", "", Python())("Number too big in {} quantifier at 2")
  checkPrinted("a{99999999999999999999}", "a{2147483647}", "", JavaScript):
    Repeat(Literal('a'), Exact(Int.MaxValue, Greedy))
  checkPrinted("a{02}b{1,03}", "a{2}b{1,3}", "", All*):
    Sequence(Repeat(Literal('a'), Exact(2, Greedy)), Repeat(Literal('b'), Bounded(1, 3, Greedy)))
  check("a{3,2}", "", Perl())(Repeat(Literal('a'), Bounded(3, 2, Greedy)))
  error("a{3,2}", "", DotNet, Java, JavaScript, PCRE, Python(), Ruby())("Numbers out of order in {} quantifier at 1")
  check("a{,3}", "", PCRE, Perl(), Python(), Ruby())(Repeat(Literal('a'), MaxBounded(3, Greedy)))
  check("a{,3}?", "", PCRE, Perl(), Python(), Ruby())(Repeat(Literal('a'), MaxBounded(3, Lazy)))
  check("a{,3}+", "", PCRE, Perl(), Python())(Repeat(Literal('a'), MaxBounded(3, Possessive)))
  check("a{,3}+", "", Ruby())(Repeat(Repeat(Literal('a'), MaxBounded(3, Greedy)), Plus(Greedy)))
  check("a{", "", DotNet, JavaScript, PCRE, Perl(), Python(), Ruby())(Sequence(Literal('a'), Literal('{')))
  check("a{,3}", "", DotNet, JavaScript)(Sequence(Literal('a'), Literal('{'), Literal(','), Literal('3'), Literal('}')))
  check("a{,}", "", DotNet, JavaScript, PCRE, Perl(), Ruby()):
    Sequence(Literal('a'), Literal('{'), Literal(','), Literal('}'))
  checkPrinted("a{,}", "a{0,}", "", Python())(Repeat(Literal('a'), Unbounded(0, Greedy)))
  checkPrinted("a{,}?", "a{0,}?", "", Python())(Repeat(Literal('a'), Unbounded(0, Lazy)))
  checkPrinted("a{,}+", "a{0,}+", "", Python())(Repeat(Literal('a'), Unbounded(0, Possessive)))
  check("a{ ,}", "", Python())(Sequence(Literal('a'), Literal('{'), Literal(' '), Literal(','), Literal('}')))
  error("{,}", "", Python())("Nothing to repeat at 3")
  checkPrinted("a {,}", "a{0,}", "x", Python())(Repeat(Literal('a'), Unbounded(0, Greedy)))
  checkParsed("a{, }", "x", Python())(Sequence(Literal('a'), Literal('{'), Literal(','), Literal('}')))
  check("a{,3x", "", PCRE, Perl(), Python(), Ruby()):
    Sequence(Literal('a'), Literal('{'), Literal(','), Literal('3'), Literal('x'))
  checkPrinted("a{ 2 }", "a{2}", "", PCRE, Perl())(Repeat(Literal('a'), Exact(2, Greedy)))
  checkPrinted("a{ 2 , 3 }", "a{2,3}", "", PCRE, Perl())(Repeat(Literal('a'), Bounded(2, 3, Greedy)))
  checkPrinted("a{\t2,\t}", "a{2,}", "", PCRE, Perl())(Repeat(Literal('a'), Unbounded(2, Greedy)))
  checkPrinted("a{ ,3}", "a{,3}", "", PCRE, Perl())(Repeat(Literal('a'), MaxBounded(3, Greedy)))
  check("a{ 2}", "", DotNet, JavaScript, Python(), Ruby()):
    Sequence(Literal('a'), Literal('{'), Literal(' '), Literal('2'), Literal('}'))
  error("a{", "", Java)("Incomplete quantifier at 1")
  check("\\d{", "", DotNet, JavaScript, PCRE, Python(), Ruby())(Sequence(Backslash(EscapeClass(Digit)), Literal('{')))
  error("\\d{", "", Perl())("Unescaped left brace at 2")
  // Perl's lexer removes the commands of a regex literal, so the regex compiler does not see them before `{`.
  checkPrinted("\\E{x", "{x", "", Perl())(Sequence(Literal('{'), Literal('x')))
  checkPrinted("\\u{", "{", "", Perl())(Literal('{'))
  checkPrinted("a\\u{3}", "a{3}", "", Perl())(Repeat(Literal('a'), Exact(3, Greedy)))
  errorPerlString("\\E{x", "")("Unescaped left brace at 2")
  errorPerlString("\\u{", "")("Unescaped left brace at 2")
  error("\\\\p{x", "", Perl())("Unescaped left brace at 3")
  error("a\\c\\p{x", "", Perl())("Unescaped left brace at 5")
  check("\\\\pa{", "", Perl()):
    Sequence(Backslash(Escape(Single('\\'), '\\')), Literal('p'), Literal('a'), Literal('{'))
  check("\\\\p{", "", PCRE)(Sequence(Backslash(Escape(Single('\\'), '\\')), Literal('p'), Literal('{')))
  check("\\x41{", "", Perl())(Sequence(Backslash(Escape(Hex2, 0x41)), Literal('{')))
  check("\\-{", "", Perl())(Sequence(Backslash(Unknown('-')), Literal('{')))
  check("\\d{2}", "", All*)(Repeat(Backslash(EscapeClass(Digit)), Exact(2, Greedy)))
  error("a{", "u", JavaScript)("Incomplete quantifier at 1")
  error("*", "", All*)("Nothing to repeat at 0")
  check("a**", "", Ruby())(Repeat(Repeat(Literal('a'), Star(Greedy)), Star(Greedy)))
  error("a**", "", DotNet, Java, JavaScript, PCRE, Perl(), Python())("Nested quantifier at 2")
  error("a*++", "", Java, PCRE, Perl(), Python())("Nested quantifier at 3")
  // Java ignores a curly quantifier that follows another quantifier or nothing.
  checkPrinted("a{2}{3}", "a{2}", "", Java)(Repeat(Literal('a'), Exact(2, Greedy)))
  checkPrinted("a*?{2,}+", "a*?", "", Java)(Repeat(Literal('a'), Star(Lazy)))
  error("a{2}{3}", "", DotNet, JavaScript, PCRE, Perl(), Python())("Nested quantifier at 7")
  error("a{2}*", "", Java)("Nested quantifier at 4")
  checkPrinted("({1})", "()", "", Java)(Group(IndexedCapture, Sequence()))
  checkPrinted("( {2,})", "()", "x", Java)(Group(IndexedCapture, Sequence()))
  check("({1})", "", Perl())(Group(IndexedCapture, Sequence(Literal('{'), Literal('1'), Literal('}'))))
  error("({1})", "", DotNet, JavaScript, PCRE, Python(), Ruby())("Nothing to repeat at 4")
  checkPrinted("a *", "a*", "x", DotNet, Java, PCRE, Perl(), Python(), Ruby())(Repeat(Literal('a'), Star(Greedy)))
  checkPrinted("a{2} {3}", "a{2}", "x", Java)(Repeat(Literal('a'), Exact(2, Greedy)))
  checkPrinted("a| {1}", "a|", "x", Java)(Disjunction(Literal('a'), Sequence()))
  checkPrinted("a| {1}", "a|{1}", "x", Perl()):
    Disjunction(Literal('a'), Sequence(Literal('{'), Literal('1'), Literal('}')))
  error("a*+", "", DotNet, JavaScript)("Nested quantifier at 2")
  check("^*", "", DotNet, Java, Perl(), Ruby())(Repeat(Caret(), Star(Greedy)))
  error("^*", "", JavaScript, PCRE, Python())("Nothing to repeat at 1")
  check("$+", "", DotNet, Java, Perl(), Ruby())(Repeat(Dollar(), Plus(Greedy)))
  error("$*", "", JavaScript, PCRE, Python())("Nothing to repeat at 1")
  check("\\b?", "", DotNet, Java, Perl(), Ruby())(Repeat(Backslash(Assert(Boundary(None))), Question(Greedy)))
  error("\\b?", "", JavaScript, PCRE, Python())("Nothing to repeat at 2")
  check("\\A{2}", "", DotNet, Java, Perl(), Ruby())(Repeat(Backslash(Assert(Begin)), Exact(2, Greedy)))
  error("\\A{2}", "", PCRE, Python())("Nothing to repeat at 5")
  error("(?=a)*", "u", JavaScript)("Nothing to repeat at 5")
  error("(?<=a)*", "", JavaScript)("Nothing to repeat at 6")
  check("}", "", All*)(Literal('}'))
  error("}", "u", JavaScript)("Incomplete quantifier at 0")
  checkPrinted("a(?#x)*", "a*", "", DotNet, PCRE, Perl(), Python(), Ruby())(Repeat(Literal('a'), Star(Greedy)))
  checkPrinted("a(?#x)(?#y)+", "a+", "", DotNet, PCRE, Perl(), Python(), Ruby())(Repeat(Literal('a'), Plus(Greedy)))
  checkPrinted("a(?#x){2}", "a{2}", "", DotNet, PCRE, Perl(), Python(), Ruby()):
    Repeat(Literal('a'), Exact(2, Greedy))
  checkPrinted("a(?#x)b", "ab", "", DotNet, PCRE, Perl(), Python(), Ruby())(Sequence(Literal('a'), Literal('b')))
  error("(?#x)*", "", DotNet, PCRE, Perl(), Python(), Ruby())("Nothing to repeat at 5")
  error("(?#x){2}", "", DotNet, PCRE, Python(), Ruby())("Nothing to repeat at 8")
  checkPrinted("(?#x){2}", "{2}", "", Perl())(Sequence(Literal('{'), Literal('2'), Literal('}')))
  error("a(?i)(?#x)*", "", DotNet, PCRE, Perl(), Ruby())("Nothing to repeat at 10")
  checkPrinted("a+(?#x)?", "a+?", "", DotNet, PCRE, Perl(), Ruby())(Repeat(Literal('a'), Plus(Lazy)))
  error("a+(?#x)?", "", Python())("Nested quantifier at 7")
  checkPrinted("a+(?#x)+", "a++", "", PCRE, Perl(), Ruby())(Repeat(Literal('a'), Plus(Possessive)))
  error("a+(?#x)+", "", DotNet)("Nested quantifier at 7")
  checkPrinted("a{2}(?#x)?", "a{2}?", "", DotNet, PCRE, Perl())(Repeat(Literal('a'), Exact(2, Lazy)))
  checkPrinted("a{2}(?#x)?", "a{2}?", "", Ruby()):
    Repeat(Repeat(Literal('a'), Exact(2, Greedy)), Question(Greedy))
  error("a{2}(?#x)?", "", Python())("Nested quantifier at 9")
  checkPrinted("a+ ?", "a+?", "x", DotNet, Java, PCRE, Perl())(Repeat(Literal('a'), Plus(Lazy)))
  checkPrinted("a+ #x\n?", "a+?", "x", DotNet, Java, PCRE, Perl())(Repeat(Literal('a'), Plus(Lazy)))
  checkPrinted("a{1,2} ?", "a{1,2}?", "x", DotNet, Java, PCRE, Perl())(Repeat(Literal('a'), Bounded(1, 2, Lazy)))
  check("a+ ?", "x", Ruby())(Repeat(Repeat(Literal('a'), Plus(Greedy)), Question(Greedy)))
  error("a+ ?", "x", Python())("Nested quantifier at 3")
  // Java skips whitespace and comments in `{n,m}` except before the first digit (checked with Java).
  checkPrinted("a{1 0}", "a{10}", "x", Java)(Repeat(Literal('a'), Exact(10, Greedy)))
  checkPrinted("a{1 ,2 }", "a{1,2}", "x", Java)(Repeat(Literal('a'), Bounded(1, 2, Greedy)))
  checkPrinted("a{1,#c\n}", "a{1,}", "x", Java)(Repeat(Literal('a'), Unbounded(1, Greedy)))
  error("a{ 1}", "x", Java)("Incomplete quantifier at 1")

  // Caret
  check("^", "", All*)(Caret())

  // Dollar
  check("$", "", All*)(Dollar())

  // Dot
  check(".", "", All*)(Dot())

  test("Parser.determineUnitMode: the mode of the IR"):
    val cases = Seq(
      ("a", "", JavaScript, UnitMode.UTF16),
      ("a", "u", JavaScript, UnitMode.UTF16CodePoint),
      ("a", "v", JavaScript, UnitMode.UTF16CodePoint),
      ("a", "", Java, UnitMode.UTF16CodePoint),
      ("a", "", DotNet, UnitMode.UTF16),
      ("a", "", Python(), UnitMode.CodePoint),
      ("a", "", Python(Python.Type.Bytes), UnitMode.Byte),
      ("a", "", Ruby(), UnitMode.ScalarValue),
      ("a", "n", Ruby(), UnitMode.Byte),
      ("a", "", Ruby(Ruby.Encoding.ASCII8Bit), UnitMode.Byte),
      ("a", "", Perl(), UnitMode.CodePoint),
      ("a", "", Perl(utf8 = false), UnitMode.Byte),
      ("a", "", PCRE, UnitMode.Byte),
      ("a", "u", PCRE, UnitMode.ScalarValue),
      ("(*UTF)a", "", PCRE, UnitMode.ScalarValue),
      ("(*NOTEMPTY)(*UTF8)a|b", "", PCRE, UnitMode.ScalarValue)
    )
    for (source, flags, dialect, mode) <- cases do
      val flagSet = FlagSet.parse(flags, dialect)
      assertEquals(Parser.determineUnitMode(source, flagSet, dialect), mode, (source, flags, dialect))

  test("Parser.parse: a high surrogate without a low surrogate after it is a code point by itself"):
    val node = Parser.parse("\uD800a", FlagSet.parse("u", JavaScript), JavaScript, UnitMode.UTF16CodePoint)
    assertEquals(node.green, Sequence(Literal(0xd800), Literal('a')))

  // python-regex reads `{,}` as `*`, and repeats the node before inline flags and comments.
  checkPrinted("a{,}", "a{0,}", "", PythonRegex())(Repeat(Literal('a'), Unbounded(0, Greedy)))
  // The inline flags between the node and its quantifier apply after the repeat.
  check("a(?i)*", "", PythonRegex()):
    val flag = Command(InlineFlag(FlagSetDiff(FlagSet(ignoreCase = true), None)))
    Repeat(Flagged(Literal('a'), Seq(flag)), Star(Greedy))
  error("(?i)*", "", PythonRegex())("Nothing to repeat at 4")
  error("a*(?#x)?", "", PythonRegex())("Nested quantifier at 7")
  // python-regex skips the whitespace of `str.isspace` in `V1`, the ASCII one in `V0`, and the comments in the extended
  // mode also in a construct.
  checkPrinted("a{ 1, 2 }", "a{1,2}", "x", PythonRegex())(Repeat(Literal('a'), Bounded(1, 2, Greedy)))
  checkPrinted("a* ?", "a*?", "x", PythonRegex())(Repeat(Literal('a'), Star(Lazy)))
  checkPrinted("a\u3000\u001cb", "ab", "xV1", PythonRegex())(Sequence(Literal('a'), Literal('b')))
  check("a\u3000\u001cb", "x", PythonRegex()):
    Sequence(Literal('a'), Literal(0x3000), Literal(0x1c), Literal('b'))
  checkPrinted("a\u00a0b", "ab", "xV1", PythonRegex(Python.Type.Bytes))(Sequence(Literal('a'), Literal('b')))
  check("a\u00a0b", "x", PythonRegex(Python.Type.Bytes))(Sequence(Literal('a'), Literal(0xa0), Literal('b')))
  checkPrinted("a#\u0085b", "a", "x", PythonRegex())(Literal('a'))
  checkPrinted("a\u2005b", "ab", "xV1", PythonRegex())(Sequence(Literal('a'), Literal('b')))
  checkPrinted("a\u2005b(?V1)", "ab(?V1)", "x", PythonRegex()):
    Sequence(Literal('a'), Literal('b'), Command(InlineFlag(FlagSetDiff(FlagSet(version1 = true), None))))
  check("a\u2005b", "x", PythonRegex())(Sequence(Literal('a'), Literal(0x2005), Literal('b')))
  error("( ?:a)", "x", PythonRegex())("Nothing to repeat at 2")
  checkPrinted("\\1 23", "\\123", "x", PythonRegex())(Backslash(Escape(BareOctal, 0x53)))
  checkPrinted("\\1 2", "\\12", "x", PythonRegex()):
    Backslash(EscapeBackReference(BareBackReference, IndexedReference(12)))

  // ICU repeats `^` and `$`, but not the other zero-width assertions, and repeats a literal across `\Q\E`.
  check("^*$?", "", ICU)(Sequence(Repeat(Caret(), Star(Greedy)), Repeat(Dollar(), Question(Greedy))))
  error("\\b*", "", ICU)("Nothing to repeat at 2")
  checkPrinted("a\\Q\\E*", "a*", "", ICU)(Repeat(Literal('a'), Star(Greedy)))
  error("a{16777216}", "", ICU)("Number too big in {} quantifier at 2")
  error("a}", "", ICU)("Incomplete quantifier at 1")
  error("a{2}{3}", "", ICU)("Nested quantifier at 7")
  error("a{,2}", "", ICU)("Incomplete quantifier at 1")

  // Boost.Regex's quantifiers skip any whitespace in braces, and `N` (`newline_alt`) reads `\n` as `|`.
  checkPrinted("a{ 1 ,\n2 }", "a{1,2}", "", BoostRegex())(Repeat(Literal('a'), Bounded(1, 2, Greedy)))
  check("a{,2}", "", BoostRegex())(Sequence(Literal('a'), Literal('{'), Literal(','), Literal('2'), Literal('}')))
  checkPrinted("a{1\n}", "a{1}", "N", BoostRegex())(Repeat(Literal('a'), Exact(1, Greedy)))
  // `char` reads a number as `std::istream` does, and a negative maximum is none.
  checkPrinted("a{+2}b{1,-2}", "a{2}b{1,}", "", BoostRegex()):
    Sequence(Repeat(Literal('a'), Exact(2, Greedy)), Repeat(Literal('b'), Unbounded(1, Greedy)))
  check("a{-1}", "", BoostRegex())(Sequence(Literal('a'), Literal('{'), Literal('-'), Literal('1'), Literal('}')))
  check("a{99999999999999999999}", "", BoostRegex()):
    Sequence(Literal('a') +: Literal('{') +: "99999999999999999999}".map(Literal(_))*)
  // `u32regex` reads the digits of Unicode (e.g. the fullwidth `\uff12`), but no sign, so `+` repeats `{`.
  checkPrinted("a{\uff12}", "a{2}", "", BoostRegex(BoostRegex.Type.U32Regex)):
    Repeat(Literal('a'), Exact(2, Greedy))
  check("a{b}", "", BoostRegex(BoostRegex.Type.U32Regex)):
    Sequence(Literal('a'), Literal('{'), Literal('b'), Literal('}'))
  check("a{+2}", "", BoostRegex(BoostRegex.Type.U32Regex)):
    Sequence(Literal('a'), Repeat(Literal('{'), Plus(Greedy)), Literal('2'), Literal('}'))
  // `u32regex` reads a number above `INTMAX_MAX / 10` as none after its digits, which makes the maximum none.
  checkPrinted("a{1,9223372036854775807}", "a{1,}", "", BoostRegex(BoostRegex.Type.U32Regex)):
    Repeat(Literal('a'), Unbounded(1, Greedy))
  error("a**", "", BoostRegex())("Nested quantifier at 2")
  // The extended mode skips only whitespace before `?` and `+` of a quantifier.
  checkPrinted("a* ?b+ +", "a*?b++", "x", BoostRegex()):
    Sequence(Repeat(Literal('a'), Star(Lazy)), Repeat(Literal('b'), Plus(Possessive)))
  error("a* #c\n?", "x", BoostRegex())("Nested quantifier at 6")
  // `(?i)` is an empty group, which a quantifier repeats.
  check("a(?i)+", "", BoostRegex()):
    Sequence(Literal('a'), Repeat(Command(InlineFlag(FlagSetDiff(FlagSet(ignoreCase = true), None))), Plus(Greedy)))
  error("\\b*", "", BoostRegex())("Nothing to repeat at 2")
  error("^*", "", BoostRegex())("Nothing to repeat at 1")
  // The AST does not keep whether an alternative ends with `|` or `\n`.
  checkPrinted("a\nb", "a|b", "N", BoostRegex())(Disjunction(Literal('a'), Literal('b')))
  checkPrinted("a\n b #c\nd", "a|bd", "Nx", BoostRegex())(
    Disjunction(Literal('a'), Sequence(Literal('b'), Literal('d')))
  )
  check("a\nb", "", BoostRegex())(Sequence(Literal('a'), Literal('\n'), Literal('b')))
  // The extended mode skips VT, and in `u32regex` the spaces of ICU, but ends a comment at a line terminator.
  checkPrinted("a\u000bb#c\fd", "abd", "x", BoostRegex())(Sequence(Literal('a'), Literal('b'), Literal('d')))
  checkPrinted("a\u3000b#c\u0085d", "abd", "x", BoostRegex(BoostRegex.Type.U32Regex)):
    Sequence(Literal('a'), Literal('b'), Literal('d'))
  // Over `char`, the source is read by its bytes, whose bytes the IR builder takes.
  check("\u00e9", "", BoostRegex())(Literal(0xe9))
