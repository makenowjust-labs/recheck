package codes.quine.labs.resyntax.parser

import codes.quine.labs.resyntax.ast.AssertKind.*
import codes.quine.labs.resyntax.ast.BackReferenceStyle.*
import codes.quine.labs.resyntax.ast.BackslashKind.*
import codes.quine.labs.resyntax.ast.BacktrackStrategy.*
import codes.quine.labs.resyntax.ast.CaseCommandKind
import codes.quine.labs.resyntax.ast.CaseRegionEnd
import codes.quine.labs.resyntax.ast.CommandKind.Comment
import codes.quine.labs.resyntax.ast.CommandKind.InlineFlag
import codes.quine.labs.resyntax.ast.CommandKind.StartOption
import codes.quine.labs.resyntax.ast.EscapeClassKind.*
import codes.quine.labs.resyntax.ast.EscapeStyle.*
import codes.quine.labs.resyntax.ast.FlagSet
import codes.quine.labs.resyntax.ast.FlagSetDiff
import codes.quine.labs.resyntax.ast.GroupKind.*
import codes.quine.labs.resyntax.ast.Node
import codes.quine.labs.resyntax.ast.NodeData.*
import codes.quine.labs.resyntax.ast.Quantifier.*
import codes.quine.labs.resyntax.ast.Reference.*
import codes.quine.labs.resyntax.charset.UnitMode
import codes.quine.labs.resyntax.dialect.Dialect.*

class ParserSuite extends munit.FunSuite with ParserHelper:

  // Top
  error(")", "", All*)("Unmatched ')' at 0")

  // Comment
  check(" ", "x", DotNet, Java, PCRE, Perl(), Python(), Ruby())(Blank(" "))
  check("# foo", "x", DotNet, Java, PCRE, Perl(), Python(), Ruby())(Blank("# foo"))
  check("# \\\nfoo", "x", Python())(Blank("# \\\nfoo"))
  // Checked with Python 3.15.2.
  error("#\\", "x", Python())("Invalid backslash escape at 1")
  // The whitespace and the comment ends are checked with .NET 11.0.0, Java 27.0.1, PHP 8.5.12 with PCRE2 10.49,
  // Perl 5.44.0, Python 3.15.2 and Ruby 4.0.10.
  check("a\t\n\f\r b", "x", DotNet, Java, PCRE, Perl(), Python(), Ruby()):
    Sequence(Literal('a'), Blank("\t\n\f\r "), Literal('b'))
  check("a\u000bb", "x", DotNet, Java, PCRE, Perl(), Python())(Sequence(Literal('a'), Blank("\u000b"), Literal('b')))
  check("a\u000bb", "x", Ruby())(Sequence(Literal('a'), Literal(0x0b), Literal('b')))
  check("\u00a0*", "x", DotNet, Java, Perl(), Python(), Ruby())(Repeat(Literal(0xa0), Star(Greedy)))
  check("\u00a0*", "xu", PCRE)(Repeat(Literal(0xa0), Star(Greedy)))
  check("a\u0085\u200e\u200f\u2028\u2029b", "x", Perl()):
    Sequence(Literal('a'), Blank("\u0085\u200e\u200f\u2028\u2029"), Literal('b'))
  check("a\u0085\u200e\u200f\u2028\u2029b", "xu", PCRE):
    Sequence(Literal('a'), Blank("\u0085\u200e\u200f\u2028\u2029"), Literal('b'))
  check("a\u2028b", "x", DotNet, Java, Python(), Ruby())(Sequence(Literal('a'), Literal(0x2028), Literal('b')))
  check("\u0085*", "x", DotNet, Java, Python(), Ruby())(Repeat(Literal(0x85), Star(Greedy)))
  error("\u0085*", "x", Perl())("Nothing to repeat at 1")
  error("\u0085*", "xu", PCRE)("Nothing to repeat at 1")
  // In a byte mode, U+0085 is the bytes C2 85, and the byte 85 is whitespace.
  check("\u0085*", "x", PCRE, Perl(utf8 = false))(Repeat(Node(Literal(0xc2)), Star(Greedy), Some("\u0085*")))
  check("#c\r)", "x", DotNet, PCRE, Perl(), Python(), Ruby())(Blank("#c\r)"))
  error("#c\r)", "x", Java)("Unmatched ')' at 3")
  check("#c\r)", "xd", Java)(Blank("#c\r)"))
  check("(?d)#c\r)", "x", Java):
    Sequence(Command(InlineFlag(FlagSetDiff(FlagSet(hasIndices = true), None))), Blank("#c\r)"))
  error("#c\u0085)", "x", Java)("Unmatched ')' at 3")
  check("#c\u2028*", "x", Java)(Sequence(Blank("#c"), Repeat(Literal(0x2028), Star(Greedy))))
  check("#c\u0000a", "x", Java)(Sequence(Blank("#c"), Literal(0x00), Literal('a')))
  check("#c\u0000a", "x", DotNet, PCRE, Perl(), Python(), Ruby())(Blank("#c\u0000a"))
  check("(*NUL)#c\u0000a", "x", PCRE)(Sequence(Command(StartOption("NUL", None)), Blank("#c\u0000"), Literal('a')))
  check("(*CR)#c\n)", "xu", PCRE)(Sequence(Command(StartOption("CR", None)), Blank("#c\n)")))
  error("(*CR)#c\r)", "xu", PCRE)("Unmatched ')' at 8")
  check("(*CRLF)#c\r)", "x", PCRE)(Sequence(Command(StartOption("CRLF", None)), Blank("#c\r)")))
  error("(*CRLF)#c\r\n)", "x", PCRE)("Unmatched ')' at 11")
  error("(*ANY)#c\u0085)", "xu", PCRE)("Unmatched ')' at 9")
  check("(*CR)(*LF)#c\r)", "x", PCRE):
    Sequence(Command(StartOption("CR", None)), Command(StartOption("LF", None)), Blank("#c\r)"))
  // Java turns the extended mode on and off in the middle of a pattern.
  check("(?x)a b(?-x) c", "", Java):
    Sequence(
      Command(InlineFlag(FlagSetDiff(FlagSet(verbose = true), None))),
      Literal('a'),
      Blank(" "),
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
  check("\uD83D\uDE00", "", PCRE)(Sequence(Literal(0xf0), Literal(0x9f), Literal(0x98), Literal(0x80)))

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
  check("a{4294967294}", "", JavaScript, Python()):
    Repeat(Node(Literal('a')), Exact(Int.MaxValue, Greedy), Some("{4294967294}"))
  error("a{4294967295}", "", Python())("Number too big in {} quantifier at 2")
  check("a{99999999999999999999}", "", JavaScript):
    Repeat(Node(Literal('a')), Exact(Int.MaxValue, Greedy), Some("{99999999999999999999}"))
  check("a{02}b{1,03}", "", All*):
    Sequence(
      Repeat(Node(Literal('a')), Exact(2, Greedy), Some("{02}")),
      Repeat(Node(Literal('b')), Bounded(1, 3, Greedy), Some("{1,03}"))
    )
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
  check("a{,}", "", Python())(Repeat(Node(Literal('a')), Unbounded(0, Greedy), Some("{,}")))
  check("a{,}?", "", Python())(Repeat(Node(Literal('a')), Unbounded(0, Lazy), Some("{,}?")))
  check("a{,}+", "", Python())(Repeat(Node(Literal('a')), Unbounded(0, Possessive), Some("{,}+")))
  check("a{ ,}", "", Python())(Sequence(Literal('a'), Literal('{'), Literal(' '), Literal(','), Literal('}')))
  error("{,}", "", Python())("Nothing to repeat at 3")
  check("a {,}", "x", Python())(Repeat(Node(Literal('a')), Unbounded(0, Greedy), Some(" {,}")))
  check("a{, }", "x", Python())(Sequence(Literal('a'), Literal('{'), Literal(','), Blank(" "), Literal('}')))
  check("a{,3x", "", PCRE, Perl(), Python(), Ruby()):
    Sequence(Literal('a'), Literal('{'), Literal(','), Literal('3'), Literal('x'))
  check("a{ 2 }", "", PCRE, Perl())(Repeat(Node(Literal('a')), Exact(2, Greedy), Some("{ 2 }")))
  check("a{ 2 , 3 }", "", PCRE, Perl())(Repeat(Node(Literal('a')), Bounded(2, 3, Greedy), Some("{ 2 , 3 }")))
  check("a{\t2,\t}", "", PCRE, Perl())(Repeat(Node(Literal('a')), Unbounded(2, Greedy), Some("{\t2,\t}")))
  check("a{ ,3}", "", PCRE, Perl())(Repeat(Node(Literal('a')), MaxBounded(3, Greedy), Some("{ ,3}")))
  check("a{ 2}", "", DotNet, JavaScript, Python(), Ruby()):
    Sequence(Literal('a'), Literal('{'), Literal(' '), Literal('2'), Literal('}'))
  error("a{", "", Java)("Incomplete quantifier at 1")
  check("\\d{", "", DotNet, JavaScript, PCRE, Python(), Ruby())(Sequence(Backslash(EscapeClass(Digit)), Literal('{')))
  error("\\d{", "", Perl())("Unescaped left brace at 2")
  // Perl's lexer removes the commands of a regex literal, so the regex compiler does not see them before `{`.
  checkPrinted("\\E{x", "{x", "", Perl())(Sequence(Literal('{'), Literal('x')))
  check("\\u{", "", Perl()):
    CaseRegion(CaseCommandKind.UpperFirstCommand, Seq(part(Literal('{'), "{")), CaseRegionEnd.NextCharacter)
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
  check("a{2}{3}", "", Java)(Repeat(Node(Literal('a')), Exact(2, Greedy), Some("{2}{3}")))
  check("a*?{2,}+", "", Java)(Repeat(Node(Literal('a')), Star(Lazy), Some("*?{2,}+")))
  error("a{2}{3}", "", DotNet, JavaScript, PCRE, Perl(), Python())("Nested quantifier at 7")
  error("a{2}*", "", Java)("Nested quantifier at 4")
  // Java's curly quantifier that follows nothing is kept in the blank before it, and not kept without one.
  checkPrinted("({1})", "()", "", Java)(Group(IndexedCapture, Sequence()))
  check("( {2,})", "x", Java)(Group(IndexedCapture, Blank(" {2,}")))
  check("({1})", "", Perl())(Group(IndexedCapture, Sequence(Literal('{'), Literal('1'), Literal('}'))))
  error("({1})", "", DotNet, JavaScript, PCRE, Python(), Ruby())("Nothing to repeat at 4")
  check("a *", "x", DotNet, Java, PCRE, Perl(), Python(), Ruby())(Repeat(Node(Literal('a')), Star(Greedy), Some(" *")))
  check("a{2} {3}", "x", Java)(Repeat(Node(Literal('a')), Exact(2, Greedy), Some("{2} {3}")))
  check("a| {1}", "x", Java)(Disjunction(Literal('a'), Blank(" {1}")))
  check("a| {1}", "x", Perl()):
    Disjunction(Literal('a'), Sequence(Blank(" "), Literal('{'), Literal('1'), Literal('}')))
  error("a*+", "", DotNet, JavaScript)("Nested quantifier at 2")
  check("^*", "", DotNet, Java, Perl(), Ruby())(Repeat(Caret, Star(Greedy)))
  error("^*", "", JavaScript, PCRE, Python())("Nothing to repeat at 1")
  check("$+", "", DotNet, Java, Perl(), Ruby())(Repeat(Dollar, Plus(Greedy)))
  error("$*", "", JavaScript, PCRE, Python())("Nothing to repeat at 1")
  check("\\b?", "", DotNet, Java, Perl(), Ruby())(Repeat(Backslash(Assert(Boundary(None))), Question(Greedy)))
  error("\\b?", "", JavaScript, PCRE, Python())("Nothing to repeat at 2")
  check("\\A{2}", "", DotNet, Java, Perl(), Ruby())(Repeat(Backslash(Assert(Begin)), Exact(2, Greedy)))
  error("\\A{2}", "", PCRE, Python())("Nothing to repeat at 5")
  error("(?=a)*", "u", JavaScript)("Nothing to repeat at 5")
  error("(?<=a)*", "", JavaScript)("Nothing to repeat at 6")
  check("}", "", All*)(Literal('}'))
  error("}", "u", JavaScript)("Incomplete quantifier at 0")
  check("a(?#x)*", "", DotNet, PCRE, Perl(), Python(), Ruby()):
    Repeat(Node(Literal('a')), Star(Greedy), Some("(?#x)*"))
  check("a(?#x)(?#y)+", "", DotNet, PCRE, Perl(), Python(), Ruby()):
    Repeat(Node(Literal('a')), Plus(Greedy), Some("(?#x)(?#y)+"))
  check("a(?#x){2}", "", DotNet, PCRE, Perl(), Python(), Ruby()):
    Repeat(Node(Literal('a')), Exact(2, Greedy), Some("(?#x){2}"))
  check("a(?#x)b", "", DotNet, PCRE, Perl(), Python(), Ruby())(
    Sequence(Literal('a'), Command(Comment("x")), Literal('b'))
  )
  error("(?#x)*", "", DotNet, PCRE, Perl(), Python(), Ruby())("Nothing to repeat at 5")
  error("(?#x){2}", "", DotNet, PCRE, Python(), Ruby())("Nothing to repeat at 8")
  check("(?#x){2}", "", Perl())(Sequence(Command(Comment("x")), Literal('{'), Literal('2'), Literal('}')))
  error("a(?i)(?#x)*", "", DotNet, PCRE, Perl(), Ruby())("Nothing to repeat at 10")
  check("a+(?#x)?", "", DotNet, PCRE, Perl(), Ruby())(Repeat(Node(Literal('a')), Plus(Lazy), Some("+(?#x)?")))
  error("a+(?#x)?", "", Python())("Nested quantifier at 7")
  check("a+(?#x)+", "", PCRE, Perl(), Ruby())(Repeat(Node(Literal('a')), Plus(Possessive), Some("+(?#x)+")))
  error("a+(?#x)+", "", DotNet)("Nested quantifier at 7")
  check("a{2}(?#x)?", "", DotNet, PCRE, Perl())(Repeat(Node(Literal('a')), Exact(2, Lazy), Some("{2}(?#x)?")))
  check("a{2}(?#x)?", "", Ruby()):
    Repeat(Node(Repeat(Literal('a'), Exact(2, Greedy))), Question(Greedy), Some("(?#x)?"))
  error("a{2}(?#x)?", "", Python())("Nested quantifier at 9")
  check("a+ ?", "x", DotNet, Java, PCRE, Perl())(Repeat(Node(Literal('a')), Plus(Lazy), Some("+ ?")))
  check("a+ #x\n?", "x", DotNet, Java, PCRE, Perl())(Repeat(Node(Literal('a')), Plus(Lazy), Some("+ #x\n?")))
  check("a{1,2} ?", "x", DotNet, Java, PCRE, Perl())(Repeat(Node(Literal('a')), Bounded(1, 2, Lazy), Some("{1,2} ?")))
  check("a+ ?", "x", Ruby())(Repeat(Node(Repeat(Literal('a'), Plus(Greedy))), Question(Greedy), Some(" ?")))
  error("a+ ?", "x", Python())("Nested quantifier at 3")
  // Java skips whitespace and comments in `{n,m}` except before the first digit (checked with Java 27.0.1).
  check("a{1 0}", "x", Java)(Repeat(Node(Literal('a')), Exact(10, Greedy), Some("{1 0}")))
  check("a{1 ,2 }", "x", Java)(Repeat(Node(Literal('a')), Bounded(1, 2, Greedy), Some("{1 ,2 }")))
  check("a{1,#c\n}", "x", Java)(Repeat(Node(Literal('a')), Unbounded(1, Greedy), Some("{1,#c\n}")))
  error("a{ 1}", "x", Java)("Incomplete quantifier at 1")

  // Caret
  check("^", "", All*)(Caret)

  // Dollar
  check("$", "", All*)(Dollar)

  // Dot
  check(".", "", All*)(Dot)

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
    assert(node.equalsWithoutLoc(Node(Sequence(Literal(0xd800), Literal('a')))), node)

  // python-regex reads `{,}` as `*`, and repeats the node before inline flags and comments (regex 2026.12.2).
  check("a{,}", "", PythonRegex())(Repeat(Node(Literal('a')), Unbounded(0, Greedy), Some("{,}")))
  // The AST keeps the inline flags after the repeat.
  checkPrinted("a(?i)*", "a*(?i)", "", PythonRegex()):
    Sequence(Repeat(Literal('a'), Star(Greedy)), Command(InlineFlag(FlagSetDiff(FlagSet(ignoreCase = true), None))))
  error("(?i)*", "", PythonRegex())("Nothing to repeat at 4")
  error("a*(?#x)?", "", PythonRegex())("Nested quantifier at 7")
  // python-regex skips the whitespace of `str.isspace` in `V1`, the ASCII one in `V0`, and the comments in the extended
  // mode also in a construct (regex 2026.12.2).
  check("a{ 1, 2 }", "x", PythonRegex())(Repeat(Node(Literal('a')), Bounded(1, 2, Greedy), Some("{ 1, 2 }")))
  check("a* ?", "x", PythonRegex())(Repeat(Node(Literal('a')), Star(Lazy), Some("* ?")))
  check("a\u3000\u001cb", "xV1", PythonRegex())(Sequence(Literal('a'), Blank("\u3000\u001c"), Literal('b')))
  check("a\u3000\u001cb", "x", PythonRegex()):
    Sequence(Literal('a'), Literal(0x3000), Literal(0x1c), Literal('b'))
  check("a\u00a0b", "xV1", PythonRegex(Python.Type.Bytes))(Sequence(Literal('a'), Blank("\u00a0"), Literal('b')))
  check("a\u00a0b", "x", PythonRegex(Python.Type.Bytes))(Sequence(Literal('a'), Literal(0xa0), Literal('b')))
  check("a#\u0085b", "x", PythonRegex())(Sequence(Literal('a'), Blank("#\u0085b")))
  check("a\u2005b", "xV1", PythonRegex())(Sequence(Literal('a'), Blank("\u2005"), Literal('b')))
  check("a\u2005b(?V1)", "x", PythonRegex()):
    Sequence(
      Literal('a'),
      Blank("\u2005"),
      Literal('b'),
      Command(InlineFlag(FlagSetDiff(FlagSet(version1 = true), None)))
    )
  check("a\u2005b", "x", PythonRegex())(Sequence(Literal('a'), Literal(0x2005), Literal('b')))
  error("( ?:a)", "x", PythonRegex())("Nothing to repeat at 2")
  check("\\1 23", "x", PythonRegex())(Backslash(Escape(BareOctal, 0x53, Some("1 23"))))
  checkPrinted("\\1 2", "\\12", "x", PythonRegex()):
    Backslash(EscapeBackReference(BareBackReference, IndexedReference(12)))

  // ICU repeats `^` and `$`, but not the other zero-width assertions, and repeats a literal across `\Q\E`.
  check("^*$?", "", ICU)(Sequence(Repeat(Caret, Star(Greedy)), Repeat(Dollar, Question(Greedy))))
  error("\\b*", "", ICU)("Nothing to repeat at 2")
  check("a\\Q\\E*", "", ICU)(Repeat(Node(Literal('a')), Star(Greedy), Some("\\Q\\E*")))
  error("a{16777216}", "", ICU)("Number too big in {} quantifier at 2")
  error("a}", "", ICU)("Incomplete quantifier at 1")
  error("a{2}{3}", "", ICU)("Nested quantifier at 7")
  error("a{,2}", "", ICU)("Incomplete quantifier at 1")

  // Boost.Regex's quantifiers skip any whitespace in braces, and `N` (`newline_alt`) reads `\n` as `|`.
  check("a{ 1 ,\n2 }", "", BoostRegex())(Repeat(Node(Literal('a')), Bounded(1, 2, Greedy), Some("{ 1 ,\n2 }")))
  check("a{,2}", "", BoostRegex())(Sequence(Literal('a'), Literal('{'), Literal(','), Literal('2'), Literal('}')))
  check("a{1\n}", "N", BoostRegex())(Repeat(Node(Literal('a')), Exact(1, Greedy), Some("{1\n}")))
  // `char` reads a number as `std::istream` does, and a negative maximum is none.
  check("a{+2}b{1,-2}", "", BoostRegex()):
    Sequence(
      Repeat(Node(Literal('a')), Exact(2, Greedy), Some("{+2}")),
      Repeat(Node(Literal('b')), Unbounded(1, Greedy), Some("{1,-2}"))
    )
  check("a{-1}", "", BoostRegex())(Sequence(Literal('a'), Literal('{'), Literal('-'), Literal('1'), Literal('}')))
  check("a{99999999999999999999}", "", BoostRegex()):
    Sequence(Literal('a') +: Literal('{') +: "99999999999999999999}".map(Literal(_))*)
  // `u32regex` reads the digits of Unicode (e.g. the fullwidth `\uff12`), but no sign, so `+` repeats `{`.
  check("a{\uff12}", "", BoostRegex(BoostRegex.Type.U32Regex)):
    Repeat(Node(Literal('a')), Exact(2, Greedy), Some("{\uff12}"))
  check("a{b}", "", BoostRegex(BoostRegex.Type.U32Regex)):
    Sequence(Literal('a'), Literal('{'), Literal('b'), Literal('}'))
  check("a{+2}", "", BoostRegex(BoostRegex.Type.U32Regex)):
    Sequence(Literal('a'), Repeat(Literal('{'), Plus(Greedy)), Literal('2'), Literal('}'))
  // `u32regex` reads a number above `INTMAX_MAX / 10` as none after its digits, which makes the maximum none.
  check("a{1,9223372036854775807}", "", BoostRegex(BoostRegex.Type.U32Regex)):
    Repeat(Node(Literal('a')), Unbounded(1, Greedy), Some("{1,9223372036854775807}"))
  error("a**", "", BoostRegex())("Nested quantifier at 2")
  // The extended mode skips only whitespace before `?` and `+` of a quantifier.
  check("a* ?b+ +", "x", BoostRegex()):
    Sequence(
      Repeat(Node(Literal('a')), Star(Lazy), Some("* ?")),
      Repeat(Node(Literal('b')), Plus(Possessive), Some("+ +"))
    )
  error("a* #c\n?", "x", BoostRegex())("Nested quantifier at 6")
  // `(?i)` is an empty group, which a quantifier repeats.
  check("a(?i)+", "", BoostRegex()):
    Sequence(Literal('a'), Repeat(Command(InlineFlag(FlagSetDiff(FlagSet(ignoreCase = true), None))), Plus(Greedy)))
  error("\\b*", "", BoostRegex())("Nothing to repeat at 2")
  error("^*", "", BoostRegex())("Nothing to repeat at 1")
  // The AST does not keep whether an alternative ends with `|` or `\n`.
  checkPrinted("a\nb", "a|b", "N", BoostRegex())(Disjunction(Literal('a'), Literal('b')))
  checkPrinted("a\n b #c\nd", "a| b #c\nd", "Nx", BoostRegex()):
    Disjunction(Literal('a'), Sequence(Blank(" "), Literal('b'), Blank(" #c\n"), Literal('d')))
  check("a\nb", "", BoostRegex())(Sequence(Literal('a'), Literal('\n'), Literal('b')))
  // The extended mode skips VT, and in `u32regex` the spaces of ICU, but ends a comment at a line terminator.
  check("a\u000bb#c\fd", "x", BoostRegex()):
    Sequence(Literal('a'), Blank("\u000b"), Literal('b'), Blank("#c\f"), Literal('d'))
  check("a\u3000b#c\u0085d", "x", BoostRegex(BoostRegex.Type.U32Regex)):
    Sequence(Literal('a'), Blank("\u3000"), Literal('b'), Blank("#c\u0085"), Literal('d'))
  // Over `char`, the source is the UTF-8 bytes.
  check("\u00e9", "", BoostRegex())(Sequence(Literal(0xc3), Literal(0xa9)))
