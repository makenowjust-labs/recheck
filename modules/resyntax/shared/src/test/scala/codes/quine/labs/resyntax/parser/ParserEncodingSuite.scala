package codes.quine.labs.resyntax.parser

import codes.quine.labs.resyntax.ast.BackslashKind.*
import codes.quine.labs.resyntax.ast.BacktrackStrategy.*
import codes.quine.labs.resyntax.ast.CommandKind
import codes.quine.labs.resyntax.ast.EscapeClassKind
import codes.quine.labs.resyntax.ast.EscapeStyle
import codes.quine.labs.resyntax.ast.ExpectedNodes.*
import codes.quine.labs.resyntax.ast.Quantifier.*
import codes.quine.labs.resyntax.ast.SourceLocation
import codes.quine.labs.resyntax.ast.SyntaxNode
import codes.quine.labs.resyntax.dialect.Dialect
import codes.quine.labs.resyntax.dialect.Dialect.*

class ParserEncodingSuite extends munit.FunSuite with ParserHelper:

  def root(s: String, flags: String, dialect: Dialect): SyntaxNode = parse(s, flags, dialect).root

  def childLocs(node: SyntaxNode): Seq[SourceLocation] = node.children.map(_.loc)

  // Python's bytes pattern has no Unicode escape, and its characters are bytes of Latin-1.
  val PythonBytes: Dialect = Python(Python.Type.Bytes)
  error("\\u0041", "", PythonBytes)("Invalid backslash escape at 1")
  error("[\\u0041]", "", PythonBytes)("Invalid backslash escape at 2")
  error("\\U00000041", "", PythonBytes)("Invalid backslash escape at 1")
  error("\\N{DIGIT ONE}", "", PythonBytes)("Invalid backslash escape at 1")
  error("a\u0101", "", PythonBytes)("Non-Latin-1 character in bytes pattern at 1")
  check("\u00e9+", "", PythonBytes)(Repeat(Literal(0xe9), Plus(Greedy)))
  check("\\x41", "", PythonBytes)(Backslash(Escape(EscapeStyle.Hex2, 0x41)))
  check("\\u0041", "", Python())(Backslash(Escape(EscapeStyle.UnicodeHex4, 0x41)))
  check("\u0101", "", Python())(Literal(0x101))

  // PCRE reads UTF-8 by `u` or `(*UTF)`, and bytes otherwise.
  // The AST of a source read by its bytes has its characters, whose bytes the IR builder takes.
  for flags <- Seq("", "u") do
    check("\u00e9+", flags, PCRE())(Repeat(Literal(0xe9), Plus(Greedy)))
    // A range between bytes is between the bytes next to its hyphen (e.g. `86-F0`).
    check("[\uD834\uDF06-\uD834\uDF08a-z]", flags, PCRE()):
      Class(
        false,
        ClassUnion(
          ClassRange(ClassLiteral(0x1d306), ClassLiteral(0x1d308)),
          ClassRange(ClassLiteral('a'), ClassLiteral('z'))
        )
      )
  checkSameTree("\\Q\u00e9\\E*", "\u00e9*", "", PCRE())(Repeat(Literal(0xe9), Star(Greedy)))
  checkSameTree("[\\Q\u00e9\\E]", "[\u00e9]", "", PCRE())(Class(false, ClassLiteral(0xe9)))
  check("(*UTF)\u00e9", "", PCRE())(Sequence(Command(CommandKind.StartOption("UTF", None)), Literal(0xe9)))
  check("(*CRLF)(*UTF8)\u00e9", "", PCRE())(
    Sequence(
      Command(CommandKind.StartOption("CRLF", None)),
      Command(CommandKind.StartOption("UTF8", None)),
      Literal(0xe9)
    )
  )
  check("(*UTF)\\x{100}", "", PCRE())(
    Sequence(Command(CommandKind.StartOption("UTF", None)), Backslash(Escape(EscapeStyle.HexBracket, 0x100)))
  )
  error("(?<\u00e9>a)", "", PCRE())("Invalid identifier at 3")
  error("\\C", "u", PCRE())("Invalid backslash escape at 1")
  check("(*UTF)\\C", "", PCRE())(
    Sequence(Command(CommandKind.StartOption("UTF", None)), Backslash(EscapeClass(EscapeClassKind.CodeUnit)))
  )
  // `(*UTF)` is an option only at the start.
  error("a(*UTF)\\x{100}", "", PCRE())("Invalid group at 3")

  error("\u00e9\u00e9\\x{100}", "", PCRE())("Code point too large at 5")

  // Perl's byte strings are UTF-8 bytes.
  val PerlBytes: Dialect = Perl(utf8 = false)
  check("\u00e9+", "", PerlBytes, Perl())(Repeat(Literal(0xe9), Plus(Greedy)))
  check("[\u00e9-\u00e0]", "", PerlBytes)(Class(false, ClassRange(ClassLiteral(0xe9), ClassLiteral(0xe0))))
  error("[\u00e9-\u00e0]", "", Perl())("Out of order class range at 1")
  // The case commands do not change non-ASCII bytes.
  checkSameTree("\\U\u00e9a", "\u00e9A", "", PerlBytes)(Sequence(Literal(0xe9), Literal('A')))

  // Ruby's ASCII-8BIT regexp reads the UTF-8 bytes of the source (as `Regexp.new(source.b, Regexp::NOENCODING)`).
  val RubyBytes: Dialect = Ruby(Ruby.Encoding.ASCII8Bit)
  for (flags, dialect) <- Seq(("n", Ruby()), ("", RubyBytes)) do
    check("\u00e9+", flags, dialect)(Repeat(Literal(0xe9), Plus(Greedy)))
    check("[\u00e9-\u00e0]", flags, dialect)(Class(false, ClassRange(ClassLiteral(0xe9), ClassLiteral(0xe0))))
    error("\\u00e9", flags, dialect)("Incompatible character encoding at 1")
    error("\\u{41 e9}", flags, dialect)("Incompatible character encoding at 6")
    check("\\u0041", flags, dialect)(Backslash(Escape(EscapeStyle.UnicodeHex4, 0x41)))
    checkSameTree("\\xff", "\\xFF", flags, dialect)(Backslash(Escape(EscapeStyle.Hex2, 0xff)))
    check("é\\u{41 42}[\\u{41 42}-z]", flags, dialect):
      val escapes = Seq(0x41, 0x42).map(value => Escape(EscapeStyle.UnicodeBracket, value))
      val list = UnicodeList(escapes.map(Backslash(_)))
      val Seq(a, b) = escapes.map(ClassBackslashValue(_))
      Sequence(Literal(0xe9), list, Class(false, ClassUnicodeList(Seq(a, ClassRange(b, ClassLiteral('z'))))))

  // A character between two hyphens ends a range with its first byte and begins the next one with its last byte.
  for dialect <- Seq(PCRE(), PerlBytes, RubyBytes, BoostRegex(BoostRegex.Type.Char)) do
    error("[a-\u00e9-z]", "", dialect)("Out of order class range at 3")
    check("[a-\u00e9-\u00ff]", "", dialect):
      Class(false, ClassRangeChain(ClassLiteral('a'), ClassLiteral(0xe9), ClassLiteral(0xff)))
    check("[a-\u00e9-\u00ff-\u00e9]", "", dialect):
      Class(
        false,
        ClassRangeChain(ClassLiteral('a'), ClassLiteral(0xe9), ClassLiteral(0xff), ClassLiteral(0xe9))
      )
    check("[a-\u00e9-]", "", dialect):
      Class(false, ClassUnion(ClassRange(ClassLiteral('a'), ClassLiteral(0xe9)), ClassLiteral('-')))
  check("[a-\u00e9-z]", "u", PCRE()):
    Class(
      false,
      ClassUnion(ClassRange(ClassLiteral('a'), ClassLiteral(0xe9)), ClassLiteral('-'), ClassLiteral('z'))
    )
  checkSameTree("[a-\\Q\u00e9\\E-\u00ff]", "[a-\u00e9-\u00ff]", "", PCRE()):
    Class(false, ClassRangeChain(ClassLiteral('a'), ClassLiteral(0xe9), ClassLiteral(0xff)))
  // Ruby's `\u{...}` has the ranges with the values beside it.
  check("[\\u{41 42}-\u00e9-\u00ff]", "", RubyBytes):
    val Seq(a, b) = Seq(0x41, 0x42).map(value => ClassBackslashValue(Escape(EscapeStyle.UnicodeBracket, value)))
    Class(false, ClassUnicodeList(Seq(a, ClassRangeChain(b, ClassLiteral(0xe9), ClassLiteral(0xff)))))

  // Boost.Regex's `\c` takes only the first byte of a character.
  val BoostBytes: Dialect = BoostRegex(BoostRegex.Type.Char)
  check("\\c\u0800+", "", BoostBytes)(Repeat(Backslash(ControlBytes(0x800, Vector(0x00, 0xa0, 0x80))), Plus(Greedy)))
  check("[\\c\u00e9-\u00c3]", "", BoostBytes):
    Class(false, ClassRange(ClassBackslashValue(ControlBytes(0xe9, Vector(0xe3, 0xa9))), ClassLiteral(0xc3)))

  // The length of a name in `[:name:]`, which decides whether it is a POSIX class, is in bytes.
  error("[[:\u0800:]]", "", PerlBytes)("Unknown POSIX class at 1")
  check("[[:\u0800:]", "", Perl()):
    Class(false, ClassUnion(ClassLiteral('['), ClassLiteral(':'), ClassLiteral(0x800), ClassLiteral(':')))
  error(s"[[:${"\u00e9" * 11}:]]", "", Ruby())("Unknown POSIX class at 1")
  check("[[:" + "\u00e9" * 11 + ":]", "", RubyBytes):
    Class(false, ClassUnion("[:".map(ClassLiteral(_)) ++ Seq.fill(11)(ClassLiteral(0xe9)) :+ ClassLiteral(':')))

  // PCRE and Perl skip the byte 0x85 as a blank in the extended mode, even in a character and after a backslash.
  for dialect <- Seq(PCRE(), PerlBytes) do
    check("\u00c5+", "x", dialect)(Repeat(ByteLiteral(0xc3), Plus(Greedy)))
    check("\u314f", "x", dialect)(ByteLiteral(0xe3, 0x8f))
    check("\u0085", "x", dialect)(ByteLiteral(0xc2))
    check("\\\u00c5", "x", dialect)(ByteLiteral(0xc3))
    check("\u00e9", "x", dialect)(Literal(0xe9))
    check("\u00c5", "", dialect)(Literal(0xc5))
    check("[\u00c5]", "x", dialect)(Class(false, ClassLiteral(0xc5)))
  // A quote keeps the byte.
  check("\\Q\u00c5\\E", "x", PCRE())(Literal(0xc5))
  check("\\Q\u00c5\\E", "x", PerlBytes)(Backslash(Unknown(0xc5)))
  check("\u00c5", "x", RubyBytes)(Literal(0xc5))

  // A comment ends at the byte 0x85 of a character with `(*ANY)`, but not at U+2028, whose bytes have no terminator.
  for (s, nodes) <- Seq(
      "#\u00c5a" -> Seq(Literal('a')),
      "#\u314fa" -> Seq(ByteLiteral(0x8f), Literal('a')),
      "#\u2028a\nb" -> Seq(Literal('b'))
    )
  do check(s"(*ANY)$s", "x", PCRE())(Sequence(Command(CommandKind.StartOption("ANY", None)) +: nodes))
  check("#\u00c5a\nb", "x", PCRE())(Literal('b'))

  check("a\u00e9", "", Ruby())(Sequence(Literal('a'), Literal(0xe9)))
  checkSameTree("\\u00e9", "\\u00E9", "", Ruby())(Backslash(Escape(EscapeStyle.UnicodeHex4, 0xe9)))

  test("Parser.parse: the nodes of a source read by its bytes are at their characters"):
    assertEquals(
      childLocs(root("(?(?=\u00e9)\u00e9|a)", "", PCRE())),
      Seq(SourceLocation(5, 6), SourceLocation(7, 8), SourceLocation(9, 10))
    )
    assertEquals(
      childLocs(root("(?(?C1)(?=\u00e9)a)", "", PCRE())),
      Seq(SourceLocation(10, 11), SourceLocation(12, 13))
    )
    assertEquals(childLocs(root("()(?(1)\u00e9)", "", PCRE()).child(1)), Seq(SourceLocation(7, 8)))
    assertEquals(childLocs(root("(?|\u00e9|a)", "", PCRE())), Seq(SourceLocation(3, 4), SourceLocation(5, 6)))
    assertEquals(childLocs(root("(?~|\u00e9|a)", "", RubyBytes)), Seq(SourceLocation(4, 5), SourceLocation(6, 7)))
    assertEquals(childLocs(root("(?~|\u00e9)", "", RubyBytes)), Seq(SourceLocation(4, 5)))
    val intersection = root("[\u00e9&&[\\d]]", "", RubyBytes).child(0)
    assertEquals(intersection.loc, SourceLocation(1, 8))
    assertEquals(childLocs(intersection), Seq(SourceLocation(1, 2), SourceLocation(4, 8)))
    assertEquals(childLocs(intersection.child(1)), Seq(SourceLocation(5, 7)))
    // The escapes of `\u{...}` are at their digits, and a range with the value beside the list spans them.
    val list = root("é[\\u{41 42}-z]", "", RubyBytes).child(1).child(0)
    assertEquals(list.loc, SourceLocation(2, 13))
    assertEquals(childLocs(list), Seq(SourceLocation(5, 7), SourceLocation(8, 13)))
    assertEquals(childLocs(list.child(1)), Seq(SourceLocation(8, 10), SourceLocation(12, 13)))
