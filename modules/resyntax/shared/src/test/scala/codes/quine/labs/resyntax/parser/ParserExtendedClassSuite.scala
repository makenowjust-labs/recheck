package codes.quine.labs.resyntax.parser

import codes.quine.labs.resyntax.ast.BackslashKind.*
import codes.quine.labs.resyntax.ast.CaseCommandKind
import codes.quine.labs.resyntax.ast.ClassItemData
import codes.quine.labs.resyntax.ast.CommandKind
import codes.quine.labs.resyntax.ast.EscapeClassKind.*
import codes.quine.labs.resyntax.ast.EscapeStyle.*
import codes.quine.labs.resyntax.ast.ExpectedNodes.*
import codes.quine.labs.resyntax.ast.ExtendedClassItem
import codes.quine.labs.resyntax.ast.ExtendedClassOperatorKind
import codes.quine.labs.resyntax.ast.ExtendedClassOperatorKind.*
import codes.quine.labs.resyntax.ast.FlagSet
import codes.quine.labs.resyntax.ast.FlagSetDiff
import codes.quine.labs.resyntax.ast.Green
import codes.quine.labs.resyntax.ast.GroupKind
import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.TextElement
import codes.quine.labs.resyntax.ast.Trivia
import codes.quine.labs.resyntax.dialect.Dialect.*

class ParserExtendedClassSuite extends munit.FunSuite with ParserHelper:

  def bracket(item: ClassItemData): ExtendedClassItem = Operand(ClassNest(false, item))

  def literal(c: Char): ExtendedClassItem = bracket(ClassLiteral(c))

  def interpolation(kind: GroupKind, node: NodeData): ExtendedClassItem = Interpolation(Group(kind, node))

  /** Checks the trivia of a Perl pattern in the order of the source. */
  def checkTrivia(s: String)(expected: Trivia*)(using loc: munit.Location): Unit =
    def triviaOf(node: Green): Seq[Trivia] = node.text.elements.flatMap:
      case TextElement.Piece(_)       => Seq.empty
      case TextElement.Child(index)   => triviaOf(node.children(index))
      case TextElement.Trivia(trivia) => Seq(trivia)

    test(s"Parser.parse: the trivia of /$s/ in Perl"):
      assertEquals(triviaOf(parse(s, "", Perl()).root.green), expected)

  // Operands
  check("(?[[a]])", "", Perl())(ExtendedClass(literal('a')))
  check("(?[[^a-c]])", "", Perl())(
    ExtendedClass(Operand(ClassNest(true, ClassRange(ClassLiteral('a'), ClassLiteral('c')))))
  )
  // A bracketed class skips the blanks of `xx`, but not the other white space or comments.
  check("(?[[ ^ a #\n]])", "", Perl())(
    ExtendedClass(Operand(ClassNest(true, ClassUnion(ClassLiteral('a'), ClassLiteral('#'), ClassLiteral('\n')))))
  )
  checkTrivia("(?[[ ^ a #\n]])")(Trivia.Blank(" "), Trivia.Blank(" "), Trivia.Blank(" "))
  checkTrivia("(?[[ a\t- z ]])")(Trivia.Blank(" "), Trivia.Blank("\t"), Trivia.Blank(" "), Trivia.Blank(" "))
  check("(?[[]a[]])", "", Perl())(
    ExtendedClass(bracket(ClassUnion(ClassLiteral(']'), ClassLiteral('a'), ClassLiteral('['))))
  )
  check("(?[[:word:]-[:^lower:]])", "", Perl())(
    ExtendedClass(Operation(Minus, Operand(ClassPOSIX(false, "word")), Operand(ClassPOSIX(true, "lower"))))
  )
  // Only `[:name:]` with a known name is a POSIX class, and the others are bracketed classes.
  check("(?[[:foo:]])", "", Perl())(ExtendedClass(bracket(ClassUnion(":foo:".map(c => ClassLiteral(c))))))
  check("(?[[=a=]])", "", Perl())(ExtendedClass(bracket(ClassUnion("=a=".map(c => ClassLiteral(c))))))
  check("(?[\\x61-\\p{L}])", "", Perl())(
    ExtendedClass(
      Operation(
        Minus,
        Operand(ClassBackslashValue(Escape(Hex2, 0x61))),
        Operand(ClassBackslashClass(UnicodeProperty("L")))
      )
    )
  )
  check("(?[\\w&\\N{U+41}])", "", Perl())(
    ExtendedClass(
      Operation(Ampersand, Operand(ClassBackslashClass(Word)), Operand(ClassBackslashValue(Escape(NamedHex, 0x41))))
    )
  )
  check("(?[\\b])", "", Perl())(ExtendedClass(Operand(ClassBackslashValue(Escape(Single('b'), 8)))))
  check("(?[\\101+\\x{ 4_1 }+\\o{ 101 }])", "", Perl())(
    ExtendedClass(
      Operation(
        Plus,
        Operation(
          Plus,
          Operand(ClassBackslashValue(Escape(BareOctal, 0x41))),
          Operand(ClassBackslashValue(Escape(HexBracket, 0x41)))
        ),
        Operand(ClassBackslashValue(Escape(Octal, 0x41)))
      )
    )
  )
  check("(?[\\#+\\!])", "", Perl())(
    ExtendedClass(
      Operation(Plus, Operand(ClassBackslashValue(Unknown('#'))), Operand(ClassBackslashValue(Unknown('!'))))
    )
  )
  check("(?[\\\u00e9])", "", Perl())(ExtendedClass(Operand(ClassBackslashValue(Unknown(0xe9)))))
  // A source read by its bytes has the bytes after the first one out of the escape, where `0x85` is a blank.
  error("(?[\\\u00e9])", "", Perl(utf8 = false))("Unexpected character at 4")
  test("Parser.parse: /(?[\\\u0145])/ in Perl(utf8 = false) with a split character"):
    interceptMessage[SplitCharacterException]("Character split across nodes at 4"):
      parse("(?[\\\u0145])", "", Perl(utf8 = false))

  // Operators
  check("(?[[a]+[b]|[c]-[d]^[e]])", "", Perl())(
    ExtendedClass(
      Operation(
        ExtendedClassOperatorKind.Caret,
        Operation(Minus, Operation(Bar, Operation(Plus, literal('a'), literal('b')), literal('c')), literal('d')),
        literal('e')
      )
    )
  )
  check("(?[[a]+[b]&[c]&[d]-[e]])", "", Perl())(
    ExtendedClass(
      Operation(
        Minus,
        Operation(
          Plus,
          literal('a'),
          Operation(Ampersand, Operation(Ampersand, literal('b'), literal('c')), literal('d'))
        ),
        literal('e')
      )
    )
  )
  check("(?[!![a]&[b]])", "", Perl())(
    ExtendedClass(Operation(Ampersand, Complement(Complement(literal('a'))), literal('b')))
  )
  check("(?[([a]+[b])&!([c])])", "", Perl())(
    ExtendedClass(
      Operation(Ampersand, Paren(Operation(Plus, literal('a'), literal('b'))), Complement(Paren(literal('c'))))
    )
  )

  // White space and comments
  check("(?[ [a] ])", "", Perl())(ExtendedClass(literal('a')))
  checkTrivia("(?[ [a] ])")(Trivia.Blank(" "), Trivia.Blank(" "))
  check("(?[\t[a]\n+\u000b\u0085\u200e\u2028[b]\f\r])", "", Perl())(
    ExtendedClass(Operation(Plus, literal('a'), literal('b')))
  )
  check("(?[[a]#c\r+[b]\n-(?#d)[c]])", "", Perl())(ExtendedClass(Operation(Minus, literal('a'), literal('c'))))
  checkTrivia("(?[[a]#c\r+[b]\n-(?#d) [c]])")(
    Trivia.Blank("#c\r+[b]\n"),
    Trivia.Comment("(?#d)"),
    Trivia.Blank(" ")
  )
  check("(?[ ! ( [a] ) ])", "", Perl())(ExtendedClass(Complement(Paren(literal('a')))))

  // Interpolated extended classes
  check("(?[(?^u:(?[[a]]))+[b]])", "", Perl())(
    ExtendedClass(
      Operation(
        Plus,
        interpolation(GroupKind.ResetFlag(FlagSet(unicode = true)), ExtendedClass(literal('a'))),
        literal('b')
      )
    )
  )
  check("(?[(?i-x:(?#c)(?s)(?:(?[[a]])))])", "", Perl())(
    ExtendedClass(
      interpolation(
        GroupKind.InlineFlag(FlagSetDiff(FlagSet(ignoreCase = true), Some(FlagSet(verbose = true)))),
        Sequence(
          Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(dotAll = true), None))),
          Group(GroupKind.NonCapture, ExtendedClass(literal('a')))
        )
      )
    )
  )
  check("(?[(?^x: (?[[a]]) )])", "", Perl())(
    ExtendedClass(interpolation(GroupKind.ResetFlag(FlagSet(verbose = true)), ExtendedClass(literal('a'))))
  )
  check("(?[(?^:(?[[a]])(?^i))])", "", Perl())(
    ExtendedClass(
      interpolation(
        GroupKind.ResetFlag(FlagSet()),
        Sequence(ExtendedClass(literal('a')), Command(CommandKind.ResetFlag(FlagSet(ignoreCase = true))))
      )
    )
  )
  error("(?[(?^:(*FAIL)(?[[a]]))])", "", Perl())("Expecting interpolated extended charclass at 3")
  error("(?[(?^:(?[[a]])(*FAIL))])", "", Perl())("Expecting interpolated extended charclass at 3")
  error("(?[(?^:(?1)(?[[a]]))])", "", Perl())("Expecting interpolated extended charclass at 3")
  error("(?[(?^:(?[[a]])[b])])", "", Perl())("Expecting interpolated extended charclass at 3")
  error("(?[(?^:[a])])", "", Perl())("Expecting interpolated extended charclass at 3")
  error("(?[(?^:((?[[a]])))])", "", Perl())("Expecting interpolated extended charclass at 3")
  error("(?[(?i)[a]])", "", Perl())("Expecting interpolated extended charclass at 3")
  error("(?[(?:(?[[a]]))])", "", Perl())("Unexpected character at 4")

  // Errors
  error("(?[\\N{U+41.42}])", "", Perl())("\\N{} here is restricted to one character at 14")
  error("(?[[\\N{U+41.42}]])", "", Perl())("\\N{} here is restricted to one character at 15")
  error("(?[])", "", Perl())("Incomplete expression within '(?[ ])' at 3")
  error("(?[ ])", "", Perl())("Incomplete expression within '(?[ ])' at 4")
  error("(?[()])", "", Perl())("Incomplete expression within '(?[ ])' at 4")
  error("(?[[a]+])", "", Perl())("Incomplete expression within '(?[ ])' at 7")
  error("(?[[a]&!])", "", Perl())("Incomplete expression within '(?[ ])' at 8")
  error("(?[ a ])", "", Perl())("Unexpected character at 4")
  error("(?[$])", "", Perl())("Unexpected character at 3")
  error("(?[[a]x])", "", Perl())("Unexpected character at 6")
  error("(?[([a]x)])", "", Perl())("Unexpected character at 7")
  error("(?[+[a]])", "", Perl())("Unexpected binary operator with no preceding operand at 3")
  error("(?[&[a]])", "", Perl())("Unexpected binary operator with no preceding operand at 3")
  error("(?[[a]++[b]])", "", Perl())("Unexpected binary operator with no preceding operand at 7")
  error("(?[[a][b]])", "", Perl())("Operand with no preceding operator at 6")
  error("(?[[a]![b]])", "", Perl())("Operand with no preceding operator at 6")
  error("(?[[a]([b])])", "", Perl())("Operand with no preceding operator at 6")
  error("(?[([a]])", "", Perl())("Unmatched ( at 3")
  error("(?[[a])])", "", Perl())("Unexpected ')' at 6")
  error("(?[[a]] )", "", Perl())("Unexpected ']' with no following ')' in (?[... at 6")
  error("(?[[a]]", "", Perl())("Unexpected ']' with no following ')' in (?[... at 6")
  error("(?[", "", Perl())("Syntax error in (?[...]) at 3")
  error("(?[[a]", "", Perl())("Syntax error in (?[...]) at 6")
  error("(?[([a]", "", Perl())("Syntax error in (?[...]) at 7")
  error("(?[[a]#c])", "", Perl())("Syntax error in (?[...]) at 10")

  // `use re 'strict'`
  error("(?[\\q])", "", Perl())("Unrecognized escape at 4")
  error("(?[\\8])", "", Perl())("Unrecognized escape at 4")
  error("(?[[\\A]])", "", Perl())("Unrecognized escape at 5")
  error("(?[\\0])", "", Perl())("Need exactly 3 octal digits at 4")
  error("(?[\\0123])", "", Perl())("Need exactly 3 octal digits at 4")
  error("(?[\\x4])", "", Perl())("Non-hex character at 5")
  error("(?[\\x])", "", Perl())("Non-hex character at 5")
  error("(?[\\x412])", "", Perl())("Use \\x{...} for more than two hex characters at 5")
  error("(?[\\x{}])", "", Perl())("Invalid backslash escape at 6")
  error("(?[\\x{41g}])", "", Perl())("Invalid backslash escape at 8")
  error("(?[[\\w-z]])", "", Perl())("Invalid class range at 4")
  error("(?[[a-\\d]])", "", Perl())("Invalid class range at 4")
  // An interpolated extended class is out of the strict rules, but its own extended class is not.
  error("(?[(?^:(?[\\q]))])", "", Perl())("Unrecognized escape at 11")

  // The other dialects read `(?[` as an inline flag group.
  error("(?[a])", "", PCRE())("Invalid flag at 2")

  // Perl's lexer applies the case commands to the text of a regex literal up to its end.
  check("(?[ !([\\Ua]) + (?^:(?[[b]])) ])", "", Perl())(
    ExtendedClass(
      Operation(
        Plus,
        Complement(Paren(literal('A'))),
        interpolation(GroupKind.ResetFlag(FlagSet()), ExtendedClass(literal('B')))
      )
    )
  )
  checkTrivia("(?[ \\U[a] \\E ])")(
    Trivia.Blank(" "),
    Trivia.CaseCommand(CaseCommandKind.UpperCommand, "\\U"),
    Trivia.Blank(" "),
    Trivia.CaseCommand(CaseCommandKind.EndCaseCommand, "\\E"),
    Trivia.Blank(" ")
  )
  check("(?[[\\U\u00df]])", "", Perl())(
    ExtendedClass(bracket(ClassExpansion(Seq(ClassLiteral('S'), ClassLiteral('S')))))
  )
  error("(?[\\c\\U\u00df])", "", Perl())("Unexpected character at 7")
