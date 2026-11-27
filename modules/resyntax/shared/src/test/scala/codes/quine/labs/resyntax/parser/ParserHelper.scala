package codes.quine.labs.resyntax.parser

import codes.quine.labs.resyntax.ast.FlagSet
import codes.quine.labs.resyntax.ast.Green
import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.SourceLocation
import codes.quine.labs.resyntax.ast.SyntaxNode
import codes.quine.labs.resyntax.charset.UnitMode
import codes.quine.labs.resyntax.dialect.Dialect
import codes.quine.labs.resyntax.dialect.Dialect.*
import codes.quine.labs.resyntax.dialect.PerlSource
import codes.quine.labs.resyntax.printer.Printer

trait ParserHelper:
  self: munit.FunSuite =>

  /** Checks the node of a pattern, and that the node without its text is printed as the pattern. */
  def check(s: String, flags: String, dialects: Dialect*)(expected: NodeData)(using loc: munit.Location): Unit =
    checkPrinted(s, s, flags, dialects*)(expected)

  /** Checks the node of a pattern, and that the node without its text is printed as `printed`. */
  def checkPrinted(s: String, printed: String, flags: String, dialects: Dialect*)(expected: NodeData)(using
      loc: munit.Location
  ): Unit =
    for dialect <- dialects do
      test(s"Parser.parse: /$s/$flags in $dialect"):
        val flagSet = FlagSet.parse(flags, dialect)
        val mode = Parser.determineUnitMode(s, flagSet, dialect)
        val result = Parser.parse(s, flagSet, dialect, mode)
        assertEquals(result.green, expected)
        assertSyntaxTree(result, s, flagSet, dialect, mode)
        assertPrinted(expected, printed, flagSet, dialect, mode)

  /** Checks the node of a pattern, whose node without its text is not printed as a source of the same node (e.g. Perl's
    * `\Uß`, or python-regex's `a{, }` in the extended mode).
    */
  def checkParsed(s: String, flags: String, dialects: Dialect*)(expected: NodeData)(using
      loc: munit.Location
  ): Unit =
    for dialect <- dialects do
      test(s"Parser.parse: /$s/$flags in $dialect"):
        val flagSet = FlagSet.parse(flags, dialect)
        val mode = Parser.determineUnitMode(s, flagSet, dialect)
        val result = Parser.parse(s, flagSet, dialect, mode)
        assertEquals(result.green, expected)
        assertSyntaxTree(result, s, flagSet, dialect, mode)

  def error(s: String, flags: String, dialects: Dialect*)(message: String)(using loc: munit.Location): Unit =
    for dialect <- dialects do
      test(s"Parser.parse: /$s/$flags in $dialect with error \"$message\""):
        val flagSet = FlagSet.parse(flags, dialect)
        interceptMessage[ParsingException](message):
          Parser.parse(s, flagSet, dialect, Parser.determineUnitMode(s, flagSet, dialect))

  /** Checks a Perl pattern from a runtime string, which Perl's lexer does not rewrite. */
  def checkPerlString(s: String, flags: String)(expected: NodeData)(using loc: munit.Location): Unit =
    test(s"Parser.parse: /$s/$flags in Perl from a string"):
      val flagSet = FlagSet.parse(flags, PerlString)
      val mode = Parser.determineUnitMode(s, flagSet, PerlString)
      val result = Parser.parse(s, flagSet, PerlString, mode)
      assertEquals(result.green, expected)
      assertSyntaxTree(result, s, flagSet, PerlString, mode)
      assertPrinted(expected, s, flagSet, PerlString, mode)

  def errorPerlString(s: String, flags: String)(message: String)(using loc: munit.Location): Unit =
    test(s"Parser.parse: /$s/$flags in Perl from a string with error \"$message\""):
      interceptMessage[ParsingException](message):
        parsePerlString(s, flags)

  /** Asserts that the tree is the source: the text of the root is the source, and the children of a node are in its
    * range in the order of the source.
    */
  def assertSyntaxTree(root: SyntaxNode, source: String, flagSet: FlagSet, dialect: Dialect, mode: UnitMode)(using
      munit.Location
  ): Unit =
    assertEquals(root.loc, SourceLocation(0, source.length))
    assertEquals(Printer.print(root.green, flagSet, dialect, mode), source)
    def walk(node: SyntaxNode): Unit =
      var pos = node.loc.start
      for child <- node.children do
        assert(pos <= child.loc.start && child.loc.end <= node.loc.end, s"$child in $node")
        pos = child.loc.end
        walk(child)
    walk(root)

  /** Asserts that the node without its text is printed as the text, and that the parser reads it as the same node. */
  def assertPrinted(node: Green, text: String, flagSet: FlagSet, dialect: Dialect, mode: UnitMode)(using
      munit.Location
  ): Unit =
    val printed = Printer.print(node, flagSet, dialect, mode)
    assertEquals(printed, text)
    assertEquals(Parser.parse(printed, flagSet, dialect, mode).green, node, printed)

  val PerlString: Dialect = Perl(source = PerlSource.String)

  def parsePerlString(s: String, flags: String): SyntaxNode =
    val flagSet = FlagSet.parse(flags, PerlString)
    Parser.parse(s, flagSet, PerlString, Parser.determineUnitMode(s, flagSet, PerlString))

  val All: Seq[Dialect] = Seq(DotNet, Java, JavaScript, PCRE, Perl(), Python(), Ruby())
