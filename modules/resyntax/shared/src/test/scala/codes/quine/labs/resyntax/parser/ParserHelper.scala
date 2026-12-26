package codes.quine.labs.resyntax.parser

import codes.quine.labs.resyntax.ast.FlagSet
import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.SourceLocation
import codes.quine.labs.resyntax.ast.SyntaxNode
import codes.quine.labs.resyntax.dialect.Dialect
import codes.quine.labs.resyntax.dialect.Dialect.*
import codes.quine.labs.resyntax.dialect.PerlSource
import codes.quine.labs.resyntax.printer.Printer

trait ParserHelper:
  self: munit.FunSuite =>

  /** Checks the node of a pattern. */
  def check(s: String, flags: String, dialects: Dialect*)(expected: NodeData)(using loc: munit.Location): Unit =
    for dialect <- dialects do
      test(s"Parser.parse: /$s/$flags in $dialect"):
        assertParsed(s, flags, dialect, expected)

  /** Checks the node of a pattern, and that another pattern has the same node (e.g. `a{2}` for `a{02}`). */
  def checkSameTree(s: String, other: String, flags: String, dialects: Dialect*)(expected: NodeData)(using
      loc: munit.Location
  ): Unit =
    for dialect <- dialects do
      test(s"Parser.parse: /$s/$flags in $dialect"):
        assertParsed(s, flags, dialect, expected)
        assertParsed(other, flags, dialect, expected)

  def error(s: String, flags: String, dialects: Dialect*)(message: String)(using loc: munit.Location): Unit =
    for dialect <- dialects do
      test(s"Parser.parse: /$s/$flags in $dialect with error \"$message\""):
        interceptMessage[ParsingException](message)(parse(s, flags, dialect))

  /** Checks a Perl pattern from a runtime string, which Perl's lexer does not rewrite. */
  def checkPerlString(s: String, flags: String)(expected: NodeData)(using loc: munit.Location): Unit =
    test(s"Parser.parse: /$s/$flags in Perl from a string"):
      assertParsed(s, flags, PerlString, expected)

  def errorPerlString(s: String, flags: String)(message: String)(using loc: munit.Location): Unit =
    test(s"Parser.parse: /$s/$flags in Perl from a string with error \"$message\""):
      interceptMessage[ParsingException](message)(parse(s, flags, PerlString))

  /** Asserts that the pattern is parsed as the node, and that the tree is the source. */
  def assertParsed(s: String, flags: String, dialect: Dialect, expected: NodeData)(using munit.Location): Unit =
    val root = parse(s, flags, dialect).root
    assertEquals(root.green, expected)
    assertSyntaxTree(root, s)

  /** Asserts that the tree is the source: the text of the root is the source, and the children of a node are in its
    * range in the order of the source.
    */
  def assertSyntaxTree(root: SyntaxNode, source: String)(using munit.Location): Unit =
    assertEquals(root.loc, SourceLocation(0, source.length))
    assertEquals(Printer.print(root.green), source)
    def walk(node: SyntaxNode): Unit =
      var pos = node.loc.start
      for child <- node.children do
        assert(pos <= child.loc.start && child.loc.end <= node.loc.end, s"$child in $node")
        pos = child.loc.end
        walk(child)
    walk(root)

  def parse(s: String, flags: String, dialect: Dialect): ParseResult =
    Parser.parse(s, FlagSet.parse(flags, dialect), dialect)

  val PerlString: Dialect = Perl(source = PerlSource.String)

  val All: Seq[Dialect] = Seq(DotNet(), Java(), JavaScript(), PCRE(), Perl(), Python(), Ruby())
