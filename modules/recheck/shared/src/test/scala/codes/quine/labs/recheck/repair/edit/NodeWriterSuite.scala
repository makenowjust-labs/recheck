package codes.quine.labs.recheck
package repair
package edit

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.resyntax.ast.BacktrackStrategy
import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.Quantifier
import codes.quine.labs.resyntax.ast.SyntaxNode
import codes.quine.labs.resyntax.dialect.Dialect
import codes.quine.labs.resyntax.printer.Printer

class NodeWriterSuite extends munit.FunSuite:

  given ctx: Context = Context()

  /** Returns the root of the pattern and the writer of its syntax. */
  def parse(
      source: String,
      dialect: Dialect = Dialect.JavaScript(),
      flags: String = ""
  ): (SyntaxNode, NodeWriter) =
    val pattern = Repair.Pattern.parse(source, flags, dialect)
    (pattern.parsed.root, NodeWriter(RepairFeatureSet.from(dialect, pattern.flagSet, pattern.parsed.unitMode)))

  def nodeOf(source: String, flags: String = ""): NodeData = parse(source, flags = flags)._1.data

  test("NodeWriter#sequence: a node whose first character the node before reads as its part is in a group"):
    val (root, writer) = parse("(a)\\1")
    val reference = root.child(1).data
    assertEquals(Printer.print(writer.sequence(Seq(reference, nodeOf("1")))), "\\1(?:1)")
    assertEquals(Printer.print(writer.sequence(Seq(reference, nodeOf("a")))), "\\1a")
    // A low surrogate after a high surrogate is a part of the character in a dialect reading code points.
    val (high, low) = (0xd83d.toChar.toString, 0xde00.toChar.toString)
    val (unicode, unicodeWriter) = parse(high, flags = "u")
    val pair = unicodeWriter.sequence(Seq(unicode.data, nodeOf(low, flags = "u")))
    assertEquals(Printer.print(pair), s"$high(?:$low)")

  test("NodeWriter#sequence: escapes whose next character is a part of them"):
    def joined(first: String, second: String, dialect: Dialect): String =
      val (root, writer) = parse(first, dialect)
      val node = writer.sequence(Seq(root.data, parse(second, dialect)._1.data))
      val source = Printer.print(node)
      assertEquals(parse(source, dialect)._1.green, node, source)
      source
    assertEquals(joined("\\0", "1", Dialect.PCRE()), "\\0(?:1)")
    assertEquals(joined("\\xA", "B", Dialect.PCRE()), "\\xA(?:B)")
    assertEquals(joined("\\xA", "g", Dialect.PCRE()), "\\xAg")
    assertEquals(joined("\\k", "<", Dialect.Ruby()), "\\k(?:<)")
    assertEquals(joined("\\k", "a", Dialect.Ruby()), "\\ka")

  test("NodeWriter#repeat: a node that a quantifier would not repeat as a whole is in a group"):
    val (root, writer) = parse("a*")
    assertEquals(Printer.print(writer.repeat(root.data, Quantifier.Plus(BacktrackStrategy.Greedy))), "(?:a*)+")
    assertEquals(Printer.print(writer.repeat(nodeOf("ab"), Quantifier.Star(BacktrackStrategy.Lazy))), "(?:ab)*?")
    assertEquals(Printer.print(writer.repeat(nodeOf("a"), Quantifier.Exact(2, BacktrackStrategy.Possessive))), "a{2}+")
    // Perl's `\x` without digits reads `{2}` after it as its digits.
    val (perl, perlWriter) = parse("\\x", Dialect.Perl())
    val repeated = perlWriter.repeat(perl.data, Quantifier.Exact(2, BacktrackStrategy.Greedy))
    assertEquals(Printer.print(repeated), "(?:\\x){2}")
    // PCRE reads `{` after `\N` as the start of a name.
    val (nonNewline, pcreWriter) = parse("\\N", Dialect.PCRE())
    val twice = pcreWriter.repeat(nonNewline.data, Quantifier.Exact(2, BacktrackStrategy.Greedy))
    assertEquals(Printer.print(twice), "(?:\\N){2}")

  test("NodeWriter#times"):
    val (root, writer) = parse("a")
    assertEquals(Printer.print(writer.times(root.data, 1)), "a")
    assertEquals(Printer.print(writer.times(root.data, 2)), "a{2}")

  test("NodeWriter#uncaptured"):
    def uncaptured(source: String, dialect: Dialect = Dialect.PCRE(), flags: String = ""): String =
      val (root, writer) = parse(source, dialect, flags)
      val node = writer.uncaptured(root)
      val uncaptured = Printer.print(node)
      assertEquals(parse(uncaptured, dialect, flags)._1.green, node, uncaptured)
      uncaptured
    assertEquals(uncaptured("((a)|b)c"), "(?:a|b)c")
    assertEquals(uncaptured("(?(?=(a))(b)|(c|d))"), "(?(?=a)b|(?:c|d))")
    assertEquals(uncaptured("(?(?=(a))(b))"), "(?(?=a)b)")
    // The child of a repetition is in a group unless the quantifier repeats it as a whole.
    assertEquals(uncaptured("(a){,3}"), "a{,3}")
    assertEquals(uncaptured("(\\b)+"), "(?:\\b)+")
    assertEquals(uncaptured("(\\N{U+41.42})+", Dialect.Perl()), "\\N{U+41.42}+")
    // The blank that keeps a digit out of the escape goes with the group.
    assertEquals(uncaptured("(\\0 )1", flags = "x"), "\\0(?:1)")
