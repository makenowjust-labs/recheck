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

  test("NodeWriter#repeat: a node that a quantifier would not repeat as a whole is in a group"):
    val (root, writer) = parse("a*")
    assertEquals(Printer.print(writer.repeat(root.data, Quantifier.Plus(BacktrackStrategy.Greedy))), "(?:a*)+")
    assertEquals(Printer.print(writer.repeat(nodeOf("ab"), Quantifier.Star(BacktrackStrategy.Lazy))), "(?:ab)*?")
    assertEquals(Printer.print(writer.repeat(nodeOf("a"), Quantifier.Exact(2, BacktrackStrategy.Possessive))), "a{2}+")
    // Perl's `\x` without digits reads `{2}` after it as its digits.
    val (perl, perlWriter) = parse("\\x", Dialect.Perl())
    val repeated = perlWriter.repeat(perl.data, Quantifier.Exact(2, BacktrackStrategy.Greedy))
    assertEquals(Printer.print(repeated), "(?:\\x){2}")

  test("NodeWriter#times"):
    val (root, writer) = parse("a")
    assertEquals(Printer.print(writer.times(root.data, 1)), "a")
    assertEquals(Printer.print(writer.times(root.data, 2)), "a{2}")

  test("NodeWriter#uncaptured"):
    def uncaptured(source: String): String =
      val (root, writer) = parse(source, Dialect.PCRE())
      Printer.print(writer.uncaptured(root))
    assertEquals(uncaptured("((a)|b)c"), "(?:a|b)c")
    assertEquals(uncaptured("(?(?=(a))(b)|(c|d))"), "(?(?=a)b|(?:c|d))")
    assertEquals(uncaptured("(?(?=(a))(b))"), "(?(?=a)b)")
