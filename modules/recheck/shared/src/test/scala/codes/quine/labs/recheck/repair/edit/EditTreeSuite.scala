package codes.quine.labs.recheck
package repair
package edit

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.resyntax.ast.BacktrackStrategy
import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.Quantifier
import codes.quine.labs.resyntax.dialect.Dialect
import codes.quine.labs.resyntax.printer.Printer

class EditTreeSuite extends munit.FunSuite:

  given ctx: Context = Context()

  def treeOf(source: String, dialect: Dialect = Dialect.JavaScript, flags: String = ""): EditTree =
    val pattern = Repair.Pattern.parse(source, flags, dialect)
    val features = RepairFeatureSet.from(dialect, pattern.flagSet, pattern.parsed.mode)
    EditTree(pattern.parsed.root, pattern.ir, features, Set.empty)

  def nodeOf(source: String, dialect: Dialect = Dialect.JavaScript, flags: String = ""): NodeData =
    treeOf(source, dialect, flags).root.data

  test("EditTree#sequence: a node whose first character the node before reads as its part is in a group"):
    val tree = treeOf("(a)\\1")
    val reference = tree.root.child(1).data
    assertEquals(Printer.print(tree.sequence(Seq(reference, nodeOf("1")))), "\\1(?:1)")
    assertEquals(Printer.print(tree.sequence(Seq(reference, nodeOf("a")))), "\\1a")
    // A low surrogate after a high surrogate is a part of the character in a dialect reading code points.
    val (high, low) = (0xd83d.toChar.toString, 0xde00.toChar.toString)
    val unicode = treeOf(high, flags = "u")
    val pair = unicode.sequence(Seq(unicode.root.data, nodeOf(low, flags = "u")))
    assertEquals(Printer.print(pair), s"$high(?:$low)")

  test("EditTree#repeat: a node that a quantifier would not repeat as a whole is in a group"):
    val tree = treeOf("a*")
    assertEquals(Printer.print(tree.repeat(tree.root.data, Quantifier.Plus(BacktrackStrategy.Greedy))), "(?:a*)+")
    assertEquals(Printer.print(tree.repeat(nodeOf("ab"), Quantifier.Star(BacktrackStrategy.Lazy))), "(?:ab)*?")
    assertEquals(Printer.print(tree.repeat(nodeOf("a"), Quantifier.Exact(2, BacktrackStrategy.Possessive))), "a{2}+")
    // Perl's `\x` without digits reads `{2}` after it as its digits.
    val perl = treeOf("\\x", Dialect.Perl())
    val repeated = perl.repeat(perl.root.data, Quantifier.Exact(2, BacktrackStrategy.Greedy))
    assertEquals(Printer.print(repeated), "(?:\\x){2}")

  test("EditTree#edit: the nodes around the edits keep their texts"):
    val tree = treeOf("(?<n>a) b  # c\n|d", Dialect.Java, "x")
    val Seq(a, _) = tree.root.child(0).dataChildren: @unchecked
    val edited = tree.edit(a -> Seq(nodeOf("x", Dialect.Java)))
    assertEquals(Printer.print(edited), "x b  # c\n|d")
