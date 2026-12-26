package codes.quine.labs.resyntax.ast

import codes.quine.labs.resyntax.dialect.Dialect
import codes.quine.labs.resyntax.parser.Parser

class SyntaxNodeSuite extends munit.FunSuite:

  def parse(source: String): SyntaxNode = Parser.parse(source, FlagSet(), Dialect.JavaScript()).root

  test("SyntaxNode#ancestors"):
    val root = parse("a(b*)")
    val group = root.child(1)
    val repeat = group.child(0)
    assertEquals(repeat.child(0).ancestors.toSeq, Seq(repeat, group, root))
    assertEquals(root.ancestors.toSeq, Seq.empty)

  test("SyntaxNode#nextSiblings, SyntaxNode#previousSiblings"):
    val root = parse("abcd")
    val Seq(a, b, c, d) = root.children: @unchecked
    assertEquals(b.nextSiblings, Seq(c, d))
    assertEquals(c.previousSiblings, Seq(b, a))
    assertEquals(d.nextSiblings, Seq.empty)
    assertEquals(a.previousSiblings, Seq.empty)
    assertEquals(root.nextSiblings, Seq.empty)
    assertEquals(root.previousSiblings, Seq.empty)

  test("SyntaxNode#toString"):
    assertEquals(parse("ab").child(1).toString, "SyntaxNode(Literal(98), 1-2)")

  test("SyntaxNode#equals"):
    val root = parse("aa")
    val node = root.child(0)
    assertEquals(node, root.child(0))
    assertEquals(node.hashCode, root.child(0).hashCode)
    // An equal node at another place is another node.
    assertEquals(node.green, root.child(1).green)
    assertNotEquals(node, root.child(1))
