package codes.quine.labs.resyntax.ast

import codes.quine.labs.resyntax.dialect.Dialect
import codes.quine.labs.resyntax.parser.Parser

class SyntaxNodeSuite extends munit.FunSuite:

  test("SyntaxNode#equals"):
    val root = Parser.parse("aa", FlagSet(), Dialect.JavaScript).root
    val node = root.child(0)
    assertEquals(node, root.child(0))
    assertEquals(node.hashCode, root.child(0).hashCode)
    // An equal node at another place is another node.
    assertEquals(node.green, root.child(1).green)
    assertNotEquals(node, root.child(1))
