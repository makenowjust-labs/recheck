package codes.quine.labs.resyntax.ir
package build

import codes.quine.labs.resyntax.ast.FlagSet
import codes.quine.labs.resyntax.charset.UnitMode
import codes.quine.labs.resyntax.dialect.Dialect
import codes.quine.labs.resyntax.parser.Parser

class NodeKeySuite extends munit.FunSuite:

  test("NodeKey#equals"):
    val root = Parser.parse("aa", FlagSet(), Dialect.JavaScript, UnitMode.UTF16)
    val node = root.child(0)
    assertEquals(NodeKey(node), NodeKey(root.child(0)))
    assertEquals(NodeKey(node).hashCode, NodeKey(root.child(0)).hashCode)
    // An equal node at another place is another key.
    assertNotEquals(NodeKey(node), NodeKey(root.child(1)))
    assertNotEquals[Any, Any](NodeKey(node), node)
