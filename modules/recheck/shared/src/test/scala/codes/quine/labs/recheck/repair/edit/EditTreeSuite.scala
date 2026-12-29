package codes.quine.labs.recheck
package repair
package edit

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.dialect.Dialect
import codes.quine.labs.resyntax.printer.Printer

class EditTreeSuite extends munit.FunSuite:

  given ctx: Context = Context()

  def treeOf(source: String, dialect: Dialect = Dialect.JavaScript(), flags: String = ""): EditTree =
    val pattern = Repair.Pattern.parse(source, flags, dialect)
    val features = RepairFeatureSet.from(dialect, pattern.flagSet, pattern.parsed.unitMode)
    EditTree(pattern.parsed.root, pattern.ir, features, Set.empty)

  def nodeOf(source: String, dialect: Dialect = Dialect.JavaScript(), flags: String = ""): NodeData =
    treeOf(source, dialect, flags).root.data

  test("EditTree#setWord"):
    def sizeOf(source: String): Option[Int] =
      val tree = treeOf(source)
      tree.setWord(tree.root).map(_.size)
    assertEquals(sizeOf("a(?:bc){1}"), None)
    assertEquals(sizeOf("ab{2}(?:cd)"), Some(5))
    // A word is not longer than an example.
    assertEquals(sizeOf("a{1000}"), Some(1000))
    assertEquals(sizeOf("a{1000000000}"), None)
    assertEquals(sizeOf("a{500}b{500}"), Some(1000))
    assertEquals(sizeOf("a{500}b{501}"), None)

  test("EditTree#edit: the nodes around the edits keep their texts"):
    val tree = treeOf("(?<n>a) b  # c\n|d", Dialect.Java(), "x")
    val Seq(a, _) = tree.root.child(0).dataChildren: @unchecked
    val edited = tree.edit(a -> Seq(nodeOf("x", Dialect.Java())))
    assertEquals(Printer.print(edited), "x b  # c\n|d")
