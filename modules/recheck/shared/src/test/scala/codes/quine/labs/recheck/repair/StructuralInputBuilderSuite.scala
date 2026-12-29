package codes.quine.labs.recheck
package repair

import scala.concurrent.duration.*

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.exception.TimeoutException
import codes.quine.labs.resyntax.dialect.Dialect

class StructuralInputBuilderSuite extends munit.FunSuite:

  given ctx: Context = Context()

  def inputsOf(source: String, dialect: Dialect = Dialect.Java(), flags: String = ""): Seq[String] =
    StructuralInputBuilder.build(ReDoS.parse(source, flags, dialect).ir).map(_.string.iterator.map(_.toChar).mkString)

  test("StructuralInputBuilder.build"):
    assertEquals(inputsOf("^(?:a|bc)$").take(2), Seq("a", "bc"))
    assertEquals(inputsOf("^a{2,3}$").take(2), Seq("aa", "aaa"))
    assert(inputsOf("^(?:a|b)+$").contains("ababababab"))
    assert(inputsOf("^x(?:a|b)?y$").toSet.intersect(Set("xay", "xby", "xy")).size == 3)
    // An iteration does not start with the delimiter.
    assert(inputsOf("^[a;]*;").forall(!_.startsWith(";;")))
    // The inputs are not too long.
    assertEquals(inputsOf("^a{1001}$"), Seq.empty)
    assertEquals(inputsOf("^(?:a{1001}){2}$"), Seq.empty)
    // Nothing matches the empty set, but the repetition may skip it.
    assertEquals(inputsOf("^x[]$", Dialect.JavaScript()), Seq.empty)
    assert(inputsOf("^x[]*$", Dialect.JavaScript()).contains("x"))

  test("StructuralInputBuilder.build: large patterns"):
    // A count as large as this has too long inputs, or iterates nothing.
    assert(inputsOf("^(?:b+|[a!]{1000000000})$").contains("bb"))
    assert(inputsOf("^(?:\\b){1000000000}a$").contains("a"))
    assert(inputsOf("^" + "a*b" * 300 + "$").nonEmpty)
    // The items are too long together, though each of them is not.
    assertEquals(inputsOf("^" + ".{999}" * 80 + "$"), Seq.empty)
    // The inputs are over the limit, and have the alternatives of the last item.
    val classes = (0x3000 until 0x3064).map(c => s"[${c.toChar}-\u4000]").mkString
    assert(inputsOf(s"^$classes(?:x|y)$$").exists(_.endsWith("y")))
    val ir = ReDoS.parse("a*b", "", Dialect.Java()).ir
    intercept[TimeoutException](StructuralInputBuilder.build(ir)(using Context(timeout = (-1).second)))

  test("StructuralInputBuilder.build: back-references"):
    assert(inputsOf("^(a|b)\\1$").toSet.intersect(Set("aa", "bb")).size == 2)
    assert(inputsOf("^\\1(a)$", Dialect.JavaScript()).contains("a"))

  test("StructuralInputBuilder.build: dialects"):
    assert(inputsOf("^(a)?(?(1)b|c)$", Dialect.PCRE()).toSet.intersect(Set("ab", "ac")).size == 2)
    assert(inputsOf("^(?>ab)$").contains("ab"))
    assert(Set("aabd", "bcbcbd").subsetOf(inputsOf("^[a\\q{bc}]+[\\q{bd}e]$", Dialect.JavaScript(), "v").toSet))
