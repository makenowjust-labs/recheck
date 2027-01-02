package codes.quine.labs.resyntax.ir

import codes.quine.labs.resyntax.charset.CharSet
import codes.quine.labs.resyntax.charset.UString
import codes.quine.labs.resyntax.ir.IRRequiredLiterals.Run

class IRRequiredLiteralsSuite extends munit.FunSuite:

  def string(str: String): UString = UString.from(str.map(_.toInt))

  def run(before: Int, str: String): Run = Run(before, str.map(c => CharSet.single(c)))

  /** The required literals of `.ab.{2}c.`. */
  val literals: IRRequiredLiterals = IRRequiredLiterals(Seq(run(1, "ab"), run(2, "c")), 1)

  test("IRRequiredLiterals#size"):
    assertEquals(literals.size, 7)
    assertEquals(IRRequiredLiterals.empty.size, 0)
    // The sums of large sizes do not overflow.
    val large = IRRequiredLiterals.ofSize(Long.MaxValue)
    assertEquals((large ++ large).size, large.size)
    assertEquals((large ++ literals ++ large).size, large.size)

  test("IRRequiredLiterals#isEmpty"):
    assert(IRRequiredLiterals.empty.isEmpty)
    assert(!literals.isEmpty)
    assert(!IRRequiredLiterals.ofSize(1).isEmpty)

  test("IRRequiredLiterals#++"):
    val any = IRRequiredLiterals.ofSize(1)
    val ab = IRRequiredLiterals.of(run(0, "ab").chars)
    val c = IRRequiredLiterals.of(run(0, "c").chars)
    assertEquals(any ++ ab ++ any ++ any ++ c ++ any, literals)
    assertEquals(any ++ (ab ++ (any ++ (any ++ (c ++ any)))), literals)

  test("IRRequiredLiterals#missingFrom"):
    def missing(str: String): IRRequiredLiterals = literals.missingFrom(string(str))
    for str <- Seq("xabxxcx", "ababxxcx", "abxababcabcab") do assertEquals(missing(str), IRRequiredLiterals.empty, str)
    for str <- Seq("", "x", "abxxcx", "xbaxxcx") do assertEquals(missing(str), literals, str)
    for str <- Seq("xab", "xabxc", "xabcx") do assertEquals(missing(str), literals.copy(runs = Seq(run(2, "c"))), str)
    assertEquals(missing("xabxxc"), IRRequiredLiterals.ofSize(1))

  test("IRRequiredLiterals#literals"):
    assertEquals(literals.literals, string("abc"))

  test("IRRequiredLiterals#toUString"):
    assertEquals(literals.toUString('x'), string("xabxxcx"))
