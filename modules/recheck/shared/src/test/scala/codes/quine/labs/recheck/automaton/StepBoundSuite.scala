package codes.quine.labs.recheck
package automaton

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.fuzz.FuzzProgram
import codes.quine.labs.recheck.parameters.Parameters
import codes.quine.labs.recheck.vm.Interpreter
import codes.quine.labs.resyntax.dialect.Dialect

class StepBoundSuite extends munit.FunSuite:

  /** A default context. */
  given ctx: Context = Context()

  def count(
      source: String,
      limit: Int = Int.MaxValue,
      dialect: Dialect = Dialect.JavaScript(),
      maxNFASize: Int = Parameters.DefaultMaxNFASize
  ): Option[Double] =
    val ir = ReDoS.parse(source, "", dialect)
    StepBound.count(ir, limit, maxNFASize = maxNFASize, maxRepeatCount = Parameters.DefaultMaxRepeatCount)

  test("StepBound.count"):
    assertEquals(count("^abc"), Some(3.0))
    assertEquals(count("^(?:a|a){3}$"), Some(14.0))
    assertEquals(count("^(?:a|a){24}$"), Some(Math.pow(2, 25) - 2))
    // The branches of the different characters do not add up.
    assertEquals(count("^(?:a|b){24}$"), Some(48.0))
    // Nor do the states that no input reaches together: only `a` and `b` lead to `(?:c|bc)` twice in turn.
    assertEquals(count("^(?:[ab]|cb){24}$").map(_ < 200), Some(true))
    // On `aaaa`, the search and `a` read each character, and `b` reads the ones after the first.
    assertEquals(count("ab"), Some(11.0))
    // The steps up to the limit are enough to tell.
    assert(count("^(?:a|a){24}$", limit = 1000).exists(steps => 1000 <= steps && steps < 3000))
    // The bound does not tell these.
    assertEquals(count("^(?<=a)b"), None)
    assertEquals(count("^(?*a+)b+$", dialect = Dialect.PCRE()), None)
    assertEquals(count("^(?:){24}(?:|){24}$"), None)
    assertEquals(count("^(?:a|b)cdef", maxNFASize = 3), None)
    assertEquals(count("^(?:a*b*){3}c{1000}", limit = 100), None)

  test("StepBound.count: the steps of the VM are not beyond the bound"):
    val sources = Seq(
      "^(?:a|a){3}b$",
      "^(?:a|b|ab){4}$",
      "^(?:a?){4}a{2}$",
      "^a{0,3}a{0,3}$",
      "^(?=(?:a|a){2}b)a*$",
      "^(a|ab)\\1(?:b|c)?$",
      "^(?:[ab]|c){2,4}b$",
      "a{1,3}b",
      "(?:a|ab){2}c"
    )
    def inputs(size: Int): Iterator[String] =
      if size == 0 then Iterator("") else inputs(size - 1).flatMap(s => "abc".iterator.map(s + _))
    for source <- sources do
      val ir = ReDoS.parse(source, "", Dialect.JavaScript())
      val program = FuzzProgram.from(ir).program
      val bound = count(source).get
      val opts = Interpreter.Options(limit = Int.MaxValue, accelerationHitRatio = 0)
      for input <- (0 to ir.width.toInt.min(6)).iterator.flatMap(inputs) do
        val steps = Interpreter.run(program, ir.mode.decode(input), opts).steps
        assert(steps <= bound, s"$source on $input: $steps > $bound")

  test("StepBound.reaches"):
    def reaches(source: String): Boolean =
      StepBound.reaches(
        ReDoS.parse(source, "", Dialect.JavaScript()),
        Parameters.DefaultExponentialAttackLimit,
        maxNFASize = Parameters.DefaultMaxNFASize,
        maxRepeatCount = Parameters.DefaultMaxRepeatCount
      )
    assert(!reaches("^(?:a|a){24}$"))
    assert(reaches("^(?:a|a){21}b{25}$"))
    assert(!reaches("^(?:a|b){24}c*$"))
    // The step count is enough to tell without the automaton, which does not have the look-behind.
    assert(!reaches("^(?<=a)b"))
