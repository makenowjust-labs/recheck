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
      length: Int,
      limit: Int = Int.MaxValue,
      dialect: Dialect = Dialect.JavaScript(),
      maxNFASize: Int = Parameters.DefaultMaxNFASize
  ): Option[Double] =
    val ir = ReDoS.parse(source, "", dialect).pattern
    StepBound.count(ir, limit, length, maxNFASize = maxNFASize)

  test("StepBound.count"):
    assertEquals(count("^abc", 3), Some(3.0))
    assertEquals(count("^(?:a|a){3}$", 3), Some(14.0))
    assertEquals(count("^(?:a|a){24}$", 24), Some(Math.pow(2, 25) - 2))
    // The branches of the different characters do not add up.
    assertEquals(count("^(?:a|b){24}$", 24), Some(48.0))
    // Nor do the states that no input reaches together: only `a` and `b` lead to `(?:c|bc)` twice in turn.
    assertEquals(count("^(?:[ab]|cb){24}$", 48).map(_ < 200), Some(true))
    // On `aaaa`, the search and `a` read each character, and `b` reads the ones after the first.
    assertEquals(count("ab", 4), Some(11.0))
    // Each of the `2^3` paths reads every `b`, and `c` reads them too.
    assertEquals(count("^(?:a|a){3}b*c$", 13).map(_ >= 14 + 2 * 8 * 10), Some(true))
    // The steps up to the limit are enough to tell.
    assert(count("^(?:a|a){24}$", 24, limit = 1000).exists(steps => 1000 <= steps && steps < 3000))
    // Each path that tries a look-behind takes its steps.
    assertEquals(count("^(?<=a)b", 1), Some(2.0))
    assertEquals(count("^(?:a|a){3}(?<=b{2}(?:a|a))$", 3), Some(14.0 + 8 * 6))
    assertEquals(count("^(?<=a*)b", 1), Some(Double.PositiveInfinity))
    assertEquals(count("^(?<=a{1,3})b", 1, dialect = Dialect.Java()), Some(10.0))
    // The bound does not tell these.
    assertEquals(count("^(?<=a+)b", 1, dialect = Dialect.Java()), None)
    assertEquals(count("^(?*a+)b+$", 2, dialect = Dialect.PCRE()), None)
    assertEquals(count("^(?:){24}(?:|){24}$", 1), None)
    assertEquals(count("^(?:a|b)cdef", 5, maxNFASize = 3), None)
    assertEquals(count("^(?:a*b*){3}c{1000}", 1006, limit = 100), None)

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
      "(?:a|ab){2}c",
      "^(?:a|a){2}b*c$",
      "^(?:a|ab)(?:b*c)*$",
      "(?:a|a){2}b",
      "^(?:a|a){3}(?<=(?:a|a)a)$",
      "^(?:a|b(?<=ab))*c$",
      "^a*(?<!b{2}(?:a|a|a))b",
      "(?:a|ab)+(?<=(?<=a)b)c",
      "(?=a*(?<=a{2}))(?:a|b)*c"
    )
    def inputs(size: Int): Iterator[String] =
      if size == 0 then Iterator("") else inputs(size - 1).flatMap(s => "abc".iterator.map(s + _))
    for source <- sources do
      val ir = ReDoS.parse(source, "", Dialect.JavaScript()).pattern
      val program = FuzzProgram.from(ir).program
      val length = if ir.isStepBounded then ir.width.toInt else 6
      val bound = count(source, length).get
      val opts = Interpreter.Options(limit = Int.MaxValue, accelerationHitRatio = 0)
      for input <- (0 to 6).iterator.flatMap(inputs) do
        val steps = Interpreter.run(program, ir.unitMode.decode(input), opts).steps
        assert(steps <= bound, s"$source on $input: $steps > $bound")

  test("StepBound.count: the steps of the VM on long strings are not beyond the bound"):
    def check(source: String, matched: String): Unit =
      val input = matched + "!"
      val ir = ReDoS.parse(source, "", Dialect.JavaScript()).pattern
      val opts = Interpreter.Options(limit = Int.MaxValue, accelerationHitRatio = 0)
      val steps = Interpreter.run(FuzzProgram.from(ir).program, ir.unitMode.decode(input), opts).steps
      val bound = count(source, input.length).get
      assert(steps <= bound && bound <= steps * 2 + 100, s"$source on $input: $steps, $bound")
    // The branches at the end are tried on every second or sixth character only.
    for size <- Seq(99, 100, 101, 102) do
      check("^x(?:a|a){3}(?:bb)*(?:b|b|b|b)$", "xaaa" + "b" * size)
      check("^(?:(?:bb)*|(?:bbb)*)(?:b|b|b|b)c$", "b" * size)
      check("^(?:a|a){3}b*c$", "aaa" + "b" * size)

  test("StepBound.maxStepsOf"):
    def maxStepsOf(source: String): Double = StepBound.maxStepsOf(ReDoS.parse(source, "", Dialect.JavaScript()).pattern)
    assert(maxStepsOf("^(?:a|a){10}$") < 10_000)
    assert(maxStepsOf("^a{0,500}a{0,500}a{0,500}$") < Parameters.DefaultAttackLimit)
    assert(maxStepsOf("^a{0,1200}a{0,1200}a{0,1200}$") >= Parameters.DefaultAttackLimit)
    // The steps grow with the string.
    assertEquals(maxStepsOf("^a*a{0,5}a{0,5}$"), Double.PositiveInfinity)
    assertEquals(maxStepsOf("a{0,5}a{0,5}a{0,5}$"), Double.PositiveInfinity)

  test("StepBound.reaches"):
    def reaches(source: String): Boolean =
      StepBound.reaches(
        ReDoS.parse(source, "", Dialect.JavaScript()).pattern,
        attackLimit = Parameters.DefaultAttackLimit,
        exponentialAttackLimit = Parameters.DefaultExponentialAttackLimit,
        maxGeneStringSize = Parameters.DefaultMaxGeneStringSize,
        maxNFASize = Parameters.DefaultMaxNFASize,
        maxRepeatCount = Parameters.DefaultMaxRepeatCount
      )
    assert(!reaches("^(?:a|a){24}$"))
    assert(reaches("^(?:a|a){21}b{25}$"))
    assert(!reaches("^(?:a|b){24}c*$"))
    // The match succeeds before the repetition of any character at the end.
    assert(!reaches("^(?:a|a){10}[^]*$"))
    // The steps grow with the string, on which the repetitions without a count iterate many times.
    assert(reaches("^(?:a|a){21}(?:b|c|e){3}b*z$"))
    assert(reaches("^(?:a|a){21}b*z$"))
    assert(!reaches("^(?:a|a){10}b*z$"))
    assert(reaches("^x(?:a|a){14}(?:bb)*(?:b|b|b|b)$"))
    // The approximated repetitions make the steps cubic, but they are linear.
    assert(!reaches("^(?:a|b){20}(?:a{30}|c)b{30}a{30}b*$"))
    // The look-behind is tried once on each path, or on each `b`.
    assert(reaches("^(?:a|a){21}(?<=a)b*z$"))
    assert(!reaches("^(?:a|a){13}(?<=a)b*z$"))
    assert(reaches("^(?:a|a){13}(?:b(?<=b))*z$"))
    assert(reaches("^(?:a|a){13}(?<=a*)b*z$"))
    assert(!reaches("^(?<=a)b"))
