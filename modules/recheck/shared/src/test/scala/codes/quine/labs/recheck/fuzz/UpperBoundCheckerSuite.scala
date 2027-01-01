package codes.quine.labs.recheck
package fuzz

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.diagnostics.AttackComplexity
import codes.quine.labs.recheck.parameters.Parameters
import codes.quine.labs.resyntax.charset.UChar
import codes.quine.labs.resyntax.dialect.Dialect
import codes.quine.labs.resyntax.ir.IRPattern

class UpperBoundCheckerSuite extends munit.FunSuite:

  /** A default context. */
  given ctx: Context = Context()

  test("UpperBoundChecker.check"):
    import Parameters.*
    def upperBoundOf(ir: IRPattern, maxInitialGenerationSize: Int) =
      UpperBoundChecker.check(
        ir,
        alphabetRepresentative = DefaultAlphabetRepresentative,
        attackLimit = DefaultAttackLimit,
        exponentialAttackLimit = DefaultExponentialAttackLimit,
        maxGeneStringSize = DefaultMaxGeneStringSize,
        maxInitialGenerationSize = maxInitialGenerationSize,
        maxNFASize = DefaultMaxNFASize,
        maxRepeatCount = DefaultMaxRepeatCount
      )

    def upperBound(source: String, dialect: Dialect = Dialect.JavaScript(), maxInitialGenerationSize: Int = 100) =
      upperBoundOf(ReDoS.parse(source, "", dialect).ir, maxInitialGenerationSize)

    // The bound replaces the back-reference with a copy of `a*`, so the worst is cubic.
    val cubic = upperBound("^(a*)a*\\1b").get
    assertEquals(cubic.head.toAttackComplexity, AttackComplexity.Polynomial(3, false))
    // The look-ahead DFA of the bound tells no failure, so the suffix is a character that the last state cannot read.
    assert(cubic.forall(_.witness.suffix.nonEmpty))
    // One comes even without an initial generation, which tells the complexity of the bound.
    assertEquals(upperBound("^(a+)\\1*$", maxInitialGenerationSize = 0).get.size, 1)
    // The loops that the longest chain does not go through have their chains too.
    val quadratic = upperBound("^a*b*[^\\n]*!").get
    assertEquals(quadratic.map(_.toAttackComplexity).distinct, Seq(AttackComplexity.Polynomial(2, false)))
    assertEquals(quadratic.flatMap(_.witness.pumps.map(_._2)).toSet, Set(Seq[UChar]('a'), Seq[UChar]('b')))
    // A linear bound has none.
    assertEquals(upperBound("^([a-z]+)=\\1$"), Some(Seq.empty))
    // A non-atomic look-around makes no bound.
    assertEquals(upperBound("^(?*a+)b+$", Dialect.PCRE()), None)
    // Nor do the `2^50` paths of `(a?){50}`, whose repetition stays.
    assertEquals(upperBound("^(a?){50}a{50}$"), None)
    // The repetition in a look-behind stays too, but it has the only path.
    assertEquals(upperBound("^a*(?<=a{30})b"), Some(Seq.empty))
    // A linear bound would hide the `3^20` paths too, but the other bounds stay.
    assertEquals(upperBound("^(?:a|a|a){20}b*$"), None)
    // The steps are `2^22 - 2` and `2^21 * 25`, where the bound approximates `b{25}` by `b+`.
    assertEquals(upperBound("^(?:a|a){21}b{25}$"), None)
    assertEquals(upperBound("^(?:a|a){20}b{25}$"), Some(Seq.empty))
    assertEquals(
      upperBound("^(?:a|a|a){20}b*b*$").get.head.toAttackComplexity,
      AttackComplexity.Polynomial(2, false)
    )
    // The repetition of any character at the end matches any rest, so it does not make the bound quadratic.
    val tail = ReDoS.parse("^.*?(?:ab).*$", "s", Dialect.JavaScript()).ir
    assertEquals(upperBoundOf(tail, 100), Some(Seq.empty))

  test("UpperBoundChecker.isLinearBeyondCounts"):
    import Parameters.*
    def isLinearBeyondCounts(source: String, boundedWidthRatio: Double = DefaultBoundedWidthRatio): Boolean =
      val ir = ReDoS.parse(source, "", Dialect.JavaScript()).ir
      val bound = UpperBoundChecker.check(
        ir,
        alphabetRepresentative = DefaultAlphabetRepresentative,
        attackLimit = DefaultAttackLimit,
        exponentialAttackLimit = DefaultExponentialAttackLimit,
        maxGeneStringSize = DefaultMaxGeneStringSize,
        maxInitialGenerationSize = 100,
        maxNFASize = DefaultMaxNFASize,
        maxRepeatCount = DefaultMaxRepeatCount
      )
      UpperBoundChecker.isLinearBeyondCounts(
        ir,
        bound,
        attackLimit = DefaultAttackLimit,
        boundedWidthRatio = boundedWidthRatio,
        exponentialAttackLimit = DefaultExponentialAttackLimit,
        maxGeneStringSize = DefaultMaxGeneStringSize,
        maxNFASize = DefaultMaxNFASize,
        maxRepeatCount = DefaultMaxRepeatCount
      )

    // The steps grow quadratically only up to 100 characters after `=` (#1310).
    assert(isLinearBeyondCounts("^.*?=[^&]{100}!"))
    // The steps on so many characters reach the limit.
    assert(!isLinearBeyondCounts("^.*?=[^&]{30000}!"))
    assert(!isLinearBeyondCounts("^.*?=[^&]{100}!", boundedWidthRatio = 1000))
    // So do the steps of the counts, whatever the degree is.
    assert(!isLinearBeyondCounts("^(?:a|a){18}b{0,24}b{0,25}$"))
    assert(isLinearBeyondCounts("^(?:a|a){10}b{0,24}b{0,25}$"))
    // The repetitions iterating once are many, whose counts add up to 25.
    assert(isLinearBeyondCounts("^(?:a{25}|" + (1 to 24).map(i => s"b{$i}c").mkString("|") + "|.*?=[^&]{100}!)"))
    // The repetition is not the only loop reading the characters again.
    assert(!isLinearBeyondCounts("^.*?=[^&]{100}[^&]*!"))
    assert(!isLinearBeyondCounts("^.*?=[^&]*!"))
    // The first repetition enters `a{2,100}` again and again, so both read `aab` repeated to any length.
    assert(!isLinearBeyondCounts("^(?:a{2,100}b)*(?:aab)*$"))
    // The steps of an exponential bound may reach the limit on a few characters.
    assert(!isLinearBeyondCounts("^(?:a|a){40}$"))
    assert(!isLinearBeyondCounts("^(a?){50}a{50}$"))
