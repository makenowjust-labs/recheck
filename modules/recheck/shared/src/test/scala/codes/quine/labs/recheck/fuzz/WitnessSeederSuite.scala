package codes.quine.labs.recheck
package fuzz

import codes.quine.labs.recheck.automaton.Complexity
import codes.quine.labs.recheck.automaton.Witness
import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.fuzz.FString.Repeat
import codes.quine.labs.recheck.fuzz.FString.Wrap
import codes.quine.labs.recheck.parameters.AlphabetRepresentative
import codes.quine.labs.recheck.parameters.Parameters
import codes.quine.labs.resyntax.charset.UChar
import codes.quine.labs.resyntax.dialect.Dialect

class WitnessSeederSuite extends munit.FunSuite:

  /** A default context. */
  given ctx: Context = Context()

  /** Computes the seeds of the complexities for the pattern with the default parameters. */
  def seed(source: String, complexities: Seq[Complexity.Vulnerable[UChar]]): Seq[FString] =
    import Parameters.*
    val ir = ReDoS.parse(source, "", Dialect.JavaScript()).ir
    WitnessSeeder.seed(
      ir,
      FuzzProgram.from(ir),
      complexities,
      limit = DefaultIncubationLimit,
      timeout = DefaultIncubationTimeout,
      maxSize = DefaultMaxGeneStringSize,
      accelerationHitRatio = DefaultAccelerationHitRatio,
      accelerationMode = DefaultAccelerationMode,
      alphabetRepresentative = DefaultAlphabetRepresentative,
      maxDegree = DefaultMaxDegree,
      maxInitialGenerationSize = DefaultMaxInitialGenerationSize
    )

  /** Checks the upper bound of the pattern, which has some. */
  def upperBound(source: String): Seq[Complexity.Vulnerable[UChar]] =
    import Parameters.*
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
    bound.get

  test("WitnessSeeder.seed"):
    val witness = Witness[UChar](Seq((Seq.empty, Seq('a'))), Seq('!'))
    val quadratic = Complexity.Polynomial(2, witness)
    val cubic = Complexity.Polynomial(3, witness)
    def seeds(complexity: Complexity.Vulnerable[UChar]): Seq[FString] =
      WitnessSeeder.buildSeeds(
        complexity,
        Parameters.DefaultIncubationLimit,
        Parameters.DefaultMaxGeneStringSize,
        Parameters.DefaultMaxDegree
      )
    // The first seeds of the witnesses come before the others, without duplicates.
    assertEquals(
      seed("^a*$", Seq(cubic, quadratic, quadratic)),
      Seq(seeds(cubic).head, seeds(quadratic).head) ++ seeds(cubic).tail.filterNot(seeds(quadratic).contains)
    )
    assertEquals(seed("^a*$", Seq.empty), Seq.empty)
    // The seeds with other suffixes follow the ones of the witnesses.
    val suffixed = seed("^(?:a|a)*(?!.*xyz)", upperBound("^(?:a|a)*(?!.*xyz)"))
    assert(suffixed.exists(_.toUString.iterator.toSeq.endsWith("xyz".map(_.toInt))))

  test("WitnessSeeder.buildSeeds"):
    val witness = Witness[UChar](Seq((Seq('x'), Seq('a')), (Seq.empty, Seq('b', 'c', 'd'))), Seq('!'))
    val seq = Vector(Wrap('x'), Repeat(0, 1), Wrap('a'), Repeat(0, 3), Wrap('b'), Wrap('c'), Wrap('d'), Wrap('!'))
    val first = Vector(Wrap('x'), Repeat(0, 1), Wrap('a'))
    // The repeat count reaches the limit by the complexity, and then by each lower degree, for the whole witness and
    // then for the first pump only.
    assertEquals(
      WitnessSeeder.buildSeeds(Complexity.Polynomial(3, witness), 1000, 100, 4),
      Seq(FString(12, seq), FString(23, seq), FString(12, first), FString(23, first))
    )
    assertEquals(
      WitnessSeeder.buildSeeds(Complexity.Exponential(witness), 1000, 100, 3).take(3),
      Seq(FString(8, seq), FString(12, seq), FString(23, seq))
    )

  test("WitnessSeeder.separatedSeed"):
    val quadratic = Complexity.Polynomial(2, Witness[UChar](Seq((Seq('x'), Seq('a'))), Seq('!')))
    def parts(source: String, complexity: Complexity.Vulnerable[UChar] = quadratic): Seq[String] =
      val ir = ReDoS.parse(source, "", Dialect.JavaScript()).ir
      val seeds = WitnessSeeder.separatedSeed(
        ir,
        FuzzProgram.from(ir),
        Seq(complexity, complexity),
        limit = Parameters.DefaultIncubationLimit,
        maxSize = Parameters.DefaultMaxGeneStringSize,
        alphabetRepresentative = AlphabetRepresentative.Smallest
      )
      assert(seeds.forall(_.n > 1))
      seeds.map: seed =>
        // The suffix is a character.
        assertEquals(seed.seq.head, Repeat(0, seed.seq.size - 2))
        seed.seq.tail.collect { case Wrap(c) => c.toChar }.mkString
    assertEquals(parts("(?<=,)[a,]*b"), Seq("a,!"))
    assertEquals(parts("(?<![^,])[a,]*b"), Seq("a,!"))
    // The line terminators are the same to the pattern.
    assertEquals(parts("(?<!.)[a\\s]*b"), Seq("a\n!"))
    // The string before the next pump has a separator, which comes first.
    val cubic = Complexity.Polynomial(
      3,
      Witness[UChar](Seq((Seq('x'), Seq('a')), (Seq(',', ' '), Seq('c')), (Seq(' '), Seq('d'))), Seq('!'))
    )
    assertEquals(parts("(?<![^,])[a, ]*b", cubic), Seq("a, !", "a,!", "c,!", "d,!"))
    // Without a look-behind of a character, the witnesses tell all.
    assertEquals(parts("[a,]*b"), Seq.empty)
    assertEquals(parts("(?<!ab)[a,]*b"), Seq.empty)

  test("WitnessSeeder.suffixedSeed"):
    import Parameters.*
    def suffixedSeed(source: String): Seq[FString] =
      val fuzz = FuzzProgram.from(ReDoS.parse(source, "", Dialect.JavaScript()).ir)
      val seeds = upperBound(source).flatMap:
        WitnessSeeder.buildSeeds(_, DefaultIncubationLimit, DefaultMaxGeneStringSize, DefaultMaxDegree)
      WitnessSeeder.suffixedSeed(
        fuzz,
        seeds,
        limit = DefaultIncubationLimit,
        timeout = DefaultIncubationTimeout,
        accelerationHitRatio = DefaultAccelerationHitRatio,
        accelerationMode = DefaultAccelerationMode,
        maxInitialGenerationSize = DefaultMaxInitialGenerationSize
      )

    // The match of the witness succeeds unless `xyz` follows, which makes the look-ahead fail.
    val suffixed = suffixedSeed("^(?:a|a)*(?!.*xyz)")
    assert(clue(suffixed).nonEmpty)
    assert(suffixed.forall(_.toUString.iterator.toSeq.endsWith("xyz".map(_.toInt))))
    // A seed whose match fails has no other suffix.
    assertEquals(suffixedSeed("^(?:a|a)*$"), Seq.empty)
