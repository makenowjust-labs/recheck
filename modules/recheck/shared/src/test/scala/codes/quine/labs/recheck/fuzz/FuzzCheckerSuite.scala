package codes.quine.labs.recheck
package fuzz

import scala.collection.mutable
import scala.concurrent.duration.*
import scala.util.Random

import codes.quine.labs.recheck.automaton.Complexity
import codes.quine.labs.recheck.automaton.Witness
import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.diagnostics.AttackComplexity
import codes.quine.labs.recheck.diagnostics.AttackPattern
import codes.quine.labs.recheck.diagnostics.Hotspot
import codes.quine.labs.recheck.diagnostics.RuntimeAttack
import codes.quine.labs.recheck.diagnostics.RuntimeAttackResult
import codes.quine.labs.recheck.fuzz.Attacker.Candidate
import codes.quine.labs.recheck.fuzz.Attacker.Measurement
import codes.quine.labs.recheck.fuzz.FuzzChecker.Trace
import codes.quine.labs.recheck.parameters.Parameters
import codes.quine.labs.recheck.verification.RuntimeAttacker
import codes.quine.labs.recheck.verification.RuntimeAttackerHelper
import codes.quine.labs.resyntax.charset.UChar
import codes.quine.labs.resyntax.charset.UString
import codes.quine.labs.resyntax.dialect.Dialect
import codes.quine.labs.resyntax.ir.IRPattern

class FuzzCheckerSuite extends munit.FunSuite with RuntimeAttackerHelper:

  override val munitTimeout: Duration = 120.seconds

  /** A default context. */
  given ctx: Context = Context()

  /** A fixed seed random instance for deterministic test. */
  def random0: Random = new Random(0)

  /** Runs the fuzz checker on the pattern with the parameters, and tests whether it finds an attack. */
  def checkWith(source: String, flags: String, params: Parameters, dialect: Dialect = Dialect.JavaScript()): Boolean =
    val ir = ReDoS.parse(source, flags, dialect).ir
    val (results, _, _) = FuzzChecker.check(
      ir,
      FuzzProgram.from(ir),
      random0,
      runtimeAttackerOf(ir, maxRuntimeAttackStringSize = params.maxRuntimeAttackStringSize),
      Seq.empty,
      accelerationHitRatio = params.accelerationHitRatio,
      accelerationMode = params.accelerationMode,
      alphabetRepresentative = params.alphabetRepresentative,
      attackLimit = params.attackLimit,
      attackTimeout = params.attackTimeout,
      boundedWidthRatio = params.boundedWidthRatio,
      crossoverSize = params.crossoverSize,
      dynamicSeedingLimit = params.dynamicSeedingLimit,
      dynamicSeedingTimeout = params.dynamicSeedingTimeout,
      exponentialAttackLimit = params.exponentialAttackLimit,
      incubationLimit = params.incubationLimit,
      incubationTimeout = params.incubationTimeout,
      maxAttackCandidates = params.maxAttackCandidates,
      maxAttackStringSize = params.maxAttackStringSize,
      maxBoostIteration = params.maxBoostIteration,
      maxDegree = params.maxDegree,
      maxExtensionVMIteration = params.maxExtensionVMIteration,
      maxExtraDegree = params.maxExtraDegree,
      maxGeneStringSize = params.maxGeneStringSize,
      maxGenerationSize = params.maxGenerationSize,
      maxIncubationBoundedWidth = params.maxIncubationBoundedWidth,
      maxInitialGenerationSize = params.maxInitialGenerationSize,
      maxIteration = params.maxIteration,
      maxNFASize = params.maxNFASize,
      maxRepeatCount = params.maxRepeatCount,
      maxSimpleRepeatCount = params.maxSimpleRepeatCount,
      mutationSize = params.mutationSize
    )
    results.nextOption().isDefined

  /** Tests whether the pattern is vulnerable. */
  def check(
      source: String,
      flags: String,
      quick: Boolean = false,
      maxIteration: Int = Parameters.DefaultMaxIteration,
      attackTimeout: Duration = Parameters.DefaultAttackTimeout
  ): Boolean =
    val params = Parameters(
      maxGeneStringSize = if quick then 400 else 4000,
      maxAttackStringSize = if quick then 400 else Parameters.DefaultMaxAttackStringSize,
      dynamicSeedingLimit = if quick then 1_00 else 1_000,
      incubationLimit = if quick then 1_000 else 10_000,
      attackLimit = if quick then 10_000 else Parameters.DefaultAttackLimit,
      exponentialAttackLimit = if quick then 10_000 else Parameters.DefaultExponentialAttackLimit,
      attackTimeout = attackTimeout,
      maxIteration = maxIteration
    )
    checkWith(source, flags, params)

  test("FuzzChecker.check: constant"):
    assert(!check("^foo$", ""))
    assert(!check("^(foo|bar)$", ""))
    assert(!check("^(fiz{2}|buz{2){1,2}$", ""))

  test("FuzzChecker.check: linear"):
    assert(!check("(a|a)*", ""))
    assert(!check("(a*)*", ""))
    assert(!check("^(a\\1)$", ""))

    // Linear, but with so many steps per character that its attack string runs over `attackTimeout` (#1865).
    // The exponential attack string is not measured first, so it needs a timeout a slow CI runner cannot exceed.
    assert(!check("(?:a{9}b|a{9}c|a{9}d|a{9}e|a{9}f|a{9}g)", "", maxIteration = 0, attackTimeout = 10.seconds))

    // The steps grow quadratically up to 30 characters, which stay below the attack limit of the quick check (#1310).
    assert(!check("[a-z0-9]{30,}", "", quick = true))

  test("FuzzChecker.check: polynomial"):
    assert(check("\\s*$", "", quick = true))
    assert(check("^a*aa*$", "", quick = true))
    assert(check("^((?:a|b)*)\\1$", "", quick = true))

  test("FuzzChecker.check: exponential"):
    assert(check("^(a|a)*$", "", quick = true))
    assert(check("^(a*)*$", "", quick = true))
    assert(check("^(a|b|ab)*$", "", quick = true))
    assert(check("^(a|B|Ab)*$", "i", quick = true))
    assert(check("^(aa|b|aab)*$", "", quick = true))

    assert(check("^(a?){50}a{50}$", "", quick = true))

    // The checker can find an attack string on seeding phase.
    val seeding = Parameters(dynamicSeedingLimit = 10000, incubationLimit = 10000, exponentialAttackLimit = 10000)
    assert(checkWith("^(a?){50}a{50}$", "", seeding))

    // The checker cannot find too small attack string
    val small = Parameters(
      incubationLimit = 100,
      attackLimit = 100,
      exponentialAttackLimit = 100,
      maxGeneStringSize = 5,
      maxAttackStringSize = 5
    )
    assert(!checkWith("^(a|a)*$", "", small))

  test("FuzzChecker.check: exponential up to the count"):
    // The steps are `2^25 - 2` and `2^26 - 2`, between which the limit is.
    assert(!check("^(?:a|a){24}$", ""))
    assert(check("^(?:a|a){25}$", ""))
    assert(check("^(?:a|a|a){20}$", ""))

  test("FuzzChecker.check: separate counts"):
    assert(check("^(?:a|a){21}b{25}$", ""))
    assert(!check("^(?:a|a){20}b{20}$", ""))

  test("FuzzChecker.check: no growth of the seeds beyond the count"):
    // The steps reach the limit only on a string without repetitions, extended from a seed.
    val source = "^(::)?(((\\d{1,3}\\.){3}(\\d{1,3}){1})?([0-9a-f]){0,4}:{0,2}){1,8}(::)?$"
    assert(checkWith(source, "", Parameters(maxIteration = 0), Dialect.Python()))

  test("FuzzChecker.check: exponential up to the count under a quadratic bound"):
    assert(check("^(?:a|a|a){16}$|^b{25}b{25}$", ""))
    assert(check("^(?:a|a){21}b{25}$|^c{25}c{25}$", ""))
    assert(check("^" + "(?:a|a)" * 9 + "b{0,500}b{0,500}$", ""))
    // The steps are about `500^3`, which grow polynomially and cannot reach the limit of that growth.
    assert(!check("^a{0,500}a{0,500}a{0,500}$", ""))

  test("FuzzChecker.check: many steps on each character"):
    // The steps on each character after the counts are many, though they grow linearly.
    assert(check("^(?:a|a){21}(?:b|c|e){3}b*z$", ""))
    // The match succeeds on every second character.
    assert(check("^x(?:a|a){14}(?:bb)*(?:b|b|b|b)$", ""))

  test("FuzzChecker.check: exponential up to the count within the sizes"):
    // The attack string of 43 characters has no repetitions to shorten.
    assert(!checkWith("^(?:a|a){21}b{25}$", "", Parameters(maxRuntimeAttackStringSize = 42)))
    // The steps cannot reach the limit on the strings within `maxAttackStringSize`.
    assert(!checkWith("^(?:a|a){21}b{25}$", "", Parameters(maxAttackStringSize = 20)))
    assert(!checkWith("^(?:a|a|a){16}$", "", Parameters(maxAttackStringSize = 10)))

  /** Builds a checker of the pattern with the default parameters, except the given ones. */
  def checkerOf(
      ir: IRPattern,
      maxGenerationSize: Int = Parameters.DefaultMaxGenerationSize,
      execute: AttackPattern => Option[RuntimeAttack] = _ => None,
      upperBound: Option[Seq[Complexity.Vulnerable[UChar]]] = None
  ): FuzzChecker =
    import Parameters.*
    val fuzz = FuzzProgram.from(ir)
    val attacker = new Attacker(
      ir,
      fuzz,
      runtimeAttackerOf(ir, execute),
      upperBound,
      accelerationHitRatio = DefaultAccelerationHitRatio,
      accelerationMode = DefaultAccelerationMode,
      alphabetRepresentative = DefaultAlphabetRepresentative,
      attackLimit = DefaultAttackLimit,
      attackTimeout = DefaultAttackTimeout,
      boundedWidthRatio = DefaultBoundedWidthRatio,
      exponentialAttackLimit = DefaultExponentialAttackLimit,
      incubationLimit = DefaultIncubationLimit,
      incubationTimeout = DefaultIncubationTimeout,
      maxAttackStringSize = DefaultMaxAttackStringSize,
      maxBoostIteration = DefaultMaxBoostIteration,
      maxDegree = DefaultMaxDegree,
      maxExtensionVMIteration = DefaultMaxExtensionVMIteration,
      maxExtraDegree = DefaultMaxExtraDegree,
      maxGeneStringSize = DefaultMaxGeneStringSize,
      maxIncubationBoundedWidth = DefaultMaxIncubationBoundedWidth
    )
    new FuzzChecker(
      ir,
      fuzz,
      random0,
      upperBound,
      attacker,
      accelerationHitRatio = DefaultAccelerationHitRatio,
      accelerationMode = DefaultAccelerationMode,
      alphabetRepresentative = DefaultAlphabetRepresentative,
      crossoverSize = DefaultCrossoverSize,
      dynamicSeedingLimit = DefaultDynamicSeedingLimit,
      dynamicSeedingTimeout = DefaultDynamicSeedingTimeout,
      incubationLimit = DefaultIncubationLimit,
      incubationTimeout = DefaultIncubationTimeout,
      maxAttackCandidates = DefaultMaxAttackCandidates,
      maxDegree = DefaultMaxDegree,
      maxGeneStringSize = DefaultMaxGeneStringSize,
      maxGenerationSize = maxGenerationSize,
      maxInitialGenerationSize = DefaultMaxInitialGenerationSize,
      maxIteration = DefaultMaxIteration,
      maxNFASize = DefaultMaxNFASize,
      maxSimpleRepeatCount = DefaultMaxSimpleRepeatCount,
      mutationSize = DefaultMutationSize
    )

  test("FuzzChecker.upperBound"):
    import Parameters.*
    def upperBoundOf(ir: IRPattern, maxInitialGenerationSize: Int) =
      FuzzChecker.upperBound(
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

  test("FuzzChecker.isLinearBeyondCounts"):
    import Parameters.*
    def isLinearBeyondCounts(source: String, boundedWidthRatio: Double = DefaultBoundedWidthRatio): Boolean =
      val ir = ReDoS.parse(source, "", Dialect.JavaScript()).ir
      val bound = FuzzChecker.upperBound(
        ir,
        alphabetRepresentative = DefaultAlphabetRepresentative,
        attackLimit = DefaultAttackLimit,
        exponentialAttackLimit = DefaultExponentialAttackLimit,
        maxGeneStringSize = DefaultMaxGeneStringSize,
        maxInitialGenerationSize = 100,
        maxNFASize = DefaultMaxNFASize,
        maxRepeatCount = DefaultMaxRepeatCount
      )
      FuzzChecker.isLinearBeyondCounts(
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

  /** A witness of `^a*$` for the upper bounds in the tests. */
  val witness: Witness[UChar] = Witness(Seq((Seq.empty, Seq('a'))), Seq('!'))

  test("FuzzChecker#seederSeed"):
    val ir = ReDoS.parse("^a*$", "", Dialect.JavaScript()).ir
    val checker = checkerOf(ir, upperBound = Some(Seq(Complexity.Polynomial(3, witness))))
    val witnessSeed = checker.witnessSeed()
    assert(witnessSeed.nonEmpty)
    // The seeds are the ones without the upper bound, except the seeds of the witnesses.
    val seederSeed = checkerOf(ir).seederSeed(Seq.empty)
    assert(seederSeed.nonEmpty)
    assertEquals(checker.seederSeed(witnessSeed).toSet, seederSeed.toSet -- witnessSeed)
    assertEquals(checker.seederSeed(seederSeed).toSet, Set.empty)

  test("FuzzChecker#init: the static and dynamic seeders run after the steepest attacks from the upper bound"):
    val ir = ReDoS.parse("^a*a*$", "", Dialect.JavaScript()).ir
    val checker = checkerOf(ir, upperBound = Some(Seq(Complexity.Polynomial(2, witness))))
    val (results, pop) = checker.init()
    assertEquals(results.next().complexity, AttackComplexity.Polynomial(2, true))
    val witnessSeed = checker.witnessSeed()
    assertEquals(pop.set.map(_.str).toSet, witnessSeed.toSet)
    // The seeds of the seeders run when the attacks run out.
    results.toSeq
    assert(checker.seederSeed(witnessSeed).exists(str => pop.set.exists(_.str == str)))
    // A candidate below the steepest growth of an exponential upper bound waits for the seeds of the seeders.
    val waiting = checkerOf(ir, upperBound = Some(Seq(Complexity.Exponential(witness))))
    val (waitingResults, waitingPop) = waiting.init()
    assertEquals(waitingResults.next().complexity, AttackComplexity.Polynomial(2, true))
    assert(waiting.seederSeed(waiting.witnessSeed()).exists(str => waitingPop.set.exists(_.str == str)))

  test("FuzzChecker#init: the seeds of other suffixes"):
    import Parameters.*
    val ir = ReDoS.parse("^(?:a|a)*(?!.*xyz)", "", Dialect.JavaScript()).ir
    val bound = FuzzChecker.upperBound(
      ir,
      alphabetRepresentative = DefaultAlphabetRepresentative,
      attackLimit = DefaultAttackLimit,
      exponentialAttackLimit = DefaultExponentialAttackLimit,
      maxGeneStringSize = DefaultMaxGeneStringSize,
      maxInitialGenerationSize = 100,
      maxNFASize = DefaultMaxNFASize,
      maxRepeatCount = DefaultMaxRepeatCount
    )
    // The match of the witness succeeds unless `xyz` follows, which makes the look-ahead fail.
    assertEquals(checkerOf(ir, upperBound = bound).init()._1.next().complexity, AttackComplexity.Exponential(true))

  /** The degree of the polynomial growth, or `-1` for the exponential one. */
  def degreeOf(measurement: Measurement): Int = measurement.growth match
    case p: Growth.Polynomial => p.degree
    case Growth.Exponential   => -1

  /** The candidates after executing the strings. */
  def candidatesOf(checker: FuzzChecker, strs: FString*): Seq[Candidate] =
    val pop = new checker.Population(0, mutable.Set.empty, mutable.Set.empty)
    strs.foreach(pop.execute)
    pop.candidates.values.toSeq

  test("FuzzChecker#Population#execute: strings that some repeat count makes no string of the mode"):
    val ir = ReDoS.parse("^[\\uD800-\\uDBFF]*[\\uDC00-\\uDFFF]*$", "u", Dialect.JavaScript()).ir
    val (high, low) = (FString.Wrap(0xd800), FString.Wrap(0xdc00))
    // A high surrogate followed by a low surrogate is one code point in `UTF16CodePoint`, so the string is discarded.
    for seq <- Seq(
        IndexedSeq(high, low),
        IndexedSeq(high, FString.Repeat(0, 1), low),
        IndexedSeq(FString.Repeat(0, 2), low, high)
      )
    do
      val checker = checkerOf(ir)
      val pop = new checker.Population(0, mutable.Set.empty, mutable.Set.empty)
      pop.execute(FString(1, seq))
      assertEquals(checker.inputs.toSet, Set.empty, seq)
    val checker = checkerOf(ir)
    val pop = new checker.Population(0, mutable.Set.empty, mutable.Set.empty)
    pop.execute(FString(1, IndexedSeq(low, high)))
    assertEquals(checker.inputs.toSet, Set(UString(0xdc00, 0xd800)))

  test("FuzzChecker#Population#execute: candidates"):
    val ir = ReDoS.parse("^(?:a|a)*$", "", Dialect.JavaScript()).ir
    val checker = checkerOf(ir)
    val pop = new checker.Population(0, mutable.Set.empty, mutable.Set.empty)
    val max = Parameters.DefaultMaxAttackCandidates
    val strs = (1 to max + 1).map: k =>
      FString(30, IndexedSeq(FString.Repeat(0, 1), FString.Wrap('a'), FString.Wrap('a' + k)))
    // The same fingerprint is one candidate, and no string runs after `maxAttackCandidates` candidates.
    pop.execute(strs(0))
    pop.execute(strs(0).copy(n = 31))
    pop.execute(strs(0).copy(seq = FString.Repeat(2, 1) +: strs(0).seq.tail))
    strs.foreach(pop.execute)
    assertEquals(pop.candidates.values.map(_.str).toSeq, strs.take(max))
    assertEquals(checker.inputs.size, max + 2)

  test("FuzzChecker#Population#execute: the growth of the steps"):
    val seq = IndexedSeq(FString.Repeat(0, 1), FString.Wrap('a'), FString.Wrap('!'))
    // A string of a few steps is a candidate when its steps grow more than linearly.
    val quadratic = checkerOf(ReDoS.parse("^a*a*$", "", Dialect.JavaScript()).ir)
    assertEquals(
      candidatesOf(quadratic, FString(1, seq)).map(c => (c.str, degreeOf(c.measurement))),
      Seq((FString(1, seq), 2))
    )
    assertEquals(quadratic.inputs.toSet, Set(UString('a', '!')))
    val linear = checkerOf(ReDoS.parse("^a*$", "", Dialect.JavaScript()).ir)
    assertEquals(candidatesOf(linear, FString(1, seq), FString(1000, seq)), Seq.empty)
    // The growth is measured once for a sequence, even after the run of the input.
    val checker = checkerOf(ReDoS.parse("^a*a*$", "", Dialect.JavaScript()).ir)
    val candidates = candidatesOf(checker, FString(UString('a', '!')), FString(1, seq), FString(3, seq))
    assertEquals(candidates.map(_.str), Seq(FString(1, seq)))
    assertEquals(checker.attacker.measurements.keySet.toSet, Set(seq, FString.Repeat(0, 2) +: seq.tail))

  test("FuzzChecker#Population#execute: a string whose run stops without the growth on the first counts"):
    // The steps grow on the counts beyond the bounded width of the pattern only, which the first counts are not.
    val checker = checkerOf(ReDoS.parse("^(?:a{300}a*a*)?$", "", Dialect.JavaScript()).ir)
    val seq = IndexedSeq(FString.Repeat(0, 1), FString.Wrap('a'), FString.Wrap('!'))
    assertEquals(candidatesOf(checker, FString(1, seq)), Seq.empty)
    val candidates = candidatesOf(checker, FString(1000, seq))
    assertEquals(candidates.map(c => (c.str, degreeOf(c.measurement))), Seq((FString(1000, seq), 2)))

  test("FuzzChecker#Population#execute: a string reaching a new coverage item repeats as a whole"):
    val checker = checkerOf(ReDoS.parse("foo.+bar", "", Dialect.JavaScript()).ir)
    val pop = new checker.Population(0, mutable.Set.empty, mutable.Set.empty)
    val str = FString(UString('f', 'o', 'o', 'x', 'x'))
    val whole = FString.Repeat(0, 5) +: str.seq
    pop.execute(str)
    assertEquals(pop.candidates.values.map(_.str).toSeq, Seq(FString(1, whole)))
    // The string reaches no new coverage item.
    pop.execute(FString(UString('f', 'o', 'o', 'x', 'x', 'x')))
    assertEquals(checker.attacker.measurements.keySet.toSet, Set(whole))

  test("FuzzChecker#Population#execute: no candidate of a fingerprint whose attack failed"):
    val ir = ReDoS.parse("^(?:a|a)*$", "", Dialect.JavaScript()).ir
    val checker = checkerOf(ir)
    val pop = new checker.Population(0, mutable.Set.empty, mutable.Set.empty)
    val str = FString(30, IndexedSeq(FString.Repeat(0, 1), FString.Wrap('a'), FString.Wrap('!')))
    checker.attacker.failedFingerprints.add(str.fingerprint)
    pop.execute(str)
    assert(pop.candidates.isEmpty)

  test("FuzzChecker#Population#toGeneration: strings with an avoided attack rank last"):
    val ir = ReDoS.parse("^(a|a)*$", "", Dialect.JavaScript()).ir
    val finish = Some(RuntimeAttack("node v0", 1.second, RuntimeAttackResult.Finish(1.millis)))
    val attack = AttackPattern(Seq((UString(), UString('a'), 0)), UString(), 1)
    val checker = checkerOf(ir, 2, _ => finish)
    // The runtime refutes the exponential attack.
    assertEquals(
      checker.attacker.runtimeAttacker.attack(AttackComplexity.Exponential(true), attack, Hotspot.empty),
      RuntimeAttacker.Outcome.Refuted
    )
    val strs = Seq(1, 2, 3).map(n => FString(n, IndexedSeq(FString.Repeat(0, 1), FString.Wrap('a'))))
    val traces = strs.zip(Seq(3.0, 2.0, 1.0)).map((s, rate) => Trace(s, rate, 0, Set.empty))
    val pop = new checker.Population(0, mutable.Set.from(traces), mutable.Set.empty)
    checker.attacker.attacks(strs(0)) = List((AttackComplexity.Exponential(true), attack, Hotspot.empty))
    checker.attacker.attacks(strs(1)) = List((AttackComplexity.Polynomial(2, true), attack, Hotspot.empty))
    assertEquals(pop.toGeneration.traces.map(_.str), IndexedSeq(strs(1), strs(2)))
    // A string with an avoided attack remains when the generation has room.
    val all = new checker.Population(0, mutable.Set.from(traces.take(1)), mutable.Set.empty)
    assertEquals(all.toGeneration.traces.map(_.str), IndexedSeq(strs(0)))
