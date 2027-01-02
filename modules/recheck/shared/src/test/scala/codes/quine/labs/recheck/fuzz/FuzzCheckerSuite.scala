package codes.quine.labs.recheck
package fuzz

import scala.collection.mutable
import scala.concurrent.duration.*
import scala.util.Random

import codes.quine.labs.recheck.automaton.Complexity
import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.diagnostics.AttackComplexity
import codes.quine.labs.recheck.parameters.Parameters
import codes.quine.labs.resyntax.charset.UChar
import codes.quine.labs.resyntax.dialect.Dialect
import codes.quine.labs.resyntax.ir.IRPattern

class FuzzCheckerSuite extends munit.FunSuite with FuzzHelper:

  override val munitTimeout: Duration = 120.seconds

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
      maxBoostRounds = params.maxBoostRounds,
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
      upperBound: Option[Seq[Complexity.Vulnerable[UChar]]] = None,
      maxAttackCandidates: Int = Parameters.DefaultMaxAttackCandidates
  )(using ctx: Context): FuzzChecker =
    import Parameters.*
    val runner = runnerOf(ir)
    val measurer = measurerOf(ir, runner)
    val attackBound = AttackBound.of(upperBound, DefaultMaxDegree)
    new FuzzChecker(
      runner,
      measurer,
      seederOf(ir, runner, upperBound),
      new Mutator(random0, runner.fuzz, alphabetRepresentative = DefaultAlphabetRepresentative),
      boosterOf(measurer, runner.fuzz, attackBound),
      attackerOf(ir, runner = Some(runner), attackBound = attackBound),
      attackBound,
      crossoverSize = DefaultCrossoverSize,
      incubationLimit = DefaultIncubationLimit,
      incubationTimeout = Duration.Inf,
      maxAttackCandidates = maxAttackCandidates,
      maxDegree = DefaultMaxDegree,
      maxGeneStringSize = DefaultMaxGeneStringSize,
      maxGenerationSize = DefaultMaxGenerationSize,
      maxIteration = DefaultMaxIteration,
      mutationSize = DefaultMutationSize
    )

  test("FuzzChecker#init: the seeds of the analyses run after the steepest attacks from the upper bound"):
    val ir = parse("^a*a*$")
    val quadratic = Some(Seq(Complexity.Polynomial(2, witness)))
    val exponential = Some(Seq(Complexity.Exponential(witness)))
    // Tests whether the population has a seed of the analyses, which the witnesses do not have.
    def hasAnalysisSeed(seeder: Seeder, pop: Population): Boolean =
      seeder.analysisSeed(seeder.witnessSeed()).exists(str => pop.traces.exists(_.str == str))

    val seeder = seederOf(ir, runnerOf(ir), quadratic)
    val (results, pop) = checkerOf(ir, quadratic).init()
    assertEquals(results.next().complexity, AttackComplexity.Polynomial(2, true))
    assertEquals(pop.traces.map(_.str).toSet, seeder.witnessSeed().toSet)
    // They run when the attacks run out.
    results.toSeq
    assert(hasAnalysisSeed(seeder, pop))
    // A candidate below the steepest growth of an exponential upper bound waits for them.
    val (waitingResults, waitingPop) = checkerOf(ir, exponential).init()
    assertEquals(waitingResults.next().complexity, AttackComplexity.Polynomial(2, true))
    assert(hasAnalysisSeed(seederOf(ir, runnerOf(ir), exponential), waitingPop))

  test("FuzzChecker#init: the seeds of other suffixes"):
    val ir = parse("^(?:a|a)*(?!.*xyz)")
    // The match of the witness succeeds unless `xyz` follows, which makes the look-ahead fail.
    assertEquals(checkerOf(ir, upperBoundOf(ir)).init()._1.next().complexity, AttackComplexity.Exponential(true))

  test("FuzzChecker#init: no seeds of the analyses for a full population"):
    val messages = mutable.Buffer.empty[String]
    given ctx: Context = Context(logger = Some(messages += _))
    val ir = parse("^a*a*$")
    def seedsOn(maxAttackCandidates: Int): Boolean =
      messages.clear()
      val upperBound = Some(Seq(Complexity.Polynomial(2, witness)))
      checkerOf(ir, upperBound, maxAttackCandidates = maxAttackCandidates).init()._1.toSeq
      messages.contains("fuzz: seeding start")
    assert(!seedsOn(1))
    assert(seedsOn(100))

  test("FuzzChecker#attack: the steepest candidate first"):
    val ir = parse("^(?:b*b*$|(?:c|c)*$)")
    val results = checkerOf(ir).attack(Seq('b', 'c').flatMap(c => measuredCandidateOf(ir, repeatOf(c, 1))))
    assertEquals(results.next().complexity, AttackComplexity.Exponential(true))
    assertEquals(results.next().complexity, AttackComplexity.Polynomial(2, true))

  test("FuzzChecker#attack: the dropped candidate after the others"):
    val ir = parse("^(?:(?:a|a|a|a){8}(?:b|b|b|b){8}$|c*c*$)")
    val results = checkerOf(ir).attack(Seq('a', 'c').flatMap(c => measuredCandidateOf(ir, repeatOf(c, 1))))
    assertEquals(
      results.map(_.complexity).toSeq,
      Seq(AttackComplexity.Polynomial(2, true), AttackComplexity.Exponential(true))
    )

  test("FuzzChecker#attackDropped"):
    // The ways are `4^8` on `a` however many times it repeats, and `4^16` with `b` after it.
    val ir = parse("^(?:(?:a|a|a|a){8}(?:b|b|b|b){8}|(?:c|c|c|c){8}(?:d|d|d|d){8})$")
    def attackDropped(checker: FuzzChecker, str: FString): Option[AttackComplexity] =
      assertEquals(checker.ordered(measuredCandidateOf(ir, str).toSeq), Seq.empty)
      checker.attackDropped().map(_.complexity)

    val checker = checkerOf(ir)
    assertEquals(attackDropped(checker, repeatOf('a', 1)), Some(AttackComplexity.Exponential(true)))
    // Extending a candidate is tried once for the pattern.
    assertEquals(attackDropped(checker, repeatOf('c', 1)), None)
    assertEquals(attackDropped(checkerOf(ir), repeatOf('c', 1)), Some(AttackComplexity.Exponential(true)))
    // A string longer than the bounded width is not extended.
    val long = FString(1, repeatOf('a', 1).seq ++ IndexedSeq.fill(32)(FString.Wrap('!')))
    assertEquals(attackDropped(checkerOf(ir), long), None)
