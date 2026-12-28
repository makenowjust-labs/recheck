package codes.quine.labs.recheck
package fuzz

import scala.collection.mutable
import scala.concurrent.duration.Duration
import scala.util.Random

import codes.quine.labs.recheck.automaton.AutomatonChecker
import codes.quine.labs.recheck.automaton.Complexity
import codes.quine.labs.recheck.automaton.EpsNFABuilder
import codes.quine.labs.recheck.automaton.StepBound
import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.diagnostics.AttackComplexity
import codes.quine.labs.recheck.diagnostics.Diagnostics
import codes.quine.labs.recheck.diagnostics.Hotspot
import codes.quine.labs.recheck.diagnostics.UpperBound
import codes.quine.labs.recheck.exception.UnsupportedException
import codes.quine.labs.recheck.fuzz.Attacker.Candidate
import codes.quine.labs.recheck.fuzz.FuzzChecker.*
import codes.quine.labs.recheck.parameters.AccelerationMode
import codes.quine.labs.recheck.parameters.AlphabetRepresentative
import codes.quine.labs.recheck.parameters.Seeder
import codes.quine.labs.recheck.verification.RuntimeAttacker
import codes.quine.labs.recheck.vm.Interpreter
import codes.quine.labs.recheck.vm.Interpreter.CoverageItem
import codes.quine.labs.recheck.vm.Interpreter.Options
import codes.quine.labs.recheck.vm.Interpreter.Result
import codes.quine.labs.recheck.vm.Interpreter.Status
import codes.quine.labs.recheck.vm.Program
import codes.quine.labs.resyntax.charset.UChar
import codes.quine.labs.resyntax.charset.UString
import codes.quine.labs.resyntax.ir.IRPattern
import codes.quine.labs.resyntax.ir.alphabet.PatternAlphabet

/** ReDoS vulnerable RegExp checker based on fuzzing. */
object FuzzChecker:

  /** Checks whether RegExp is ReDoS vulnerable or not, and returns the diagnostics of the attacks it finds, the
    * complexity of the safety once they run out, and the upper bound, if any.
    *
    * It checks the upper bound first (see [[upperBound]]), and it fuzzes only if the bound is not linear, from the
    * witnesses of the bound and with no attack above it.
    *
    * `automatonAttacks` are the attacks that the automaton checker found, from the worst. If there is any, they are the
    * upper bound, and the bound is not checked.
    *
    * `runtimeAttacker` runs each attack, and the diagnostics are of the ones that it does not refute. Strings with a
    * refuted attack rank below the others in the next generation.
    */
  def check(
      pattern: IRPattern,
      fuzz: FuzzProgram,
      random: Random,
      runtimeAttacker: RuntimeAttacker,
      automatonAttacks: Seq[Complexity.Vulnerable[UChar]],
      // Parameters:
      accelerationHitRatio: Double,
      accelerationMode: AccelerationMode,
      alphabetRepresentative: AlphabetRepresentative,
      attackLimit: Int,
      attackTimeout: Duration,
      boundedWidthRatio: Double,
      crossoverSize: Int,
      exponentialAttackLimit: Int,
      incubationLimit: Int,
      incubationTimeout: Duration,
      maxAttackCandidates: Int,
      maxAttackStringSize: Int,
      maxBoostIteration: Int,
      maxDegree: Int,
      maxExtraDegree: Int,
      maxGeneStringSize: Int,
      maxGenerationSize: Int,
      maxIncubationBoundedWidth: Int,
      maxInitialGenerationSize: Int,
      maxIteration: Int,
      maxNFASize: Int,
      maxRepeatCount: Int,
      maxSimpleRepeatCount: Int,
      mutationSize: Int,
      seeder: Seeder,
      seedingLimit: Int,
      seedingTimeout: Duration
  )(using
      ctx: Context
  ): (Iterator[Diagnostics.Vulnerable], AttackComplexity.Safe, Option[UpperBound]) =
    ctx.interrupt:
      val bound =
        if automatonAttacks.nonEmpty then Some(automatonAttacks)
        else
          upperBound(
            pattern,
            alphabetRepresentative = alphabetRepresentative,
            attackLimit = attackLimit,
            exponentialAttackLimit = exponentialAttackLimit,
            maxInitialGenerationSize = maxInitialGenerationSize,
            maxNFASize = maxNFASize,
            maxRepeatCount = maxRepeatCount
          )
      // The first complexity is the worst.
      val reported = bound.map:
        _.headOption.fold(UpperBound(AttackComplexity.Linear, Hotspot.empty))(v =>
          UpperBound(v.toAttackComplexity, v.hotspot)
        )
      if bound.exists(_.isEmpty) then
        ctx.log("fuzz: linear upper bound")
        (Iterator.empty, AttackComplexity.Safe(false), reported)
      else if isBelowLimit(
          pattern,
          bound,
          attackLimit = attackLimit,
          exponentialAttackLimit = exponentialAttackLimit,
          incubationLimit = incubationLimit,
          maxNFASize = maxNFASize,
          maxRepeatCount = maxRepeatCount
        )
      then
        ctx.log("fuzz: too few steps to reach the attack limit")
        (Iterator.empty, AttackComplexity.Safe(true), reported)
      else if isLinearBeyondCounts(
          pattern,
          bound,
          attackLimit = attackLimit,
          boundedWidthRatio = boundedWidthRatio,
          exponentialAttackLimit = exponentialAttackLimit,
          maxNFASize = maxNFASize,
          maxRepeatCount = maxRepeatCount
        )
      then
        ctx.log("fuzz: linear upper bound beyond the counts")
        (Iterator.empty, AttackComplexity.Safe(true), reported)
      else
        lazy val attacker = new Attacker(
          pattern,
          fuzz,
          runtimeAttacker,
          bound,
          accelerationHitRatio = accelerationHitRatio,
          accelerationMode = accelerationMode,
          alphabetRepresentative = alphabetRepresentative,
          attackLimit = attackLimit,
          attackTimeout = attackTimeout,
          boundedWidthRatio = boundedWidthRatio,
          exponentialAttackLimit = exponentialAttackLimit,
          incubationLimit = incubationLimit,
          incubationTimeout = incubationTimeout,
          maxAttackStringSize = maxAttackStringSize,
          maxBoostIteration = maxBoostIteration,
          maxDegree = maxDegree,
          maxExtraDegree = maxExtraDegree,
          maxGeneStringSize = maxGeneStringSize,
          maxIncubationBoundedWidth = maxIncubationBoundedWidth
        )
        lazy val checker = new FuzzChecker(
          pattern,
          fuzz,
          random,
          bound,
          attacker,
          accelerationHitRatio = accelerationHitRatio,
          accelerationMode = accelerationMode,
          alphabetRepresentative = alphabetRepresentative,
          crossoverSize = crossoverSize,
          incubationLimit = incubationLimit,
          incubationTimeout = incubationTimeout,
          maxAttackCandidates = maxAttackCandidates,
          maxDegree = maxDegree,
          maxGeneStringSize = maxGeneStringSize,
          maxGenerationSize = maxGenerationSize,
          maxInitialGenerationSize = maxInitialGenerationSize,
          maxIteration = maxIteration,
          maxNFASize = maxNFASize,
          maxSimpleRepeatCount = maxSimpleRepeatCount,
          mutationSize = mutationSize,
          seeder = seeder,
          seedingLimit = seedingLimit,
          seedingTimeout = seedingTimeout
        )
        // The fuzzing starts on the first iteration, after the bound returns, so an error in it can report the bound.
        (Iterator(()).flatMap(_ => checker.check()), AttackComplexity.Safe(true), reported)

  /** Checks the upper bound of the complexity of the pattern by the automaton checker on its simplified automata (see
    * [[EpsNFABuilder.buildSimplified]] and [[IRPattern.approximateRepeats]]).
    *
    * It returns the vulnerable complexities of the bound from the worst, at most `maxInitialGenerationSize` but at
    * least one if any, which are empty if the bound is linear, or `None` if there is no bound.
    */
  private[fuzz] def upperBound(
      pattern: IRPattern,
      // Parameters:
      alphabetRepresentative: AlphabetRepresentative,
      attackLimit: Int,
      exponentialAttackLimit: Int,
      maxInitialGenerationSize: Int,
      maxNFASize: Int,
      maxRepeatCount: Int
  )(using ctx: Context): Option[Seq[Complexity.Vulnerable[UChar]]] =
    val tail = pattern.dropUniversalTail
    upperBoundOf(
      tail,
      tail.approximateRepeats(maxRepeatCount),
      maxInitialGenerationSize.max(1),
      alphabetRepresentative = alphabetRepresentative,
      attackLimit = attackLimit,
      exponentialAttackLimit = exponentialAttackLimit,
      maxNFASize = maxNFASize,
      maxRepeatCount = maxRepeatCount
    )

  /** Checks the upper bound of the complexity of the pattern on the strings longer than what its counts count, as
    * [[upperBound]] does, on the pattern whose repetitions of large counts iterate once (see
    * [[IRPattern.flattenRepeats]]), and returns the worst vulnerable complexity only.
    */
  private[fuzz] def upperBoundBeyondCounts(
      pattern: IRPattern,
      // Parameters:
      alphabetRepresentative: AlphabetRepresentative,
      attackLimit: Int,
      exponentialAttackLimit: Int,
      maxNFASize: Int,
      maxRepeatCount: Int
  )(using ctx: Context): Option[Seq[Complexity.Vulnerable[UChar]]] =
    val tail = pattern.dropUniversalTail
    upperBoundOf(
      tail,
      tail.flattenRepeats(maxRepeatCount),
      1,
      alphabetRepresentative = alphabetRepresentative,
      attackLimit = attackLimit,
      exponentialAttackLimit = exponentialAttackLimit,
      maxNFASize = maxNFASize,
      maxRepeatCount = maxRepeatCount
    )

  /** Checks whether the steps of the pattern are bounded on the strings of any length, and cannot reach the attack
    * limit, so that the pattern has no attack to find.
    *
    * The limit is `attackLimit` only if the steps of no string are measured to grow exponentially.
    */
  private[fuzz] def isBelowLimit(
      pattern: IRPattern,
      bound: Option[Seq[Complexity.Vulnerable[UChar]]],
      // Parameters:
      attackLimit: Int,
      exponentialAttackLimit: Int,
      incubationLimit: Int,
      maxNFASize: Int,
      maxRepeatCount: Int
  )(using ctx: Context): Boolean =
    def isPolynomial(bound: Option[Seq[Complexity.Vulnerable[UChar]]]): Boolean =
      bound.exists(_.forall(_.isInstanceOf[Complexity.Polynomial[?]]))

    // The bound keeps the counts of some repetitions, up to which the steps may grow exponentially (e.g.
    // `(?:a|a|a){16}`), so all of them are approximated here.
    def isPolynomialWithoutCounts: Boolean = isPolynomial:
      upperBoundOf(
        pattern,
        pattern.approximateRepeats(1),
        1,
        alphabetRepresentative = AlphabetRepresentative.Smallest,
        attackLimit = attackLimit,
        exponentialAttackLimit = exponentialAttackLimit,
        maxNFASize = maxNFASize,
        maxRepeatCount = maxRepeatCount
      )

    // A run with a large constant stops before the measurement tells the polynomial.
    def isMeasurable: Boolean = pattern.flattenRepeats(1).stepCount < incubationLimit

    pattern.isBounded && !pattern.startsAfterInputBegin && {
      val steps = pattern.stepCount
      steps < attackLimit.min(exponentialAttackLimit) ||
      steps < attackLimit && isPolynomial(bound) && isMeasurable && isPolynomialWithoutCounts
    }

  /** Checks whether the steps of the pattern grow linearly on the strings longer than what its counts count, and cannot
    * reach `attackLimit` on the shorter ones, so that the pattern has no attack to find.
    */
  private[fuzz] def isLinearBeyondCounts(
      pattern: IRPattern,
      bound: Option[Seq[Complexity.Vulnerable[UChar]]],
      // Parameters:
      attackLimit: Int,
      boundedWidthRatio: Double,
      exponentialAttackLimit: Int,
      maxNFASize: Int,
      maxRepeatCount: Int
  )(using ctx: Context): Boolean =
    val degree = bound
      .filter(_.forall(_.isInstanceOf[Complexity.Polynomial[?]]))
      .map(_.collect { case p: Complexity.Polynomial[?] => p.degree }.max)
    degree.exists: degree =>
      val width = boundedWidthRatio * Attacker.boundedWidthOf(pattern.node)
      val reaches = pattern.size * Math.pow(width, degree) >= attackLimit
      val tail = pattern.dropUniversalTail
      // Without a repetition to flatten, the bound beyond the counts is `bound`.
      // The characters of the witnesses do not matter to whether the bound is linear.
      !reaches && tail.flattenRepeats(maxRepeatCount) != tail.approximateRepeats(maxRepeatCount) &&
      upperBoundBeyondCounts(
        pattern,
        alphabetRepresentative = AlphabetRepresentative.Smallest,
        attackLimit = attackLimit,
        exponentialAttackLimit = exponentialAttackLimit,
        maxNFASize = maxNFASize,
        maxRepeatCount = maxRepeatCount
      ).exists(_.isEmpty)

  /** Checks the upper bound of the approximated pattern, and returns its vulnerable complexities from the worst, up to
    * `complexityCount`.
    *
    * `pattern` is the one before the approximation, which loses the counts of the repetitions.
    */
  private def upperBoundOf(
      pattern: IRPattern,
      approximated: IRPattern,
      complexityCount: Int,
      // Parameters:
      alphabetRepresentative: AlphabetRepresentative,
      attackLimit: Int,
      exponentialAttackLimit: Int,
      maxNFASize: Int,
      maxRepeatCount: Int
  )(using ctx: Context): Option[Seq[Complexity.Vulnerable[UChar]]] =
    val bound =
      try
        val simplified = EpsNFABuilder.buildSimplified(approximated, false, maxNFASize)
        Option.when(simplified.isUpperBound):
          val orderedNFA = simplified.epsNFA.restrictInputs(simplified.orderedNFA)
          // The look-ahead DFA of the upper bound has the single state.
          // The complexities are taken here, since the search for them may throw `UnsupportedException` too.
          AutomatonChecker
            .check(
              orderedNFA.mapAlphabet(alphabetRepresentative.of),
              true,
              maxDFASize = Int.MaxValue,
              maxNFASize = maxNFASize
            )
            .collect { case v: Complexity.Vulnerable[UChar] => v }
            .take(complexityCount)
            .toVector
      catch
        case _: UnsupportedException => None
    // A linear bound may hide a large constant (e.g. the `2^50` paths of `(a?){50}`).
    def reaches: Boolean = StepBound.reaches(
      pattern,
      attackLimit.min(exponentialAttackLimit),
      maxNFASize = maxNFASize,
      maxRepeatCount = maxRepeatCount
    )
    if bound.exists(_.isEmpty) && reaches then
      ctx.log("fuzz: no upper bound for too many steps")
      None
    else bound

  /** Trace is a summary of IR execution. */
  private[fuzz] final case class Trace(
      str: FString,
      rate: Double,
      steps: Int,
      coverage: Set[CoverageItem]
  )

  /** Generation is an immutable generation. */
  private[fuzz] final case class Generation(
      minRate: Double,
      traces: IndexedSeq[Trace],
      covered: Set[CoverageItem]
  )

/** FuzzChecker is a ReDoS vulnerable RegExp checker based on fuzzing. */
private[fuzz] final class FuzzChecker(
    val pattern: IRPattern,
    val fuzz: FuzzProgram,
    val random: Random,
    val upperBound: Option[Seq[Complexity.Vulnerable[UChar]]],
    val attacker: Attacker,
    // Parameters:
    val accelerationHitRatio: Double,
    val accelerationMode: AccelerationMode,
    val alphabetRepresentative: AlphabetRepresentative,
    val crossoverSize: Int,
    val incubationLimit: Int,
    val incubationTimeout: Duration,
    val maxAttackCandidates: Int,
    val maxDegree: Int,
    val maxGeneStringSize: Int,
    val maxGenerationSize: Int,
    val maxInitialGenerationSize: Int,
    val maxIteration: Int,
    val maxNFASize: Int,
    val maxSimpleRepeatCount: Int,
    val mutationSize: Int,
    val seeder: Seeder,
    val seedingLimit: Int,
    val seedingTimeout: Duration
)(using val ctx: Context):

  import ctx.*

  /** A set that holds strings once executed. */
  val inputs: mutable.Set[UString] = mutable.Set.empty

  /** An alias to `fuzz.program`. */
  def program: Program = fuzz.program

  /** An alias to `fuzz.alphabet`. */
  def alphabet: PatternAlphabet = fuzz.alphabet

  /** A sequence of `fuzz.parts` */
  val parts: Seq[UString] = fuzz.parts.toSeq

  /** Runs this fuzzer. */
  def check(): Iterator[Diagnostics.Vulnerable] = interrupt:
    log(s"fuzz: start (usesAcceleration: ${fuzz.usesAcceleration(accelerationMode)})")

    val (initResults, initPop) = init()
    var pop = initPop
    initResults ++ (1 to maxIteration).iterator.flatMap: i =>
      // `Population` is mutable and `Iterator` is lazy, so `pop.toGeneration` runs after the previous iteration.
      val (iterResults, iterPop) = iterate(i, pop.toGeneration)
      pop = iterPop
      iterResults

  /** Creates the initial generation from the seed set, where the seeds of the seeder run after the steepest attacks
    * from the seeds of the witnesses of the upper bound.
    */
  def init(): (Iterator[Diagnostics.Vulnerable], Population) = interrupt:
    val pop = new Population(0.0, mutable.Set.empty, mutable.Set.empty)
    val seed = witnessSeed()
    seed.foreach(pop.execute)
    val fingerprints = pop.candidates.keys.toSet
    val (steepest, others) = attacker.ordered(pop.candidates.values.toVector).partition(attacker.isSteepest)

    def seeded: Iterator[Diagnostics.Vulnerable] =
      seederSeed(seed).foreach(pop.execute)
      val candidates = pop.candidates.iterator.collect:
        case (fingerprint, candidate) if !fingerprints.contains(fingerprint) => candidate
      (others ++ attacker.ordered(candidates.toVector)).sortBy(-_.rank).iterator.flatMap(attacker.tryAttack)

    // No seed of the seeder grows steeper, and the seeder takes long, so it runs when the steepest attacks run out.
    (steepest.iterator.flatMap(attacker.tryAttack) ++ seeded, pop)

  /** Computes the seeds of the witnesses of the upper bound (see [[WitnessSeeder]]). */
  def witnessSeed(): Seq[FString] =
    WitnessSeeder.seed(
      fuzz,
      upperBound.toSeq.flatten,
      limit = incubationLimit,
      timeout = incubationTimeout,
      maxSize = maxGeneStringSize,
      accelerationHitRatio = accelerationHitRatio,
      accelerationMode = accelerationMode,
      maxDegree = maxDegree,
      maxInitialGenerationSize = maxInitialGenerationSize
    )

  /** Computes the seeds of the seeder, which fill the initial generation after the ones of the witnesses. */
  def seederSeed(witnessSeed: Seq[FString]): Seq[FString] = interrupt:
    log(s"fuzz: seeding start (seeder: $seeder)")
    val seederSeed: Set[FString] = seeder match
      case Seeder.Static =>
        val staticSeed =
          StaticSeeder.seed(
            pattern,
            limit = incubationLimit,
            maxSize = maxGeneStringSize,
            alphabetRepresentative = alphabetRepresentative,
            maxInitialGenerationSize = maxInitialGenerationSize,
            maxNFASize = maxNFASize,
            maxSimpleRepeatCount = maxSimpleRepeatCount
          )
        if staticSeed.size < maxInitialGenerationSize then
          val dynamicSeed = DynamicSeeder.seed(
            fuzz,
            limit = seedingLimit,
            timeout = seedingTimeout,
            accelerationHitRatio = accelerationHitRatio,
            accelerationMode = accelerationMode,
            alphabetRepresentative = alphabetRepresentative,
            maxInitialGenerationSize = maxInitialGenerationSize - staticSeed.size
          )
          staticSeed ++ dynamicSeed
        else staticSeed
      case Seeder.Dynamic =>
        DynamicSeeder.seed(
          fuzz,
          limit = seedingLimit,
          timeout = seedingTimeout,
          accelerationHitRatio = accelerationHitRatio,
          accelerationMode = accelerationMode,
          alphabetRepresentative = alphabetRepresentative,
          maxInitialGenerationSize = maxInitialGenerationSize
        )
    val seed = (seederSeed -- witnessSeed).take(maxInitialGenerationSize - witnessSeed.size).toSeq

    log(s"""|fuzz: seeding finish
            |  size: ${witnessSeed.size + seed.size}""".stripMargin)
    seed

  /** Iterates a generation. */
  def iterate(i: Int, gen: Generation): (Iterator[Diagnostics.Vulnerable], Population) = interrupt:
    val next = Population.from(gen)
    if gen.traces.isEmpty then return (Iterator.empty, next)

    log:
      val max = gen.traces.maxBy(_.rate)
      s"""|fuzz: iteration $i
          |  traces: ${gen.traces.size}
          |     max: ${max.str} (steps: ${max.steps}, rate: ${max.rate})""".stripMargin

    for _ <- 1 to crossoverSize do cross(gen, next)
    for _ <- 1 to mutationSize do mutate(gen, next)

    (attacker.attack(next.candidates.valuesIterator), next)

  /** Simulates a crossover. */
  def cross(gen: Generation, next: Population): Unit = interrupt:
    val i1 = random.between(0, gen.traces.size)
    val i2 = random.between(0, gen.traces.size)

    val t1 = gen.traces(i1).str
    val t2 = gen.traces(i2).str

    val pos1 = random.between(0, t1.size + 1)
    val pos2 = random.between(0, t2.size + 1)

    val (s1, s2) = FString.cross(t1, t2, pos1, pos2)
    next.execute(s1)
    next.execute(s2)

  /** Simulates a mutation. */
  def mutate(gen: Generation, next: Population): Unit = interrupt:
    val i = random.nextInt(mutators.size)
    mutators(i)(gen, next)

  /** Mutators list defined in this fuzzer. */
  val mutators: IndexedSeq[(Generation, Population) => Unit] = IndexedSeq(
    mutateRepeat,
    mutateInsert,
    mutateInsertPart,
    mutateUpdate,
    mutateCopy,
    mutateDelete
  )

  /** A mutator to update a base repeat number. */
  def mutateRepeat(gen: Generation, next: Population): Unit = interrupt:
    val i = random.between(0, gen.traces.size)
    val t = gen.traces(i).str
    if t.isConstant then return

    val s = random.between(0, 2) match
      case 0 =>
        val d = random.between(-10, 11)
        t.mapN(_ + d)
      case 1 =>
        val d = random.between(2, 8)
        t.mapN(_ * d)
    next.execute(s)

  /** A mutator to insert a character or a repeat specifier. */
  def mutateInsert(gen: Generation, next: Population): Unit = interrupt:
    val i = random.nextInt(gen.traces.size)
    val t = gen.traces(i).str

    val fc = random.between(0, 2) match
      case 0 =>
        val idx = random.between(0, alphabet.pairs.size)
        val c = alphabetRepresentative.of(alphabet.pairs(idx)._1)
        FString.Wrap(c)
      case 1 =>
        if t.isEmpty then return
        val m = random.between(0, 10)
        val size = random.between(0, t.size)
        FString.Repeat(m, size)

    val pos = random.between(0, t.size + 1)
    val s = t.insertAt(pos, fc)
    next.execute(s)

  /** A mutator to insert a part of the pattern (with/without a repeat specifier). */
  def mutateInsertPart(gen: Generation, next: Population): Unit = interrupt:
    // Falls back when there is no part in the pattern.
    if parts.isEmpty then return mutateInsert(gen, next)

    val i = random.nextInt(gen.traces.size)
    val t = gen.traces(i).str

    val idx = random.between(0, parts.size)
    val part = parts(idx).iterator.map(FString.Wrap(_)).toIndexedSeq
    val fcs = random.between(0, 2) match
      case 0 => part
      case 1 =>
        val m = random.between(0, 10)
        IndexedSeq(FString.Repeat(m, part.size)) ++ part

    val pos = random.between(0, t.size + 1)
    val s = t.insert(pos, fcs)
    next.execute(s)

  /** A mutator to update a character or a repeat specifier. */
  def mutateUpdate(gen: Generation, next: Population): Unit = interrupt:
    val i = random.nextInt(gen.traces.size)
    val t = gen.traces(i).str
    if t.isEmpty then return

    val pos = random.between(0, t.size)
    val fc = t(pos) match
      case FString.Wrap(_) =>
        val k = random.nextInt(alphabet.pairs.size)
        val c = alphabetRepresentative.of(alphabet.pairs(k)._1)
        FString.Wrap(c)
      case FString.Repeat(m0, size0) =>
        val m = random.between(0, 2) match
          case 0 =>
            val d = random.between(-10, 11)
            m0 + d
          case 1 => m0 * 2
        val size = random.between(0, 2) match
          case 0 => random.between(1, t.size - pos + 1)
          case 1 => size0 + random.between(-10, 11)
        FString.Repeat(m, size)

    val s = t.replaceAt(pos, fc)
    next.execute(s)

  /** A mutator to copy a part of characters of a string. */
  def mutateCopy(gen: Generation, next: Population): Unit = interrupt:
    val i = random.nextInt(gen.traces.size)
    val t = gen.traces(i).str
    if t.size < 2 then return

    val pos1 = random.between(0, t.size - 1)
    val size = random.between(1, t.size - pos1 + 1)
    val part = t.seq.slice(pos1, pos1 + size)

    val pos2 = random.between(0, t.size + 1)
    val s = t.insert(pos2, part)
    next.execute(s)

  /** A mutator to delete a part of characters of a string. */
  def mutateDelete(gen: Generation, next: Population): Unit = interrupt:
    val i = random.nextInt(gen.traces.size)
    val t = gen.traces(i).str

    if t.size < 2 then return

    val pos = random.between(0, t.size)
    val size = random.between(1, t.size - pos + 1)
    val s = t.delete(pos, size)
    next.execute(s)

  /** Population is a mutable generation on fuzzing. */
  final class Population(
      var minRate: Double,
      val set: mutable.Set[Trace],
      val visited: mutable.Set[CoverageItem]
  ):

    /** The strings whose steps grow more than linearly, one for each fingerprint whose attacks have not failed. */
    val candidates: mutable.LinkedHashMap[FString.Fingerprint, Candidate] = mutable.LinkedHashMap.empty

    /** Executes the string and adds its result, and a candidate of an attack if its steps grow more than linearly. */
    def execute(raw: FString): Unit =
      if candidates.size >= maxAttackCandidates then return
      val str = raw.normalize
      if str.countRepeat >= maxDegree || !str.admitsAnyRepeatCount(pattern.mode) then return

      val input = str.toUString
      if input.length >= maxGeneStringSize then return

      var stops = false
      var reachesNew = false
      if !inputs.contains(input) then
        val opts = Options(
          usesAcceleration = fuzz.usesAcceleration(accelerationMode),
          needsCoverage = true,
          limit = incubationLimit,
          accelerationHitRatio = accelerationHitRatio
        )
        val result = Interpreter.runWithTimeout(program, input, opts, incubationTimeout)
        stops = result.status == Status.Limit || result.status == Status.Timeout
        reachesNew = !result.coverage.subsetOf(visited)
        add(str, input, result)

      if str.isConstant && !stops then
        if reachesNew && !str.isEmpty then execute(FString(1, FString.Repeat(0, str.size) +: str.seq))
      else attacker.candidateOf(str, stops).foreach(addCandidate)

    /** Adds the candidate, unless its fingerprint has one. */
    private def addCandidate(candidate: Candidate): Unit =
      val fingerprint = candidate.str.fingerprint
      if !candidates.contains(fingerprint) then
        log:
          s"""|fuzz: candidate (growth: ${candidate.measurement.growth.show})
              |  string: ${candidate.str}""".stripMargin
        candidates(fingerprint) = candidate

    /** Records the execution result. */
    def add(str: FString, input: UString, result: Result): Unit =
      inputs.add(input)

      val rate = if input.isEmpty then 0 else result.steps.toDouble / input.length
      val coverage = result.coverage
      val trace = Trace(str, rate, result.steps, coverage)

      if set.contains(trace) then return

      if rate >= minRate || !coverage.subsetOf(visited) then
        minRate = Math.min(rate, minRate)
        set.add(trace)
        visited.addAll(coverage)

    /** Converts this to [[Generation]], in which strings with an avoided attack rank last. */
    def toGeneration: Generation =
      val traces = set.toIndexedSeq.sortBy(t => (attacker.isAvoided(t.str), -t.rate)).slice(0, maxGenerationSize)
      val newMinRate = traces.map(_.rate).minOption.getOrElse(0.0)
      val newCovered = traces.iterator.flatMap(_.coverage).toSet
      Generation(newMinRate, traces, newCovered)

  /** Population utilities. */
  object Population:

    /** Creates a population from the generation. */
    def from(gen: Generation): Population =
      new Population(
        gen.minRate,
        mutable.Set.from(gen.traces),
        mutable.Set.from(gen.covered)
      )
