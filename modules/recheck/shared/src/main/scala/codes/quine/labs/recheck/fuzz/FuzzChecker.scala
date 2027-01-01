package codes.quine.labs.recheck
package fuzz

import scala.collection.mutable
import scala.concurrent.duration.Duration
import scala.util.Random

import codes.quine.labs.recheck.automaton.Complexity
import codes.quine.labs.recheck.automaton.StepBound
import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.diagnostics.AttackComplexity
import codes.quine.labs.recheck.diagnostics.Diagnostics
import codes.quine.labs.recheck.diagnostics.Hotspot
import codes.quine.labs.recheck.diagnostics.UpperBound
import codes.quine.labs.recheck.fuzz.FuzzChecker.*
import codes.quine.labs.recheck.parameters.AccelerationMode
import codes.quine.labs.recheck.parameters.AlphabetRepresentative
import codes.quine.labs.recheck.verification.RuntimeAttacker
import codes.quine.labs.recheck.vm.Interpreter.CoverageItem
import codes.quine.labs.recheck.vm.Interpreter.Result
import codes.quine.labs.recheck.vm.Interpreter.Status
import codes.quine.labs.resyntax.charset.UChar
import codes.quine.labs.resyntax.charset.UString
import codes.quine.labs.resyntax.ir.IRPattern
import codes.quine.labs.resyntax.ir.alphabet.PatternAlphabet

/** ReDoS vulnerable RegExp checker based on fuzzing. */
object FuzzChecker:

  /** Checks whether RegExp is ReDoS vulnerable or not, and returns the diagnostics of the attacks it finds, the
    * complexity of the safety once they run out, and the upper bound, if any.
    *
    * It checks the upper bound first (see [[UpperBoundChecker]]), and it fuzzes only if the bound is not linear, from
    * the witnesses of the bound and with no attack above it.
    *
    * `automatonAttacks` are the attacks that the automaton checker found, from the worst. If there is any, they are the
    * upper bound, and the bound is not checked.
    *
    * `runtimeAttacker` runs each attack, and the diagnostics are of the ones that it does not refute. Strings with a
    * refuted attack rank below the others in the next generation.
    */
  def check(
      ir: IRPattern,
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
      dynamicSeedingLimit: Int,
      dynamicSeedingTimeout: Duration,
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
      mutationSize: Int
  )(using
      ctx: Context
  ): (Iterator[Diagnostics.Vulnerable], AttackComplexity.Safe, Option[UpperBound]) =
    ctx.interrupt:
      val bound =
        if automatonAttacks.nonEmpty then Some(automatonAttacks)
        else
          UpperBoundChecker.check(
            ir,
            alphabetRepresentative = alphabetRepresentative,
            attackLimit = attackLimit,
            exponentialAttackLimit = exponentialAttackLimit,
            maxGeneStringSize = maxGeneStringSize,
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
      else if StepBound.maxStepsOf(ir) < attackLimit.min(exponentialAttackLimit) then
        ctx.log("fuzz: too few steps to reach the attack limit")
        (Iterator.empty, AttackComplexity.Safe(true), reported)
      else if UpperBoundChecker.isLinearBeyondCounts(
          ir,
          bound,
          attackLimit = attackLimit,
          boundedWidthRatio = boundedWidthRatio,
          exponentialAttackLimit = exponentialAttackLimit,
          maxGeneStringSize = maxGeneStringSize,
          maxNFASize = maxNFASize,
          maxRepeatCount = maxRepeatCount
        )
      then
        ctx.log("fuzz: linear upper bound beyond the counts")
        (Iterator.empty, AttackComplexity.Safe(true), reported)
      else
        val runner =
          new VMRunner(fuzz, accelerationHitRatio = accelerationHitRatio, accelerationMode = accelerationMode)
        lazy val measurer = new Measurer(
          ir,
          runner,
          attackLimit = attackLimit,
          exponentialAttackLimit = exponentialAttackLimit,
          incubationLimit = incubationLimit,
          incubationTimeout = incubationTimeout,
          maxDegree = maxDegree,
          maxExtraDegree = maxExtraDegree,
          maxIncubationBoundedWidth = maxIncubationBoundedWidth
        )
        val attackBound = AttackBound.of(bound, maxDegree)
        lazy val booster = new Booster(
          fuzz,
          measurer,
          attackBound,
          alphabetRepresentative = alphabetRepresentative,
          incubationLimit = incubationLimit,
          maxBoostIteration = maxBoostIteration,
          maxDegree = maxDegree
        )
        lazy val attacker = new Attacker(
          ir,
          runner,
          measurer,
          runtimeAttacker,
          attackBound,
          alphabetRepresentative = alphabetRepresentative,
          attackLimit = attackLimit,
          attackTimeout = attackTimeout,
          boundedWidthRatio = boundedWidthRatio,
          exponentialAttackLimit = exponentialAttackLimit,
          incubationTimeout = incubationTimeout,
          maxAttackStringSize = maxAttackStringSize,
          maxBoostIteration = maxBoostIteration,
          maxGeneStringSize = maxGeneStringSize
        )
        lazy val checker = new FuzzChecker(
          ir,
          runner,
          random,
          bound,
          measurer,
          booster,
          attacker,
          alphabetRepresentative = alphabetRepresentative,
          crossoverSize = crossoverSize,
          dynamicSeedingLimit = dynamicSeedingLimit,
          dynamicSeedingTimeout = dynamicSeedingTimeout,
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
          mutationSize = mutationSize
        )
        // The fuzzing starts on the first iteration, after the bound returns, so an error in it can report the bound.
        (Iterator(()).flatMap(_ => checker.check()), AttackComplexity.Safe(true), reported)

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
    val ir: IRPattern,
    val runner: VMRunner,
    val random: Random,
    val upperBound: Option[Seq[Complexity.Vulnerable[UChar]]],
    val measurer: Measurer,
    val booster: Booster,
    val attacker: Attacker,
    // Parameters:
    val alphabetRepresentative: AlphabetRepresentative,
    val crossoverSize: Int,
    val dynamicSeedingLimit: Int,
    val dynamicSeedingTimeout: Duration,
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
    val mutationSize: Int
)(using val ctx: Context):

  import ctx.*

  /** A set that holds strings once executed. */
  val inputs: mutable.Set[UString] = mutable.Set.empty

  /** The alphabet of the pattern. */
  def alphabet: PatternAlphabet = runner.fuzz.alphabet

  /** The parts of the pattern. */
  val parts: Seq[UString] = runner.fuzz.parts.toSeq

  /** The candidates growing exponentially whose growth does not last with the larger limit. */
  private val dropped: mutable.Buffer[Candidate] = mutable.Buffer.empty

  /** Whether [[attackDropped]] tried to extend a candidate. */
  private var hasTriedDropped: Boolean = false

  /** Runs this fuzzer. */
  def check(): Iterator[Diagnostics.Vulnerable] = interrupt:
    log(s"fuzz: start (acceleration: ${runner.acceleration})")

    val (initResults, initPop) = init()
    var pop = initPop
    initResults ++ (1 to maxIteration).iterator.flatMap: i =>
      // `Population` is mutable and `Iterator` is lazy, so `pop.toGeneration` runs after the previous iteration.
      val (iterResults, iterPop) = iterate(i, pop.toGeneration)
      pop = iterPop
      iterResults

  /** Creates the initial generation from the seed set, where the seeds of the static and dynamic seeders run after the
    * steepest attacks from the seeds of the witnesses of the upper bound.
    */
  def init(): (Iterator[Diagnostics.Vulnerable], Population) = interrupt:
    val pop = new Population(0.0, mutable.Set.empty, mutable.Set.empty)
    val seed = witnessSeed()
    seed.foreach(pop.execute)
    val fingerprints = pop.candidates.keys.toSet
    val (steepest, others) =
      ordered(pop.candidates.values.toVector).partition(c => attacker.attackBound.isSteepest(c.measurement.growth))

    def seeded: Iterator[Diagnostics.Vulnerable] =
      seederSeed(seed).foreach(pop.execute)
      val candidates = pop.candidates.iterator.collect:
        case (fingerprint, candidate) if !fingerprints.contains(fingerprint) => candidate
      (others ++ ordered(candidates.toVector)).sortBy(-_.degree).iterator.flatMap(attacker.attack)

    // No seed of these seeders grows steeper, and they take long, so they run when the steepest attacks run out.
    (steepest.iterator.flatMap(attacker.attack) ++ seeded ++ attackDropped(), pop)

  /** Runs the attacks from the candidates, the steepest growth first, and then the one from the dropped candidates. */
  def attack(candidates: Seq[Candidate]): Iterator[Diagnostics.Vulnerable] = interrupt:
    ordered(candidates).iterator.flatMap(attacker.attack) ++ attackDropped()

  /** Returns the candidates in the order of their attacks, the steepest growth first. */
  def ordered(candidates: Seq[Candidate]): Seq[Candidate] = interrupt:
    // The candidates are sorted before any attack, with the growth that the larger limit tells.
    val sorted = candidates.flatMap(remeasureOrDrop).sortBy(-_.degree)
    // The steepest one is boosted first, and it stays after the boosted one, whose attack may fail.
    sorted.headOption.flatMap(booster.boost).toSeq ++ sorted

  /** Measures the candidate again (see [[Measurer.remeasure]]), which is dropped if its steps do not grow more than
    * linearly.
    */
  private def remeasureOrDrop(candidate: Candidate): Option[Candidate] =
    val fingerprint = candidate.str.fingerprint
    val remeasured =
      Option.unless(attacker.failedFingerprints.contains(fingerprint))(candidate).flatMap(measurer.remeasure)
    if remeasured.isEmpty && attacker.failedFingerprints.add(fingerprint) then dropped.addOne(candidate)
    remeasured

  /** Runs the attack from the extended string of the dropped candidate taking the most steps, once for the pattern. */
  def attackDropped(): Option[Diagnostics.Vulnerable] = interrupt:
    // The counts of the pattern stop the growth, so a string longer than its bounded width does not grow by them.
    val candidates = dropped.toVector.filter(c => c.str.sizeOn(c.measurement.last + 1) <= measurer.boundedWidth)
    dropped.clear()
    if hasTriedDropped || candidates.isEmpty then return None

    hasTriedDropped = true
    attacker.attackExtended(candidates.maxBy(c => runner.maxStepsOf(c.str)))

  /** Computes the seeds of the witnesses of the upper bound (see [[WitnessSeeder]]). */
  def witnessSeed(): Seq[FString] =
    WitnessSeeder.seed(
      ir,
      runner,
      upperBound.toSeq.flatten,
      limit = incubationLimit,
      timeout = incubationTimeout,
      maxSize = maxGeneStringSize,
      alphabetRepresentative = alphabetRepresentative,
      maxDegree = maxDegree,
      maxInitialGenerationSize = maxInitialGenerationSize
    )

  /** Computes the seeds of the static and dynamic seeders, which fill the initial generation after the ones of the
    * witnesses.
    */
  def seederSeed(witnessSeed: Seq[FString]): Seq[FString] = interrupt:
    log("fuzz: seeding start")
    val staticSeed = StaticSeeder.seed(
      ir,
      limit = incubationLimit,
      maxSize = maxGeneStringSize,
      alphabetRepresentative = alphabetRepresentative,
      maxInitialGenerationSize = maxInitialGenerationSize,
      maxNFASize = maxNFASize,
      maxSimpleRepeatCount = maxSimpleRepeatCount
    )
    val seederSeed =
      if staticSeed.size < maxInitialGenerationSize then
        val dynamicSeed = DynamicSeeder.seed(
          runner,
          limit = dynamicSeedingLimit,
          timeout = dynamicSeedingTimeout,
          alphabetRepresentative = alphabetRepresentative,
          maxInitialGenerationSize = maxInitialGenerationSize - staticSeed.size
        )
        staticSeed ++ dynamicSeed
      else staticSeed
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

    (attack(next.candidates.values.toVector), next)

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
      if str.countRepeat >= maxDegree || !str.admitsAnyRepeatCount(ir.unitMode) then return

      val input = str.toUString
      if input.length >= maxGeneStringSize then return

      var stops = false
      var reachesNew = false
      if !inputs.contains(input) then
        val result = runner.resultOf(
          input,
          runner.acceleration,
          needsCoverage = true,
          limit = incubationLimit,
          timeout = incubationTimeout
        )
        stops = result.status == Status.Limit || result.status == Status.Timeout
        reachesNew = !result.coverage.subsetOf(visited)
        add(str, input, result)

      if str.isConstant && !stops then
        if reachesNew && !str.isEmpty then execute(FString(1, FString.Repeat(0, str.size) +: str.seq))
      else addCandidate(str, stops)

    /** Adds the candidate of the string if its steps grow more than linearly (see [[Measurer.candidateOf]]), unless its
      * fingerprint has one or no attack runs from the fingerprint.
      */
    private def addCandidate(str: FString, stops: Boolean): Unit =
      val fingerprint = str.fingerprint
      if attacker.failedFingerprints.contains(fingerprint) then return
      measurer.candidateOf(str, stops) match
        case Some(candidate) if !candidates.contains(fingerprint) =>
          log:
            s"""|fuzz: candidate (growth: ${candidate.measurement.growth.show})
                |  string: $str""".stripMargin
          candidates(fingerprint) = candidate
        case None if stops => attacker.failedFingerprints.add(fingerprint)
        case _             => ()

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
