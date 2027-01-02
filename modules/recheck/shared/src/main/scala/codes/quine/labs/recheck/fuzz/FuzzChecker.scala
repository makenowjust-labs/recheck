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
import codes.quine.labs.recheck.parameters.AccelerationMode
import codes.quine.labs.recheck.parameters.AlphabetRepresentative
import codes.quine.labs.recheck.verification.RuntimeAttacker
import codes.quine.labs.resyntax.charset.UChar
import codes.quine.labs.resyntax.charset.UString
import codes.quine.labs.resyntax.ir.IRPattern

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
      maxBoostRounds: Int,
      maxDegree: Int,
      maxExtensionVMIteration: Int,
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
      val upperBound =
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
      val reported = upperBound.map:
        _.headOption.fold(UpperBound(AttackComplexity.Linear, Hotspot.empty))(v =>
          UpperBound(v.toAttackComplexity, v.hotspot)
        )
      if upperBound.exists(_.isEmpty) then
        ctx.log("fuzz: linear upper bound")
        (Iterator.empty, AttackComplexity.Safe(false), reported)
      else if StepBound.maxStepsOf(ir) < attackLimit.min(exponentialAttackLimit) then
        ctx.log("fuzz: too few steps to reach the attack limit")
        (Iterator.empty, AttackComplexity.Safe(true), reported)
      else if UpperBoundChecker.isLinearBeyondCounts(
          ir,
          upperBound,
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
        def checker: FuzzChecker =
          val runner =
            new VMRunner(fuzz, accelerationHitRatio = accelerationHitRatio, accelerationMode = accelerationMode)
          val measurer = new Measurer(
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
          val seeder = new Seeder(
            ir,
            runner,
            upperBound,
            alphabetRepresentative = alphabetRepresentative,
            dynamicSeedingLimit = dynamicSeedingLimit,
            dynamicSeedingTimeout = dynamicSeedingTimeout,
            incubationLimit = incubationLimit,
            incubationTimeout = incubationTimeout,
            maxDegree = maxDegree,
            maxGeneStringSize = maxGeneStringSize,
            maxInitialGenerationSize = maxInitialGenerationSize,
            maxNFASize = maxNFASize,
            maxSimpleRepeatCount = maxSimpleRepeatCount
          )
          val attackBound = AttackBound.of(upperBound, maxDegree)
          val booster = new Booster(
            fuzz,
            measurer,
            attackBound,
            alphabetRepresentative = alphabetRepresentative,
            incubationLimit = incubationLimit,
            maxBoostRounds = maxBoostRounds,
            maxDegree = maxDegree
          )
          val attacker = new Attacker(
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
            maxBoostRounds = maxBoostRounds,
            maxExtensionVMIteration = maxExtensionVMIteration,
            maxGeneStringSize = maxGeneStringSize
          )
          new FuzzChecker(
            runner,
            measurer,
            seeder,
            new Mutator(random, fuzz, alphabetRepresentative = alphabetRepresentative),
            booster,
            attacker,
            attackBound,
            crossoverSize = crossoverSize,
            incubationLimit = incubationLimit,
            incubationTimeout = incubationTimeout,
            maxAttackCandidates = maxAttackCandidates,
            maxDegree = maxDegree,
            maxGeneStringSize = maxGeneStringSize,
            maxGenerationSize = maxGenerationSize,
            maxIteration = maxIteration,
            mutationSize = mutationSize
          )

        // The fuzzing starts on the first iteration, after the bound returns, so an error in it can report the bound.
        (Iterator(()).flatMap(_ => checker.check()), AttackComplexity.Safe(true), reported)

/** FuzzChecker makes strings of more steps by a genetic algorithm, and runs the attacks from the ones whose steps grow
  * more than linearly.
  */
private[fuzz] final class FuzzChecker(
    runner: VMRunner,
    measurer: Measurer,
    seeder: Seeder,
    mutator: Mutator,
    booster: Booster,
    attacker: Attacker,
    attackBound: AttackBound,
    // Parameters:
    crossoverSize: Int,
    incubationLimit: Int,
    incubationTimeout: Duration,
    maxAttackCandidates: Int,
    maxDegree: Int,
    maxGeneStringSize: Int,
    maxGenerationSize: Int,
    maxIteration: Int,
    mutationSize: Int
)(using ctx: Context):

  import ctx.*

  /** The strings executed in this check. */
  private val inputs: mutable.Set[UString] = mutable.Set.empty

  /** The candidates growing exponentially whose growth does not last with the larger limit. */
  private val dropped: mutable.Buffer[Candidate] = mutable.Buffer.empty

  /** Whether [[attackDropped]] tried to extend a candidate. */
  private var hasTriedDropped: Boolean = false

  /** Runs this fuzzer. */
  def check(): Iterator[Diagnostics.Vulnerable] = interrupt:
    log(s"fuzz: start (acceleration: ${runner.acceleration})")

    val (initResults, initPop) = init()
    var pop = initPop
    val results = (1 to maxIteration).iterator.flatMap: i =>
      // `Population` is mutable and `Iterator` is lazy, so `pop.toGeneration` runs after the previous iteration.
      val (iterResults, iterPop) = iterate(i, pop.toGeneration)
      pop = iterPop
      iterResults ++ attacker.attackNextDeferred()
    initResults ++ attacker.attackNextDeferred() ++ results ++ attacker.attackDeferred()

  /** Returns a population to make the next generation of the generation. */
  private def populationOf(gen: Generation): Population = new Population(
    gen,
    runner,
    measurer,
    attacker,
    inputs,
    incubationLimit = incubationLimit,
    incubationTimeout = incubationTimeout,
    maxAttackCandidates = maxAttackCandidates,
    maxDegree = maxDegree,
    maxGeneStringSize = maxGeneStringSize,
    maxGenerationSize = maxGenerationSize
  )

  /** Creates the initial generation from the seeds, where the ones of the analyses of the pattern run after the
    * steepest attacks from the ones of the witnesses of the upper bound.
    */
  def init(): (Iterator[Diagnostics.Vulnerable], Population) = interrupt:
    val pop = populationOf(Generation.empty)
    val witnessSeed = seeder.witnessSeed()
    witnessSeed.foreach(pop.execute)
    val fingerprints = pop.candidates.keys.toSet
    val (steepest, others) =
      ordered(pop.candidates.values.toVector).partition(c => attackBound.isSteepest(c.measurement.growth))

    def seeded: Iterator[Diagnostics.Vulnerable] =
      if !pop.isFull then seeder.analysisSeed(witnessSeed).foreach(pop.execute)
      val candidates = pop.candidates.iterator.collect:
        case (fingerprint, candidate) if !fingerprints.contains(fingerprint) => candidate
      (others ++ ordered(candidates.toVector)).sortBy(-_.degree).iterator.flatMap(attacker.attack)

    // No seed of the analyses grows steeper, and they take long, so they run when the steepest attacks run out.
    (steepest.iterator.flatMap(attacker.attack) ++ seeded ++ attackDropped(), pop)

  /** Iterates a generation. */
  private def iterate(i: Int, gen: Generation): (Iterator[Diagnostics.Vulnerable], Population) = interrupt:
    val next = populationOf(gen)
    if gen.traces.isEmpty then return (Iterator.empty, next)

    log:
      val max = gen.traces.maxBy(_.rate)
      s"""|fuzz: iteration $i
          |  traces: ${gen.traces.size}
          |     max: ${max.str} (steps: ${max.steps}, rate: ${max.rate})""".stripMargin

    // Another try takes the place of the one whose strings do not run, mostly as they ran before.
    def execute(make: () => Seq[FString]): Unit =
      if !make().map(next.execute).contains(true) then make().foreach(next.execute)

    for _ <- 1 to crossoverSize do execute(() => mutator.cross(gen))
    for _ <- 1 to mutationSize do execute(() => mutator.mutate(gen).toSeq)

    (attack(next.candidates.values.toVector), next)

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
    if attacker.isExcluded(candidate.str) then return None

    val remeasured = measurer.remeasure(candidate)
    if remeasured.isEmpty then
      attacker.exclude(candidate.str)
      dropped.addOne(candidate)
    remeasured

  /** Runs the attack from the extended string of the dropped candidate taking the most steps, once for the pattern. */
  def attackDropped(): Option[Diagnostics.Vulnerable] = interrupt:
    // The counts of the pattern stop the growth, so a string longer than its bounded width does not grow by them.
    val candidates = dropped.toVector.filter(c => c.str.sizeOn(c.nextCount) <= measurer.boundedWidth)
    dropped.clear()
    if hasTriedDropped || candidates.isEmpty then return None

    hasTriedDropped = true
    attacker.attackExtended(candidates.maxBy(c => runner.maxRunStepsOf(c.str)))
