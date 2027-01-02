package codes.quine.labs.recheck
package fuzz

import scala.collection.mutable
import scala.concurrent.duration.Duration

import codes.quine.labs.recheck.automaton.StepBound
import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.diagnostics.AttackComplexity
import codes.quine.labs.recheck.diagnostics.AttackPattern
import codes.quine.labs.recheck.diagnostics.Diagnostics
import codes.quine.labs.recheck.diagnostics.Hotspot
import codes.quine.labs.recheck.diagnostics.RepeatCount
import codes.quine.labs.recheck.fuzz.Attacker.*
import codes.quine.labs.recheck.fuzz.Measurer.Measurement
import codes.quine.labs.recheck.fuzz.VMRunner.Run
import codes.quine.labs.recheck.parameters.AccelerationMode
import codes.quine.labs.recheck.parameters.AlphabetRepresentative
import codes.quine.labs.recheck.verification.RuntimeAttacker
import codes.quine.labs.recheck.verification.RuntimeAttacker.Outcome
import codes.quine.labs.resyntax.ast.SourceLocation
import codes.quine.labs.resyntax.charset.UString
import codes.quine.labs.resyntax.ir.IRPattern

/** Attacker types and utilities. */
object Attacker:

  /** A type alias for an attack that reaches the limit on the VM. */
  type AttackResult = (AttackComplexity.Vulnerable, AttackPattern, Hotspot)

  /** Runs the attack on a similar pattern again on this pattern, and returns its diagnostics if the complexity is the
    * same. It checks no upper bound of the pattern.
    */
  def attackAgain(
      ir: IRPattern,
      fuzz: FuzzProgram,
      runtimeAttacker: RuntimeAttacker,
      complexity: AttackComplexity.Vulnerable,
      attack: AttackPattern,
      // Parameters:
      accelerationHitRatio: Double,
      accelerationMode: AccelerationMode,
      alphabetRepresentative: AlphabetRepresentative,
      attackLimit: Int,
      attackTimeout: Duration,
      boundedWidthRatio: Double,
      exponentialAttackLimit: Int,
      incubationLimit: Int,
      incubationTimeout: Duration,
      maxAttackStringSize: Int,
      maxBoostRounds: Int,
      maxDegree: Int,
      maxExtensionVMIteration: Int,
      maxExtraDegree: Int,
      maxGeneStringSize: Int,
      maxIncubationBoundedWidth: Int
  )(using ctx: Context): Option[Diagnostics.Vulnerable] =
    val runner = new VMRunner(fuzz, accelerationHitRatio = accelerationHitRatio, accelerationMode = accelerationMode)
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
    val attacker = new Attacker(
      ir,
      runner,
      measurer,
      runtimeAttacker,
      AttackBound.of(None, maxDegree),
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
    measurer
      .candidateToAttack(FString.from(attack))
      .flatMap(attacker.attack)
      .filter(_.complexity == complexity)

/** Attacker runs the attacks from the strings whose steps grow more than linearly. */
private[fuzz] final class Attacker(
    ir: IRPattern,
    runner: VMRunner,
    measurer: Measurer,
    runtimeAttacker: RuntimeAttacker,
    attackBound: AttackBound,
    // Parameters:
    alphabetRepresentative: AlphabetRepresentative,
    attackLimit: Int,
    attackTimeout: Duration,
    boundedWidthRatio: Double,
    exponentialAttackLimit: Int,
    incubationTimeout: Duration,
    maxAttackStringSize: Int,
    maxBoostRounds: Int,
    maxExtensionVMIteration: Int,
    maxGeneStringSize: Int
)(using ctx: Context):

  import ctx.*

  /** The upper bound of the steps on the strings of any length (see [[StepBound.maxStepsOf]]). */
  private val maxSteps: Double = StepBound.maxStepsOf(ir)

  /** The attacks from each string. */
  val attacks: mutable.Map[FString, List[AttackResult]] = mutable.Map.empty

  /** The fingerprints of the strings to run no attack from. */
  private val excludedFingerprints: mutable.Set[FString.Fingerprint] = mutable.Set.empty

  /** The extender of the strings whose attacks fail. */
  private val extender: Extender = new Extender(
    ir,
    runner,
    alphabetRepresentative = alphabetRepresentative,
    attackTimeout = attackTimeout,
    exponentialAttackLimit = exponentialAttackLimit,
    maxAttackStringSize = maxAttackStringSize,
    maxBoostRounds = maxBoostRounds,
    maxExtensionVMIteration = maxExtensionVMIteration,
    maxGeneStringSize = maxGeneStringSize,
    maxRuntimeAttackStringSize = runtimeAttacker.maxSize
  )

  /** Returns the step limit of the attacks of the growth. */
  private def attackLimitOf(growth: Growth): Int = growth match
    case _: Growth.Polynomial => attackLimit
    case Growth.Exponential   => exponentialAttackLimit

  /** Whether no attack runs from the strings of the same fingerprint (see [[exclude]]). */
  def isExcluded(str: FString): Boolean = excludedFingerprints.contains(str.fingerprint)

  /** Excludes the strings of the same fingerprint, as their steps do not grow enough or their attacks fail. */
  def exclude(str: FString): Unit = excludedFingerprints.add(str.fingerprint)

  /** Whether an attack from the string is avoided, since the runtime refuted the same one. */
  def isAvoided(str: FString): Boolean =
    attacks
      .getOrElse(str, Nil)
      .exists((complexity, attack, hotspot) => runtimeAttacker.isRefuted(complexity, attack, hotspot))

  /** Runs the attacks from the candidate with the literals that it lacks if any, and from itself, the steeper first. */
  def attack(candidate: Candidate): Option[Diagnostics.Vulnerable] = interrupt:
    val str = candidate.str
    if isExcluded(str) then return None

    withMissingLiterals(candidate) match
      // An engine that is fast on a string with the literals is fast without them too, on as many repetitions.
      case Some(completed) if completed.degree == candidate.degree =>
        val result = runAttack(completed)(attackAsIs(candidate))
        attacks(str) = attacks.getOrElse(completed.str, Nil) ++ attacks.getOrElse(str, Nil)
        result
      case Some(completed) if completed.degree > candidate.degree =>
        runAttack(completed)(None).orElse(attackAsIs(candidate))
      case completed => attackAsIs(candidate).orElse(completed.flatMap(runAttack(_)(None)))

  /** Runs the attack from the candidate, and the one from its extended string if it fails (see [[attackExtended]]). */
  private def attackAsIs(candidate: Candidate): Option[Diagnostics.Vulnerable] =
    if isExcluded(candidate.str) then None else runAttack(candidate)(attackExtended(candidate))

  /** Runs the next deferred attack (see [[RuntimeAttacker.attackNextDeferred]]). */
  def attackNextDeferred(): Option[Diagnostics.Vulnerable] = runtimeAttacker.attackNextDeferred()

  /** Runs all the deferred attacks. */
  def attackDeferred(): Iterator[Diagnostics.Vulnerable] = runtimeAttacker.attackDeferred()

  /** Runs the attack from the extended string of the candidate, if any (see [[Extender]]). */
  def attackExtended(candidate: Candidate): Option[Diagnostics.Vulnerable] =
    extender.extend(candidate).filter(extended => !isWithinPolynomialBound(extended.str)).flatMap(attack)

  /** Whether the polynomial upper bound, if any, allows `exponentialAttackLimit` steps on the constant string. */
  private def isWithinPolynomialBound(str: FString): Boolean =
    !attackBound.triesExponential && Math.pow(str.size, attackBound.maxTriedDegree) >= exponentialAttackLimit

  /** Returns the candidate of the string followed by the literals that it lacks (see
    * [[RuntimeAttacker.missingLiterals]]), if any.
    *
    * It is the first one whose steps grow as steeply as the ones of the candidate, or the steepest one, since a match
    * that succeeds with the literals may take few steps.
    */
  private def withMissingLiterals(candidate: Candidate): Option[Candidate] = interrupt:
    val str = candidate.str
    val attack = str.copy(n = candidate.nextCount).toAttackPattern(ir.unitMode)
    val missing = runtimeAttacker.missingLiterals(attack)
    if missing.isEmpty then return None

    // A character before the literals separates them from the repetitions.
    val first = missing.runs.take(1).map(run => run.copy(before = run.before.max(1)))
    val separated = missing.copy(runs = first ++ missing.runs.drop(1))
    val chars = runner.fuzz.charsOf(alphabetRepresentative).to(LazyList)
    // A match may read too many characters around the literals to add them.
    val around = if str.size + separated.size < maxGeneStringSize then chars else LazyList.empty
    // A match that succeeds with them may fail with another character after them, or without the characters around them.
    val suffixes = around.map(separated.toUString) #:::
      around.map(c => separated.toUString(c) ++ UString(c)) #:::
      (missing.literals #:: chars.map(c => missing.literals ++ UString(c)))
    val completed = suffixes
      .filter(suffix => suffix.nonEmpty && str.size + suffix.length < maxGeneStringSize)
      .distinct
      .map(suffix => FString(str.n, str.seq ++ suffix.iterator.map(FString.Wrap(_))))
      .filter(_.admitsAnyRepeatCount(ir.unitMode))
      .flatMap(measurer.candidateToAttack)
    completed.find(_.degree >= candidate.degree).orElse(completed.maxByOption(_.degree))

  /** Runs the attack from the candidate, and then `fallback` if it does not run on the runtime, as it fails on the VM
    * or its string is too long. Both of them run later if the attack is deferred.
    *
    * An attack to skip is told from its measurement, since most of the attacks after a refuted one are skipped, and the
    * confirmation on the VM takes many steps.
    */
  private def runAttack(candidate: Candidate)(
      fallback: => Option[Diagnostics.Vulnerable]
  ): Option[Diagnostics.Vulnerable] = interrupt:
    val str = candidate.str

    def resultOf(outcome: Option[Outcome]): Option[Diagnostics.Vulnerable] = outcome match
      case Some(Outcome.Succeeded(diagnostics))     => Some(diagnostics)
      case Some(Outcome.Refuted | Outcome.Deferred) => None
      case Some(Outcome.TooLong) | None             => fallback

    // Another string of the same fingerprint may fail on the VM before the deferred attack runs.
    def runDeferred: Option[Diagnostics.Vulnerable] =
      if isExcluded(str) then fallback else resultOf(runConfirmed(candidate)(runtimeAttacker.attack))

    val skipped =
      for
        result <- if runtimeAttacker.hasRefuted then attackOf(str, candidate.measurement) else None
        (complexity, attack, hotspot) = result
        mayChange = isWithinBoundedWidth(str, candidate.measurement)
        outcome <- runtimeAttacker.skip(complexity, attack, hotspot, mayChange)(runDeferred)
      yield
        addAttack(str, result)
        outcome
    resultOf:
      skipped.orElse:
        runConfirmed(candidate): (complexity, attack, hotspot) =>
          def run: Outcome = runtimeAttacker.attack(complexity, attack, hotspot)

          runtimeAttacker.skip(complexity, attack, hotspot, false)(resultOf(Some(run))).getOrElse(run)

  /** Whether all the counts of the measurement are within the bounded width of the pattern, beyond which the growth may
    * be another one (see [[confirm]]).
    */
  private def isWithinBoundedWidth(str: FString, measurement: Measurement): Boolean =
    !str.isConstant && measurement.last < str.countBeyond(measurer.boundedWidth)

  /** Runs the attack from the candidate by `run` if the VM confirms it, and returns its outcome, or `None` if it fails
    * on the VM. The candidate is excluded if it fails.
    */
  private def runConfirmed(candidate: Candidate)(
      run: (AttackComplexity.Vulnerable, AttackPattern, Hotspot) => Outcome
  ): Option[Outcome] = interrupt:
    val str = candidate.str
    log(s"""|fuzz: attack (growth: ${candidate.measurement.growth.show})
            |  string: $str""".stripMargin)
    val result =
      for
        measurement <- confirm(str, candidate.measurement)
        result <- attackOf(str, measurement)
      yield
        log(s"""|fuzz: attack succeeded (growth: ${measurement.growth.show})
                |  string: ${result._2}""".stripMargin)
        result
    val outcome = result.map(run.tupled)
    if outcome.forall(_ == Outcome.TooLong) then exclude(str) else result.foreach(addAttack(str, _))
    outcome

  /** Returns the attack that the measurement of the string gives, if its string is within `maxAttackStringSize`. */
  private def attackOf(str: FString, measurement: Measurement): Option[AttackResult] =
    attackCount(str, measurement.growth).map: count =>
      val attack = str.copy(n = count).toAttackPattern(ir.unitMode)
      (attackBound.complexityOf(measurement.growth), attack, hotspotOf(str, measurement))

  /** Adds the attack to the ones from the string. */
  private def addAttack(str: FString, result: AttackResult): Unit =
    attacks(str) = result :: attacks.getOrElse(str, Nil)

  /** Confirms that the growth of the measurement lasts beyond the bounded width of the pattern, and returns the
    * measurement there, or `None` if the steps do not grow more than linearly there, or cannot reach the limit of the
    * growth.
    */
  def confirm(str: FString, measurement: Measurement, measuresAgain: Boolean = true): Option[Measurement] = interrupt:
    def runOn(count: Int, /* Parameters: */ limit: Int): Run =
      runner.run(str.copy(n = count), runner.accelerationOnAttack, limit = limit, timeout = attackTimeout)

    val limit = attackLimitOf(measurement.growth)
    if maxSteps < limit then return None
    if str.isConstant then return Option.when(runOn(str.n, limit).stops)(measurement)
    // The steps reach the limit on the count of the attack string, so the counts to confirm end on it.
    val end = attackCount(str, measurement.growth) match
      case Some(count) => count
      case None        => return None

    // The least count of the measured ones that is `target` or more, up to `end`.
    def countFrom(target: Int): Int = measurement.growth match
      case p: Growth.Polynomial => (p.start + (target - p.start + p.stride - 1) / p.stride * p.stride).min(end)
      case Growth.Exponential   => target.min(end)

    // Runs the string on the count, and tells whether the growth lasts on it: the run stops, or its steps are the ones
    // of the polynomial, which tell nothing within the bounded width (`end` may be there).
    def lastsOn(count: Int, /* Parameters: */ limit: Int): Boolean =
      val run = runOn(count, limit)
      run.stops || (measurement.growth match
        case p: Growth.Polynomial => count >= str.countBeyond(measurer.boundedWidth) && p.stepsOn(count) == run.steps
        case Growth.Exponential   => false)

    def measuredAgain(count: Int): Option[Measurement] =
      if !measuresAgain then None
      else
        measurer
          .measure(
            str,
            count,
            Int.MaxValue,
            runner.accelerationOnAttack,
            limit = attackLimit,
            timeout = attackTimeout
          )
          .filter(_.growth.isSuperLinear)
          .flatMap(confirm(str, _, false))

    // The steps change the growth a little after the repeated parts get longer than the bounded width, as the fixed
    // parts and the other repeated parts are read with them.
    val size = Math.ceil(boundedWidthRatio * measurer.boundedWidth).toInt
    val isBeyond = measurement.first >= str.countBeyond(measurer.boundedWidth)
    val count =
      if measurement.growth == Growth.Exponential && isBeyond && !measurement.stops then measurement.last
      else
        val least = str.countBeyond(size)
        val count = measurement.growth match
          case _: Growth.Polynomial => countFrom(least.max(2 * measurement.last))
          case Growth.Exponential   => countFrom(least.max(measurement.last + 1))
        if !lastsOn(count, limit) then return measuredAgain(count)
        count

    // The parts of the pattern may read a character of each copy of a repeated part, with the loops between them
    // reading the rest, so the growth may still change until the copies are more than the bounded width (e.g. the
    // match of `(?:\d+;){12}` succeeds on the twelfth `00000;`). A run with the smaller limit tells such a change.
    val copies = measurement.growth match
      case _: Growth.Polynomial => countFrom(str.countBeyondCopies(size))
      case Growth.Exponential   => end
    if copies <= count || lastsOn(copies, measurer.measurementLimit) then Some(measurement)
    else measuredAgain(copies)

  /** Returns the least repeat count on which the steps of the growth reach its limit (see [[attackLimitOf]]), or the
    * largest one within `maxAttackStringSize` if they do not there. It is `None` if no count of the growth is within
    * it.
    */
  def attackCount(str: FString, growth: Growth): Option[Int] =
    val limit = attackLimitOf(growth)
    growth match
      case Growth.Exponential =>
        val repeatSize = str.repeats.map(_._2).sum
        val fixedSize = (str.sizeOn(0) min Int.MaxValue).toInt
        val count = RepeatCount.exponential(fixedSize, repeatSize, limit, maxAttackStringSize).max(1)
        Option.when(str.sizeOn(count) <= maxAttackStringSize)(count)
      case p: Growth.Polynomial =>
        def reaches(k: Int): Boolean = p.stepsOn(p.start + k * p.stride) >= limit
        // The largest count whose string fits, where every part repeats.
        val growth = str.repeats.map(_._2).sum
        val largest =
          (maxAttackStringSize - str.sizeOn(0) - str.repeats.map((m, size) => m.toLong.min(0) * size).sum) / growth
        if largest < p.start || str.sizeOn(largest.toInt) > maxAttackStringSize then return None
        // The steps of a polynomial growing more than linearly increase on the counts.
        var low = 0
        var high = ((largest - p.start) / p.stride).toInt
        while low < high do
          val middle = low + (high - low) / 2
          if reaches(middle) then high = middle else low = middle + 1
        Some(p.start + low * p.stride)

  /** Builds the hotspots of the string, from the heat of the runs on the repeat counts of the measurement.
    *
    * A part whose heat grows with the repeat count is hot if it is in a loop of the program, or every such part is if
    * none is in a loop. Another such part is warm if the degree of the heat rises through it: no hot part before it is
    * of a higher degree, and the next hot parts from it are. The other parts that the runs read are cold.
    */
  def hotspotOf(str: FString, measurement: Measurement): Hotspot = interrupt:
    val counts = measurement.growth match
      case _ if str.isConstant || measurement.last <= measurement.first => Seq(measurement.first.max(1))
      case p: Growth.Polynomial => (0 to p.degree).map(k => p.start + k * p.stride)
      case Growth.Exponential   => Seq(measurement.last - 1, measurement.last)
    // The runs memoize as the ones that confirm an attack do, which gives the same heat.
    // The run on a count of many steps does not end in the timeout otherwise, and its heat lacks the parts read later.
    val heats = counts.map: count =>
      runner
        .resultOf(
          str.copy(n = count).toUString,
          runner.accelerationOnAttack,
          needsHeatmap = true,
          limit = attackLimit,
          timeout = incubationTimeout
        )
        .heatmap
    val read = heats.flatMap(_.keys).toSet

    // A string without counts to compare has the parts reading more times than its characters as the growing ones.
    val growing =
      if heats.size == 1 then read.filter(heats.head(_) > str.sizeOn(counts.head))
      else read.filter(loc => heats.exists(_(loc) != heats.head(loc)))

    val program = runner.fuzz.program
    val loops = program.locationsInLoops(growing, read)
    val hot = if loops.isEmpty then growing else loops

    def degreeOf(loc: SourceLocation): Int =
      val differences = Iterator.iterate(heats.map(_(loc).toLong))(ds => ds.zip(ds.tail).map((d1, d2) => d2 - d1))
      differences.take(heats.size).toSeq.lastIndexWhere(_.exists(_ != 0))

    val warm = (growing -- hot).filter: loc =>
      val degree = degreeOf(loc)
      val before = program.locationsTo(Set(loc), read) & hot
      val next = program.locationsNext(Set(loc), hot, read)
      before.forall(degreeOf(_) <= degree) && next.nonEmpty && next.forall(degreeOf(_) > degree)

    val cold = read -- hot -- warm

    def spots(locations: Set[SourceLocation], temperature: Hotspot.Temperature): Seq[Hotspot.Spot] =
      locations.toSeq.map(loc => Hotspot.Spot(loc.start, loc.end, temperature))

    Hotspot(spots(hot, Hotspot.Hot) ++ spots(warm, Hotspot.Warm) ++ spots(cold, Hotspot.Cold))
