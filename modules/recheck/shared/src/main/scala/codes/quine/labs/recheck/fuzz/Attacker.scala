package codes.quine.labs.recheck
package fuzz

import scala.collection.mutable
import scala.concurrent.duration.Duration

import codes.quine.labs.recheck.automaton.Complexity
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
import codes.quine.labs.recheck.vm.Interpreter.Acceleration
import codes.quine.labs.resyntax.ast.SourceLocation
import codes.quine.labs.resyntax.charset.UChar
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
      maxBoostIteration: Int,
      maxDegree: Int,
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
      None,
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
      maxGeneStringSize = maxGeneStringSize
    )
    val str = FString.from(attack)
    measurer
      .candidateOf(str, str.isConstant)
      .flatMap(measurer.remeasure)
      .flatMap(attacker.tryAttack)
      .filter(_.complexity == complexity)

/** Attacker runs the attacks from the strings whose steps grow more than linearly. */
private[fuzz] final class Attacker(
    val ir: IRPattern,
    val runner: VMRunner,
    val measurer: Measurer,
    val runtimeAttacker: RuntimeAttacker,
    val upperBound: Option[Seq[Complexity.Vulnerable[UChar]]],
    // Parameters:
    val alphabetRepresentative: AlphabetRepresentative,
    val attackLimit: Int,
    val attackTimeout: Duration,
    val boundedWidthRatio: Double,
    val exponentialAttackLimit: Int,
    val incubationLimit: Int,
    val incubationTimeout: Duration,
    val maxAttackStringSize: Int,
    val maxBoostIteration: Int,
    val maxDegree: Int,
    val maxGeneStringSize: Int
)(using val ctx: Context):

  import ctx.*

  /** Whether to try an exponential attack, which the upper bound may rule out. */
  val triesExponential: Boolean = upperBound.forall(_.exists(_.isInstanceOf[Complexity.Exponential[?]]))

  /** The maximum degree of the polynomial attacks to try, which the upper bound may lower. */
  val maxTriedDegree: Int = upperBound match
    case Some(vulnerable) if !triesExponential =>
      vulnerable.collect { case p: Complexity.Polynomial[?] => p.degree }.max.min(maxDegree)
    case _ => maxDegree

  /** The upper bound of the steps on the strings of any length (see [[StepBound.maxStepsOf]]). */
  val maxSteps: Double = StepBound.maxStepsOf(ir)

  /** The attacks from each string. */
  val attacks: mutable.Map[FString, List[AttackResult]] = mutable.Map.empty

  /** The fingerprints of the candidates whose attacks fail. */
  val failedFingerprints: mutable.Set[FString.Fingerprint] = mutable.Set.empty

  /** The fingerprints of the candidates that [[boost]] tried. */
  val boostedFingerprints: mutable.Set[FString.Fingerprint] = mutable.Set.empty

  /** The candidates growing exponentially whose growth does not last with the larger limit. */
  private val dropped: mutable.Buffer[Candidate] = mutable.Buffer.empty

  /** Whether [[attackDropped]] tried to extend a candidate. */
  private var hasTriedDropped: Boolean = false

  /** Returns the step limit of the attacks of the growth. */
  def attackLimitOf(growth: Growth): Int = growth match
    case _: Growth.Polynomial => attackLimit
    case Growth.Exponential   => exponentialAttackLimit

  /** Whether an attack from the string is avoided, since the runtime refuted the same one. */
  def isAvoided(str: FString): Boolean =
    attacks
      .getOrElse(str, Nil)
      .exists((complexity, attack, hotspot) => runtimeAttacker.isRefuted(complexity, attack, hotspot))

  /** Returns the candidate of the string (see [[Measurer.candidateOf]]), whose fingerprint is added to
    * [[failedFingerprints]] if its run stopped but its steps do not grow more than linearly.
    */
  def candidateOf(str: FString, stops: Boolean): Option[Candidate] =
    val fingerprint = str.fingerprint
    if failedFingerprints.contains(fingerprint) then return None

    val candidate = measurer.candidateOf(str, stops)
    if stops && candidate.isEmpty then failedFingerprints.add(fingerprint)
    candidate

  /** Runs the attacks from the candidates, the steepest growth first, and then the one from the dropped candidates. */
  def attack(candidates: Iterator[Candidate]): Iterator[Diagnostics.Vulnerable] = interrupt:
    ordered(candidates.toVector).iterator.flatMap(tryAttack) ++ attackDropped()

  /** Runs the attack from the extended string of the dropped candidate taking the most steps, once for the pattern. */
  def attackDropped(): Option[Diagnostics.Vulnerable] = interrupt:
    // The counts of the pattern stop the growth, so a string longer than its bounded width does not grow by them.
    val candidates = dropped.toVector.filter(c => c.str.sizeOn(c.measurement.last + 1) <= measurer.boundedWidth)
    dropped.clear()
    if hasTriedDropped || candidates.isEmpty then return None

    hasTriedDropped = true
    extend(candidates.maxBy(c => runner.maxStepsOf(c.str))).flatMap(tryAttack)

  /** Returns the candidates in the order of their attacks, the steepest growth first. */
  def ordered(candidates: Seq[Candidate]): Seq[Candidate] = interrupt:
    // The candidates are sorted before any attack, with the growth that the larger limit tells.
    val sorted = candidates.flatMap(remeasureOrFail).sortBy(-_.degree)
    // The steepest one is boosted first (see [[boost]]), and it stays after the boosted one, whose attack may fail.
    sorted.headOption.flatMap(boost).toSeq ++ sorted

  /** Whether the growth of the candidate is the steepest one of the attacks to try. */
  def isSteepest(candidate: Candidate): Boolean =
    if triesExponential then candidate.measurement.growth == Growth.Exponential else candidate.degree >= maxTriedDegree

  /** Measures the candidate again (see [[Measurer.remeasure]]), whose fingerprint is added to [[failedFingerprints]] if
    * its steps do not grow more than linearly.
    */
  def remeasureOrFail(candidate: Candidate): Option[Candidate] =
    val remeasured =
      Option.unless(failedFingerprints.contains(candidate.str.fingerprint))(candidate).flatMap(measurer.remeasure)
    if remeasured.isEmpty && failedFingerprints.add(candidate.str.fingerprint) then dropped.addOne(candidate)
    remeasured

  /** Boosts the candidate by adding a character or a repetition to its string again and again, while the growth gets
    * steeper, and returns the steepest one, or `None` if none is steeper.
    */
  def boost(candidate: Candidate): Option[Candidate] = interrupt:
    val target = maxTriedDegree
    if maxBoostIteration <= 0 || !boostedFingerprints.add(candidate.str.fingerprint) then return None

    def measured(str: FString): Option[Candidate] =
      val admits = str.countRepeat < maxDegree && str.admitsAnyRepeatCount(ir.unitMode)
      Option
        .when(admits)(str)
        .flatMap(measurer.measureFirst(_, incubationLimit))
        .filter(_.growth.isSuperLinear)
        .map(Candidate(str, _))
        // A run that stops tells nothing of the growth until it is measured with the larger limit.
        .flatMap: candidate =>
          if triesExponential then measurer.remeasure(candidate)
          else Option.unless(candidate.measurement.stops)(candidate)

    // The string without the repetitions that the growth does not need, which may keep an addition from boosting it
    // (e.g. `<` repeated in `<{n}0{n}` for `\s*<\w+[^>]+>`, where only the last `<` goes on).
    def reduced(candidate: Candidate): Candidate =
      val positions = candidate.str.seq.indices.filter(candidate.str.seq(_).isInstanceOf[FString.Repeat]).reverse
      positions.foldLeft(candidate): (current, pos) =>
        measured(current.str.delete(pos, 1)).filter(_.degree >= current.degree).getOrElse(current)

    var best = reduced(candidate)
    var continues = true
    var iteration = 0
    while continues && iteration < maxBoostIteration && best.degree < target do
      // The first of the steepest ones, for the same result on each run.
      val next =
        additionsOf(best.str).iterator.flatMap(measured).foldLeft(best)((x, y) => if y.degree > x.degree then y else x)
      continues = next ne best
      best = if continues then reduced(next) else best
      iteration += 1
    Option.when(best.degree > candidate.degree)(best)

  /** Returns the strings adding a character, or a repetition of a character, to the string at its start, its end and
    * the ends of its repetitions.
    */
  def additionsOf(str: FString): Seq[FString] =
    val chars = runner.fuzz.alphabet.pairs.map((set, _) => alphabetRepresentative.of(set)).distinct
    val ends = str.seq.zipWithIndex.collect:
      case (FString.Repeat(_, size), pos) => Seq(pos, (pos + 1 + size).min(str.size))
    val positions = (0 +: ends.flatten :+ str.size).distinct.sorted
    for
      pos <- positions
      c <- chars
      part <- Seq(IndexedSeq(FString.Wrap(c)), IndexedSeq(FString.Repeat(0, 1), FString.Wrap(c)))
    yield str.copy(n = 1).insert(pos, part)

  /** Runs the attack from the candidate, whose fingerprint is added to [[failedFingerprints]] if it fails. */
  def tryAttack(candidate: Candidate): Option[Diagnostics.Vulnerable] = interrupt:
    val str = candidate.str
    val fingerprint = str.fingerprint
    if failedFingerprints.contains(fingerprint) then return None

    log(s"""|fuzz: attack (growth: ${candidate.measurement.growth.show})
            |  string: $str""".stripMargin)
    val result =
      for
        measurement <- confirm(str, candidate.measurement)
        count <- attackCount(str, measurement.growth)
        complexity = measurement.growth match
          case p: Growth.Polynomial                   => AttackComplexity.Polynomial(p.degree.min(maxTriedDegree), true)
          case Growth.Exponential if triesExponential => AttackComplexity.Exponential(true)
          case Growth.Exponential                     => AttackComplexity.Polynomial(maxTriedDegree, true)
        attack = str.copy(n = count).toAttackPattern(ir.unitMode)
      yield
        log(s"""|fuzz: attack succeeded (growth: ${measurement.growth.show})
                |  string: $attack""".stripMargin)
        (complexity, attack, hotspotOf(str, measurement))
    val outcome = result.map(runtimeAttacker.attack(_, _, _))
    if outcome.forall(_ == Outcome.TooLong) then
      failedFingerprints.add(fingerprint)
      extend(candidate).flatMap(tryAttack)
    else
      attacks(str) = result.toList ++ attacks.getOrElse(str, Nil)
      outcome.collect { case Outcome.Succeeded(diagnostics) => diagnostics }

  /** Extends the string of the candidate growing exponentially, whose attack fails, to a string without repetitions
    * whose steps reach the limit (see [[StringExtender]]).
    */
  def extend(candidate: Candidate): Option[Candidate] = interrupt:
    // The runs without the memoization take too long to try many strings.
    val memoizes = runner.accelerationOnAttack != Acceleration.Off
    val mayReach = StepBound.mayReach(ir, exponentialAttackLimit, maxGeneStringSize = maxGeneStringSize)
    if !memoizes || !mayReach || candidate.measurement.growth != Growth.Exponential then return None

    val str = candidate.str
    val count = if str.isConstant then str.n else candidate.measurement.last + 1
    extender
      .extend(FString(str.copy(n = count).toUString).seq)
      .map(seq => Candidate(FString(1, seq), Measurement.ofConstant(1)))

  /** The extender of the strings of the failed attacks, where the steps of a string that cannot be an attack are 0. */
  private lazy val extender: StringExtender =
    val maxSize = (maxGeneStringSize - 1).min(maxAttackStringSize).min(runtimeAttacker.maxSize)

    def stepsOf(seq: IndexedSeq[FString.FChar]): Long = interrupt:
      val str = FString(1, seq)
      if seq.size > maxSize || !str.admitsAnyRepeatCount(ir.unitMode) then 0
      else
        val run =
          runner.run(str, runner.accelerationOnAttack, limit = exponentialAttackLimit, timeout = attackTimeout)
        if run.stops then Long.MaxValue else run.steps

    val chars = runner.fuzz.alphabet.pairs.map((set, _) => FString.Wrap(alphabetRepresentative.of(set))).distinct
    new StringExtender(chars, stepsOf, limit = exponentialAttackLimit, maxIteration = maxBoostIteration)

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
    // of the polynomial.
    def lastsOn(count: Int, /* Parameters: */ limit: Int): Boolean =
      val run = runOn(count, limit)
      run.stops || (measurement.growth match
        case p: Growth.Polynomial => p.stepsOn(count) == run.steps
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
