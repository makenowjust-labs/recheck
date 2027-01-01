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
import codes.quine.labs.recheck.parameters.AccelerationMode
import codes.quine.labs.recheck.parameters.AlphabetRepresentative
import codes.quine.labs.recheck.verification.RuntimeAttacker
import codes.quine.labs.recheck.verification.RuntimeAttacker.Outcome
import codes.quine.labs.recheck.vm.Interpreter
import codes.quine.labs.recheck.vm.Interpreter.Acceleration
import codes.quine.labs.recheck.vm.Interpreter.Options
import codes.quine.labs.recheck.vm.Interpreter.Status
import codes.quine.labs.resyntax.ast.SourceLocation
import codes.quine.labs.resyntax.charset.UChar
import codes.quine.labs.resyntax.ir.IRNode
import codes.quine.labs.resyntax.ir.IRNodeData
import codes.quine.labs.resyntax.ir.IRPattern
import codes.quine.labs.resyntax.ir.IRQuantifier

/** Attacker types and utilities. */
object Attacker:

  /** A type alias for an attack that reaches the limit on the VM. */
  type AttackResult = (AttackComplexity.Vulnerable, AttackPattern, Hotspot)

  /** Measurement is the growth of the steps of a string on its repeat counts from `first` to `last`, with whether a run
    * stopped on the next one.
    */
  private[fuzz] final case class Measurement(growth: Growth, first: Int, last: Int, stops: Boolean)

  private[fuzz] object Measurement:

    /** Returns the measurement of a string without repetitions, whose run stops on its own repeat count. */
    def ofConstant(n: Int): Measurement = Measurement(Growth.Exponential, n, n - 1, true)

  /** Candidate is a string whose steps grow more than linearly, with the measurement telling it. */
  private[fuzz] final case class Candidate(str: FString, measurement: Measurement):

    /** The degree of the growth. */
    def degree: Int = measurement.growth.degree

  /** Returns the bounded width of the node, the largest width of what it matches when each repetition without the
    * largest count iterates the least times.
    */
  private[fuzz] def boundedWidthOf(node: IRNode): Int =
    def width(node: IRNode): Long = node.data match
      case IRNodeData.Chars(_)           => 1
      case IRNodeData.Strings(set)       => set.strings.iterator.map(_.length.toLong).maxOption.getOrElse(0L).max(1)
      case IRNodeData.Disjunction(nodes) => nodes.map(width).maxOption.getOrElse(0)
      case IRNodeData.Repeat(child, quantifier) =>
        val count = quantifier match
          case IRQuantifier.Exact(n)         => n
          case IRQuantifier.Unbounded(n, _)  => n.max(1)
          case IRQuantifier.Bounded(_, m, _) => m
        (count * width(child)).min(Int.MaxValue / 4)
      case _ => node.children.map(width).sum.min(Int.MaxValue / 4)

    width(node).toInt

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
    val attacker = new Attacker(
      ir,
      fuzz,
      runtimeAttacker,
      None,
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
    val str = FString.from(attack)
    attacker
      .candidateOf(str, str.isConstant)
      .flatMap(attacker.remeasure)
      .flatMap(attacker.tryAttack)
      .filter(_.complexity == complexity)

/** Attacker measures how the steps of the fuzzed strings grow, and runs the attacks from the ones growing more than
  * linearly.
  */
private[fuzz] final class Attacker(
    val ir: IRPattern,
    val fuzz: FuzzProgram,
    val runtimeAttacker: RuntimeAttacker,
    val upperBound: Option[Seq[Complexity.Vulnerable[UChar]]],
    // Parameters:
    val accelerationHitRatio: Double,
    val accelerationMode: AccelerationMode,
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
    val maxExtraDegree: Int,
    val maxGeneStringSize: Int,
    val maxIncubationBoundedWidth: Int
)(using val ctx: Context):

  import ctx.*

  /** Whether to try an exponential attack, which the upper bound may rule out. */
  val triesExponential: Boolean = upperBound.forall(_.exists(_.isInstanceOf[Complexity.Exponential[?]]))

  /** The maximum degree of the polynomial attacks to try, which the upper bound may lower. */
  val maxTriedDegree: Int = upperBound match
    case Some(vulnerable) if !triesExponential =>
      vulnerable.collect { case p: Complexity.Polynomial[?] => p.degree }.max.min(maxDegree)
    case _ => maxDegree

  /** The bounded width of the pattern (see [[Attacker.boundedWidthOf]]). */
  val boundedWidth: Int = boundedWidthOf(ir.node)

  /** The upper bound of the steps on the strings of any length (see [[StepBound.maxStepsOf]]). */
  val maxSteps: Double = StepBound.maxStepsOf(ir)

  /** The largest degree of the polynomial growth that a measurement tells from the exponential one. */
  val measuredDegree: Int = maxDegree + maxExtraDegree

  /** The step limit of the runs of the measurements on executing the strings. */
  val measurementLimit: Int =
    Math.min(attackLimit.min(exponentialAttackLimit).toDouble, incubationLimit * Math.pow(2, maxDegree + 1)).toInt

  /** The measurements of the sequences of the strings on their first repeat counts (see [[measure]]). */
  val measurements: mutable.Map[IndexedSeq[FString.FChar], Option[Measurement]] = mutable.Map.empty

  /** The results of the runs of [[stepsOn]] on the sequence of each string, by the other arguments. */
  val runs: mutable.Map[IndexedSeq[FString.FChar], mutable.Map[(Int, Int, Duration, Acceleration), Option[Long]]] =
    mutable.Map.empty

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

  /** Returns the candidate of the string if its steps grow more than linearly, where `stops` tells whether its run
    * stopped on the limit or the timeout.
    */
  def candidateOf(str: FString, stops: Boolean): Option[Candidate] =
    val fingerprint = str.fingerprint
    if failedFingerprints.contains(fingerprint) then return None

    val measurement =
      if str.isConstant then Option.when(stops)(Measurement.ofConstant(str.n))
      else
        measurements.getOrElseUpdate(str.seq, measureFirst(str, incubationLimit)) match
          case Some(measurement) if measurement.growth.isSuperLinear => Some(measurement)
          case _ if stops                                            =>
            val below = measureBelow(str).filter(_.growth.isSuperLinear)
            if below.isEmpty then failedFingerprints.add(fingerprint)
            below
          case _ => None
    measurement.map(Candidate(str, _))

  /** Runs the attacks from the candidates, the steepest growth first, and then the one from the dropped candidates. */
  def attack(candidates: Iterator[Candidate]): Iterator[Diagnostics.Vulnerable] = interrupt:
    ordered(candidates.toVector).iterator.flatMap(tryAttack) ++ attackDropped()

  /** Runs the attack from the extended string of the dropped candidate taking the most steps, once for the pattern. */
  def attackDropped(): Option[Diagnostics.Vulnerable] = interrupt:
    // The counts of the pattern stop the growth, so a string longer than its bounded width does not grow by them.
    val candidates = dropped.toVector.filter(c => sizeOn(c.str, c.measurement.last + 1) <= boundedWidth)
    dropped.clear()
    if hasTriedDropped || candidates.isEmpty then return None

    hasTriedDropped = true
    extend(candidates.maxBy(maxStepsOn)).flatMap(tryAttack)

  /** Returns the most steps of the runs of the candidate. */
  private def maxStepsOn(candidate: Candidate): Long = runs(candidate.str.seq).values.flatten.max

  /** Returns the candidates in the order of their attacks, the steepest growth first. */
  def ordered(candidates: Seq[Candidate]): Seq[Candidate] = interrupt:
    // The candidates are sorted before any attack, with the growth that the larger limit tells.
    val sorted = candidates.flatMap(remeasureOrFail).sortBy(-_.degree)
    // The steepest one is boosted first (see [[boost]]), and it stays after the boosted one, whose attack may fail.
    sorted.headOption.flatMap(boost).toSeq ++ sorted

  /** Whether the growth of the candidate is the steepest one of the attacks to try. */
  def isSteepest(candidate: Candidate): Boolean =
    if triesExponential then candidate.measurement.growth == Growth.Exponential else candidate.degree >= maxTriedDegree

  /** Measures the candidate again (see [[remeasure]]), whose fingerprint is added to [[failedFingerprints]] if its
    * steps do not grow more than linearly.
    */
  def remeasureOrFail(candidate: Candidate): Option[Candidate] =
    val remeasured = Option.unless(failedFingerprints.contains(candidate.str.fingerprint))(candidate).flatMap(remeasure)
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
        .flatMap(str => measurements.getOrElseUpdate(str.seq, measureFirst(str, incubationLimit)))
        .filter(_.growth.isSuperLinear)
        .map(Candidate(str, _))
        // A run that stops tells nothing of the growth until it is measured with the larger limit.
        .flatMap(candidate =>
          if triesExponential then remeasure(candidate) else Option.unless(candidate.measurement.stops)(candidate)
        )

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
    val chars = fuzz.alphabet.pairs.map((set, _) => alphabetRepresentative.of(set)).distinct
    val ends = str.seq.zipWithIndex.collect:
      case (FString.Repeat(_, size), pos) => Seq(pos, (pos + 1 + size).min(str.size))
    val positions = (0 +: ends.flatten :+ str.size).distinct.sorted
    for
      pos <- positions
      c <- chars
      part <- Seq(IndexedSeq(FString.Wrap(c)), IndexedSeq(FString.Repeat(0, 1), FString.Wrap(c)))
    yield str.copy(n = 1).insert(pos, part)

  /** Runs the attack from the candidate with the literals that it lacks if any, and then the one from itself, which is
    * extended if it fails (see [[extend]]).
    */
  def tryAttack(candidate: Candidate): Option[Diagnostics.Vulnerable] = interrupt:
    if failedFingerprints.contains(candidate.str.fingerprint) then return None

    val completed = withMissingLiterals(candidate)
    completed.flatMap(runAttack) match
      case Some(Outcome.Succeeded(diagnostics)) => Some(diagnostics)
      // An engine that is fast on a string with the literals is fast without them too.
      case Some(Outcome.Refuted) if completed.exists(_.degree >= candidate.degree) =>
        attacks(candidate.str) = completed.toList.flatMap(c => attacks(c.str)) ++ attacks.getOrElse(candidate.str, Nil)
        None
      case _ =>
        runAttack(candidate) match
          case Some(Outcome.Succeeded(diagnostics)) => Some(diagnostics)
          case Some(Outcome.Refuted)                => None
          case Some(Outcome.TooLong) | None         => extend(candidate).flatMap(tryAttack)

  /** Runs the attack from the candidate, whose fingerprint is added to [[failedFingerprints]] if it fails, and returns
    * its outcome, or `None` if it fails on the VM.
    */
  private def runAttack(candidate: Candidate): Option[Outcome] = interrupt:
    val str = candidate.str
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
    if outcome.forall(_ == Outcome.TooLong) then failedFingerprints.add(str.fingerprint)
    else attacks(str) = result.toList ++ attacks.getOrElse(str, Nil)
    outcome

  /** Returns the repeat count of the string of the candidate on which its run stops. */
  private def stoppingCount(candidate: Candidate): Int =
    if candidate.str.isConstant then candidate.str.n else candidate.measurement.last + 1

  /** Returns the candidate of the string followed by the literals that it lacks (see
    * [[RuntimeAttacker.missingLiterals]]), if any.
    */
  private def withMissingLiterals(candidate: Candidate): Option[Candidate] = interrupt:
    val str = candidate.str
    val attack = str.copy(n = stoppingCount(candidate)).toAttackPattern(ir.unitMode)
    val missing = runtimeAttacker.missingLiterals(attack).flatten.map(set => FString.Wrap(set.head))
    val completed = FString(str.n, str.seq ++ missing)
    if missing.isEmpty || !completed.admitsAnyRepeatCount(ir.unitMode) then None
    else candidateOf(completed, completed.isConstant).flatMap(remeasure)

  /** Extends the string of the candidate growing exponentially, whose attack fails, to a string without repetitions
    * whose steps reach the limit (see [[StringExtender]]).
    */
  def extend(candidate: Candidate): Option[Candidate] = interrupt:
    // The runs without the memoization take too long to try many strings.
    val memoizes = fuzz.accelerationOnAttackOf(accelerationMode) != Acceleration.Off
    val mayReach = StepBound.mayReach(ir, exponentialAttackLimit, maxGeneStringSize = maxGeneStringSize)
    if !memoizes || !mayReach || candidate.measurement.growth != Growth.Exponential then return None

    val str = candidate.str
    extender
      .extend(FString(str.copy(n = stoppingCount(candidate)).toUString).seq)
      .map(seq => Candidate(FString(1, seq), Measurement.ofConstant(1)))

  /** The extender of the strings of the failed attacks, where the steps of a string that cannot be an attack are 0. */
  private lazy val extender: StringExtender =
    val maxSize = (maxGeneStringSize - 1).min(maxAttackStringSize).min(runtimeAttacker.maxSize)

    def stepsOf(seq: IndexedSeq[FString.FChar]): Long = interrupt:
      val str = FString(1, seq)
      if seq.size > maxSize || !str.admitsAnyRepeatCount(ir.unitMode) then 0
      else
        stepsOn(str, 1, fuzz.accelerationOnAttackOf(accelerationMode), exponentialAttackLimit, attackTimeout)
          .getOrElse(Long.MaxValue)

    val chars = fuzz.alphabet.pairs.map((set, _) => FString.Wrap(alphabetRepresentative.of(set))).distinct
    new StringExtender(chars, stepsOf, limit = exponentialAttackLimit, maxIteration = maxBoostIteration)

  /** Returns the size of the input of the string on the repeat count. */
  def sizeOn(str: FString, count: Int): Long =
    val repeats = repeatsOf(str)
    val fixedSize = str.size - repeats.size - repeats.map(_._2).sum
    fixedSize + repeats.map((m, size) => (count.toLong + m).max(0) * size).sum

  /** Returns the steps of the string on the repeat count, or `None` if the run stops on the limit or the timeout. */
  def stepsOn(
      str: FString,
      count: Int,
      acceleration: Acceleration,
      // Parameters:
      limit: Int,
      timeout: Duration
  ): Option[Long] =
    runs
      .getOrElseUpdate(str.seq, mutable.Map.empty)
      .getOrElseUpdate(
        (count, limit, timeout, acceleration), {
          val opts = Options(acceleration = acceleration, limit = limit, accelerationHitRatio = accelerationHitRatio)
          val result = Interpreter.runWithTimeout(fuzz.program, str.copy(n = count).toUString, opts, timeout)
          Option.unless(result.status == Status.Limit || result.status == Status.Timeout)(result.steps.toLong)
        }
      )

  /** Measures the growth of the steps of the string on the repeat counts from `from` up to `to`. */
  def measure(
      str: FString,
      from: Int,
      to: Int,
      acceleration: Acceleration,
      // Parameters:
      limit: Int,
      timeout: Duration
  ): Option[Measurement] = interrupt:
    def measureOn(start: Int, stride: Int): Option[Measurement] =
      val window = IndexedSeq.newBuilder[Long]
      var count = start
      var size = 0
      while size < measuredDegree + 3 && count <= to do
        stepsOn(str, count, acceleration, limit, timeout) match
          case None    => return Some(Measurement(Growth.Exponential, start, count - stride, true))
          case Some(s) =>
            window.addOne(s)
            size += 1
            Growth.of(start, stride, window.result(), measuredDegree) match
              case Some(growth) => return Some(Measurement(growth, start, count, false))
              case None         => count += stride
      None

    Iterator((from, 1), (from + 1, 1), (from, 2)).flatMap(measureOn(_, _)).nextOption()

  /** Measures the growth of the steps of the string on its first repeat counts, or on the first ones beyond the bounded
    * width of the pattern up to `maxIncubationBoundedWidth` if they tell none.
    */
  def measureFirst(str: FString, /* Parameters: */ limit: Int): Option[Measurement] =
    val acceleration = fuzz.accelerationOf(accelerationMode)
    measure(str, 1, Int.MaxValue, acceleration, limit, incubationTimeout).orElse:
      Option
        .when(boundedWidth <= maxIncubationBoundedWidth)(countBeyond(str, boundedWidth))
        .flatMap(measure(str, _, Int.MaxValue, acceleration, limit, incubationTimeout))

  /** Measures the growth of the steps of the string on the repeat counts up to the largest one whose run ends, from its
    * own.
    */
  def measureBelow(str: FString): Option[Measurement] = interrupt:
    val acceleration = fuzz.accelerationOf(accelerationMode)
    var count = str.n
    while count > 1 && stepsOn(str, count, acceleration, measurementLimit, incubationTimeout).isEmpty do count /= 2
    measure(str, (count - measuredDegree - 2).max(1), count, acceleration, measurementLimit, incubationTimeout)

  /** Measures the growth of a candidate again with the larger limit if a run stopped on measuring it, and returns the
    * candidate with it, or `None` if the steps do not grow more than linearly.
    */
  def remeasure(candidate: Candidate): Option[Candidate] =
    if !candidate.measurement.stops || candidate.str.isConstant then Some(candidate)
    else
      measureFirst(candidate.str, measurementLimit)
        .filter(_.growth.isSuperLinear)
        .map(measurement => candidate.copy(measurement = measurement))

  /** Confirms that the growth of the measurement lasts beyond the bounded width of the pattern, and returns the
    * measurement there, or `None` if the steps do not grow more than linearly there, or cannot reach the limit of the
    * growth.
    */
  def confirm(str: FString, measurement: Measurement, measuresAgain: Boolean = true): Option[Measurement] = interrupt:
    val acceleration = fuzz.accelerationOnAttackOf(accelerationMode)
    val limit = attackLimitOf(measurement.growth)
    if maxSteps < limit then return None
    if str.isConstant then
      return Option.when(stepsOn(str, str.n, acceleration, limit, attackTimeout).isEmpty)(measurement)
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
      stepsOn(str, count, acceleration, limit, attackTimeout).forall: steps =>
        measurement.growth match
          case p: Growth.Polynomial => p.stepsOn(count) == steps
          case Growth.Exponential   => false

    def measuredAgain(count: Int): Option[Measurement] =
      if !measuresAgain then None
      else
        measure(str, count, Int.MaxValue, acceleration, attackLimit, attackTimeout)
          .filter(_.growth.isSuperLinear)
          .flatMap(confirm(str, _, false))

    // The steps change the growth a little after the repeated parts get longer than the bounded width, as the fixed
    // parts and the other repeated parts are read with them.
    val size = Math.ceil(boundedWidthRatio * boundedWidth).toInt
    val isBeyond = measurement.first >= countBeyond(str, boundedWidth)
    val count =
      if measurement.growth == Growth.Exponential && isBeyond && !measurement.stops then measurement.last
      else
        val least = countBeyond(str, size)
        val count = measurement.growth match
          case _: Growth.Polynomial => countFrom(least.max(2 * measurement.last))
          case Growth.Exponential   => countFrom(least.max(measurement.last + 1))
        if !lastsOn(count, limit) then return measuredAgain(count)
        count

    // The parts of the pattern may read a character of each copy of a repeated part, with the loops between them
    // reading the rest, so the growth may still change until the copies are more than the bounded width (e.g. the
    // match of `(?:\d+;){12}` succeeds on the twelfth `00000;`). A run with the smaller limit tells such a change.
    val copies = measurement.growth match
      case _: Growth.Polynomial => countFrom(countBeyondCopies(str, size))
      case Growth.Exponential   => end
    if copies <= count || lastsOn(copies, measurementLimit) then Some(measurement)
    else measuredAgain(copies)

  /** Returns the offset of the count and the size of the part of each repetition of the string. */
  def repeatsOf(str: FString): Seq[(Int, Int)] =
    str.seq.zipWithIndex.collect { case (FString.Repeat(m, size), pos) => (m, size.min(str.size - pos - 1)) }

  /** Returns the least repeat count on which every repetition of the string, which has some, is longer than `size`. */
  def countBeyond(str: FString, size: Int): Int =
    repeatsOf(str).map((m, repeatSize) => size / repeatSize + 1 - m).max.max(1)

  /** Returns the least repeat count on which every repetition of the string, which has some, repeats more than `size`
    * times.
    */
  def countBeyondCopies(str: FString, size: Int): Int =
    repeatsOf(str).map((m, _) => size + 1 - m).max.max(1)

  /** Returns the least repeat count on which the steps of the growth reach its limit (see [[attackLimitOf]]), or the
    * largest one within `maxAttackStringSize` if they do not there. It is `None` if no count of the growth is within
    * it.
    */
  def attackCount(str: FString, growth: Growth): Option[Int] =
    val limit = attackLimitOf(growth)
    growth match
      case Growth.Exponential =>
        val repeatSize = repeatsOf(str).map(_._2).sum
        val fixedSize = (sizeOn(str, 0) min Int.MaxValue).toInt
        val count = RepeatCount.exponential(fixedSize, repeatSize, limit, maxAttackStringSize).max(1)
        Option.when(sizeOn(str, count) <= maxAttackStringSize)(count)
      case p: Growth.Polynomial =>
        def reaches(k: Int): Boolean = p.stepsOn(p.start + k * p.stride) >= limit
        // The largest count whose string fits, where every part repeats.
        val repeats = repeatsOf(str)
        val growth = repeats.map(_._2).sum
        val largest =
          (maxAttackStringSize - sizeOn(str, 0) - repeats.map((m, size) => m.toLong.min(0) * size).sum) / growth
        if largest < p.start || sizeOn(str, largest.toInt) > maxAttackStringSize then return None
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
    val opts = Options(
      acceleration = fuzz.accelerationOnAttackOf(accelerationMode),
      needsHeatmap = true,
      limit = attackLimit,
      accelerationHitRatio = accelerationHitRatio
    )
    val heats = counts.map: count =>
      Interpreter.runWithTimeout(fuzz.program, str.copy(n = count).toUString, opts, incubationTimeout).heatmap
    val read = heats.flatMap(_.keys).toSet

    // A string without counts to compare has the parts reading more times than its characters as the growing ones.
    val growing =
      if heats.size == 1 then read.filter(heats.head(_) > sizeOn(str, counts.head))
      else read.filter(loc => heats.exists(_(loc) != heats.head(loc)))

    val loops = fuzz.program.locationsInLoops(growing, read)
    val hot = if loops.isEmpty then growing else loops

    def degreeOf(loc: SourceLocation): Int =
      val differences = Iterator.iterate(heats.map(_(loc).toLong))(ds => ds.zip(ds.tail).map((d1, d2) => d2 - d1))
      differences.take(heats.size).toSeq.lastIndexWhere(_.exists(_ != 0))

    val warm = (growing -- hot).filter: loc =>
      val degree = degreeOf(loc)
      val before = fuzz.program.locationsTo(Set(loc), read) & hot
      val next = fuzz.program.locationsNext(Set(loc), hot, read)
      before.forall(degreeOf(_) <= degree) && next.nonEmpty && next.forall(degreeOf(_) > degree)

    val cold = read -- hot -- warm

    def spots(locations: Set[SourceLocation], temperature: Hotspot.Temperature): Seq[Hotspot.Spot] =
      locations.toSeq.map(loc => Hotspot.Spot(loc.start, loc.end, temperature))

    Hotspot(spots(hot, Hotspot.Hot) ++ spots(warm, Hotspot.Warm) ++ spots(cold, Hotspot.Cold))
