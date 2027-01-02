package codes.quine.labs.recheck
package fuzz

import scala.collection.mutable
import scala.concurrent.duration.Duration

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.fuzz.Generation.Trace
import codes.quine.labs.recheck.vm.Interpreter.CoverageItem
import codes.quine.labs.recheck.vm.Interpreter.Result
import codes.quine.labs.resyntax.charset.UChar
import codes.quine.labs.resyntax.charset.UString

/** Population executes strings from a generation to make the next one, and collects the candidates of the attacks.
  *
  * `inputs` are the strings executed in the check, which its populations share.
  */
private[fuzz] final class Population(
    gen: Generation,
    runner: VMRunner,
    measurer: Measurer,
    attacker: Attacker,
    inputs: mutable.Set[UString],
    // Parameters:
    incubationLimit: Int,
    incubationTimeout: Duration,
    maxAttackCandidates: Int,
    maxDegree: Int,
    maxGeneStringSize: Int,
    maxGenerationSize: Int
)(using ctx: Context):

  /** The traces of the executed strings. */
  val traces: mutable.Set[Trace] = mutable.Set.from(gen.traces)

  /** The strings whose steps grow more than linearly, one for each fingerprint that the attacker does not exclude. */
  val candidates: mutable.LinkedHashMap[FString.Fingerprint, Candidate] = mutable.LinkedHashMap.empty

  /** The repeated parts of each candidate. */
  private val candidateParts: mutable.Set[Seq[IndexedSeq[UChar]]] = mutable.Set.empty

  /** What the runs of the traces cover. */
  private val covered: mutable.Set[CoverageItem] = mutable.Set.from(gen.covered)

  /** The minimum rate of the traces. */
  private var minRate: Double = gen.minRate

  /** Whether the candidates have as many kinds of repeated parts as `maxAttackCandidates`, where no more string is
    * executed.
    */
  def isFull: Boolean = candidateParts.size >= maxAttackCandidates

  /** Executes the string and adds its result, and a candidate of an attack if its steps grow more than linearly. It
    * returns whether the string ran, which it does not if it ran before or is not for the search.
    */
  def execute(raw: FString): Boolean =
    if isFull then return false
    val str = raw.normalize
    if str.countRepeat >= maxDegree || !str.admitsAnyRepeatCount(runner.fuzz.alphabet.unitMode) then return false

    val input = str.toUString
    if input.length >= maxGeneStringSize then return false

    var stops = false
    var reachesNew = false
    val isNew = inputs.add(input)
    if isNew then
      val result = runner.resultOf(
        input,
        runner.acceleration,
        needsCoverage = true,
        limit = incubationLimit,
        timeout = incubationTimeout
      )
      stops = result.stops
      reachesNew = !result.coverage.subsetOf(covered)
      addTrace(str, input, result)

    if str.isConstant && !stops then
      if reachesNew && !str.isEmpty then execute(FString(1, FString.Repeat(0, str.size) +: str.seq))
    else addCandidate(str, stops)
    isNew

  /** Adds the trace of the result if it takes more steps for its size than some trace, or covers a new item. */
  private def addTrace(str: FString, input: UString, result: Result): Unit =
    val rate = if input.isEmpty then 0 else result.steps.toDouble / input.length
    val trace = Trace(str, rate, result.steps, result.coverage)
    if !traces.contains(trace) && (rate >= minRate || !result.coverage.subsetOf(covered)) then
      minRate = Math.min(rate, minRate)
      traces.add(trace)
      covered.addAll(result.coverage)

  /** Adds the candidate of the string if its steps grow more than linearly (see [[Measurer.candidateOf]]), unless its
    * fingerprint has one or the attacker excludes it.
    */
  private def addCandidate(str: FString, stops: Boolean): Unit =
    if attacker.isExcluded(str) then return

    val fingerprint = str.fingerprint
    measurer.candidateOf(str, stops) match
      case Some(candidate) if !candidates.contains(fingerprint) =>
        ctx.log:
          s"""|fuzz: candidate (growth: ${candidate.measurement.growth.show})
              |  string: $str""".stripMargin
        candidates(fingerprint) = candidate
        candidateParts.add(fingerprint.repeatedParts)
      case None if stops => attacker.exclude(str)
      case _             => ()

  /** Converts this to [[Generation]] of the traces of the highest rates, in which strings with an avoided attack rank
    * last. The shortest strings covering what those traces do not take the place of the last ones that cover nothing
    * alone.
    */
  def toGeneration: Generation =
    val avoided = traces.iterator.map(_.str).filter(attacker.isAvoided).toSet
    val ranked = traces.toIndexedSeq.sortBy(t => (avoided.contains(t.str), -t.rate))
    val (fastest, others) = ranked.splitAt(maxGenerationSize)
    val kept = mutable.Set.from(fastest.iterator.flatMap(_.coverage))
    val covering = others
      .sortBy(t => (avoided.contains(t.str), t.str.size))
      .filter: t =>
        val coversNew = !t.coverage.subsetOf(kept)
        kept.addAll(t.coverage)
        coversNew

    // The numbers of the traces that cover each item.
    val counts = mutable.Map.from((fastest ++ covering).flatMap(_.coverage).groupMapReduce(identity)(_ => 1)(_ + _))
    var excess = fastest.size + covering.size - maxGenerationSize
    val remaining = fastest.reverse
      .filter: t =>
        val isReplaced = excess > 0 && t.coverage.forall(counts(_) > 1)
        if isReplaced then
          excess -= 1
          t.coverage.foreach(counts(_) -= 1)
        !isReplaced
      .reverse
    val next = remaining ++ covering.take(maxGenerationSize - remaining.size)
    Generation(fastest.map(_.rate).minOption.getOrElse(0.0), next, next.iterator.flatMap(_.coverage).toSet)
