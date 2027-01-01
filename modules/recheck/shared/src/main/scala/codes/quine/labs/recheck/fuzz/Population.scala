package codes.quine.labs.recheck
package fuzz

import scala.collection.mutable
import scala.concurrent.duration.Duration

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.fuzz.Generation.Trace
import codes.quine.labs.recheck.vm.Interpreter.CoverageItem
import codes.quine.labs.recheck.vm.Interpreter.Result
import codes.quine.labs.recheck.vm.Interpreter.Status
import codes.quine.labs.resyntax.charset.UString

/** Population executes strings from a generation to make the next one, and collects the candidates of the attacks.
  *
  * `inputs` are the strings executed in the check, and `failedFingerprints` are the ones to run no attack from (see
  * [[Attacker.failedFingerprints]]), which the populations of the check share.
  */
private[fuzz] final class Population(
    gen: Generation,
    runner: VMRunner,
    measurer: Measurer,
    inputs: mutable.Set[UString],
    failedFingerprints: mutable.Set[FString.Fingerprint],
    isAvoided: FString => Boolean,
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

  /** The strings whose steps grow more than linearly, one for each fingerprint whose attacks have not failed. */
  val candidates: mutable.LinkedHashMap[FString.Fingerprint, Candidate] = mutable.LinkedHashMap.empty

  /** What the runs of the traces cover. */
  private val covered: mutable.Set[CoverageItem] = mutable.Set.from(gen.covered)

  /** The minimum rate of the traces. */
  private var minRate: Double = gen.minRate

  /** Whether the candidates are as many as `maxAttackCandidates`, where no more string is executed. */
  def isFull: Boolean = candidates.size >= maxAttackCandidates

  /** Executes the string and adds its result, and a candidate of an attack if its steps grow more than linearly. */
  def execute(raw: FString): Unit =
    if isFull then return
    val str = raw.normalize
    if str.countRepeat >= maxDegree || !str.admitsAnyRepeatCount(runner.fuzz.alphabet.unitMode) then return

    val input = str.toUString
    if input.length >= maxGeneStringSize then return

    var stops = false
    var reachesNew = false
    if inputs.add(input) then
      val result = runner.resultOf(
        input,
        runner.acceleration,
        needsCoverage = true,
        limit = incubationLimit,
        timeout = incubationTimeout
      )
      stops = result.status == Status.Limit || result.status == Status.Timeout
      reachesNew = !result.coverage.subsetOf(covered)
      addTrace(str, input, result)

    if str.isConstant && !stops then
      if reachesNew && !str.isEmpty then execute(FString(1, FString.Repeat(0, str.size) +: str.seq))
    else addCandidate(str, stops)

  /** Adds the trace of the result if it takes more steps for its size than some trace, or covers a new item. */
  private def addTrace(str: FString, input: UString, result: Result): Unit =
    val rate = if input.isEmpty then 0 else result.steps.toDouble / input.length
    val trace = Trace(str, rate, result.steps, result.coverage)
    if !traces.contains(trace) && (rate >= minRate || !result.coverage.subsetOf(covered)) then
      minRate = Math.min(rate, minRate)
      traces.add(trace)
      covered.addAll(result.coverage)

  /** Adds the candidate of the string if its steps grow more than linearly (see [[Measurer.candidateOf]]), unless its
    * fingerprint has one or no attack runs from the fingerprint.
    */
  private def addCandidate(str: FString, stops: Boolean): Unit =
    val fingerprint = str.fingerprint
    if failedFingerprints.contains(fingerprint) then return
    measurer.candidateOf(str, stops) match
      case Some(candidate) if !candidates.contains(fingerprint) =>
        ctx.log:
          s"""|fuzz: candidate (growth: ${candidate.measurement.growth.show})
              |  string: $str""".stripMargin
        candidates(fingerprint) = candidate
      case None if stops => failedFingerprints.add(fingerprint)
      case _             => ()

  /** Converts this to [[Generation]], in which strings with an avoided attack rank last. */
  def toGeneration: Generation =
    val ranked = traces.toIndexedSeq.sortBy(t => (isAvoided(t.str), -t.rate)).slice(0, maxGenerationSize)
    Generation(ranked.map(_.rate).minOption.getOrElse(0.0), ranked, ranked.iterator.flatMap(_.coverage).toSet)
