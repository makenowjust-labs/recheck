package codes.quine.labs.recheck
package fuzz

import scala.collection.mutable

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.parameters.AlphabetRepresentative

/** Booster makes the growth of candidates steeper before their attacks, by adding characters and repetitions to their
  * strings.
  */
private[fuzz] final class Booster(
    fuzz: FuzzProgram,
    measurer: Measurer,
    attackBound: AttackBound,
    // Parameters:
    alphabetRepresentative: AlphabetRepresentative,
    incubationLimit: Int,
    maxBoostIteration: Int,
    maxDegree: Int
)(using ctx: Context):

  import ctx.*

  /** The fingerprints of the candidates that [[boost]] tried. */
  private val boostedFingerprints: mutable.Set[FString.Fingerprint] = mutable.Set.empty

  /** Boosts the candidate by adding a character or a repetition to its string again and again, while the growth gets
    * steeper, and returns the steepest one, or `None` if none is steeper.
    */
  def boost(candidate: Candidate): Option[Candidate] = interrupt:
    if maxBoostIteration <= 0 || !boostedFingerprints.add(candidate.str.fingerprint) then return None

    var best = reduce(candidate)
    var continues = true
    var iteration = 0
    while continues && iteration < maxBoostIteration && best.degree < attackBound.maxTriedDegree do
      // The first of the steepest ones, for the same result on each run.
      val next =
        additionsOf(best.str).iterator.flatMap(measure).foldLeft(best)((x, y) => if y.degree > x.degree then y else x)
      continues = next ne best
      best = if continues then reduce(next) else best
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

  /** Measures the growth of the string, and returns the candidate of it if its steps grow more than linearly. */
  private def measure(str: FString): Option[Candidate] =
    Option
      .when(str.countRepeat < maxDegree && str.admitsAnyRepeatCount(fuzz.alphabet.unitMode))(str)
      .flatMap(measurer.measureFirst(_, incubationLimit))
      .filter(_.growth.isSuperLinear)
      .map(Candidate(str, _))
      // A run that stops tells nothing of the growth until it is measured with the larger limit.
      .flatMap: candidate =>
        if attackBound.triesExponential then measurer.remeasure(candidate)
        else Option.unless(candidate.measurement.stops)(candidate)

  /** Removes the repetitions that the growth does not need from the string of the candidate, which may keep an addition
    * from boosting it (e.g. `<` repeated in `<{n}0{n}` for `\s*<\w+[^>]+>`, where only the last `<` goes on).
    */
  private def reduce(candidate: Candidate): Candidate =
    val positions = candidate.str.seq.indices.filter(candidate.str.seq(_).isInstanceOf[FString.Repeat]).reverse
    positions.foldLeft(candidate): (current, pos) =>
      measure(current.str.delete(pos, 1)).filter(_.degree >= current.degree).getOrElse(current)
