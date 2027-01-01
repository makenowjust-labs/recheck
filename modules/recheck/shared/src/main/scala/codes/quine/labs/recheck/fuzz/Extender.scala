package codes.quine.labs.recheck
package fuzz

import scala.annotation.tailrec
import scala.collection.mutable
import scala.concurrent.duration.Duration

import codes.quine.labs.recheck.automaton.StepBound
import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.fuzz.FString.FChar
import codes.quine.labs.recheck.fuzz.Measurer.Measurement
import codes.quine.labs.recheck.parameters.AlphabetRepresentative
import codes.quine.labs.recheck.vm.Interpreter.Acceleration
import codes.quine.labs.resyntax.ir.IRPattern

/** Extender extends the strings of candidates whose attacks fail by adding characters while their steps increase, for
  * the patterns whose parts need separate counts (e.g. `a` 21 times and `b` 22 times for `^(?:a|a){21}b{25}$`).
  */
private[fuzz] final class Extender(
    ir: IRPattern,
    runner: VMRunner,
    // Parameters:
    alphabetRepresentative: AlphabetRepresentative,
    attackTimeout: Duration,
    exponentialAttackLimit: Int,
    maxAttackStringSize: Int,
    maxBoostRounds: Int,
    maxExtensionVMIteration: Int,
    maxGeneStringSize: Int,
    maxRuntimeAttackStringSize: Int
)(using ctx: Context):

  import ctx.*

  private type Chars = IndexedSeq[FChar]

  /** The maximum size of the extended strings. */
  private val maxSize: Int = (maxGeneStringSize - 1).min(maxAttackStringSize).min(maxRuntimeAttackStringSize)

  /** The characters to add. */
  private val chars: Seq[FChar] =
    runner.fuzz.alphabet.pairs.map((set, _) => FString.Wrap(alphabetRepresentative.of(set))).distinct

  /** Whether some string may be extended, where the runs without the memoization take too long to try many strings. */
  private lazy val isExtendable: Boolean =
    maxBoostRounds > 0 && runner.accelerationOnAttack != Acceleration.Off &&
      StepBound.mayReach(ir, exponentialAttackLimit, maxGeneStringSize = maxGeneStringSize)

  /** The reduced strings that [[extend]] started from. */
  private val started: mutable.Set[Chars] = mutable.Set.empty

  /** The strings that the current extension ran. */
  private val extensionRuns: mutable.Set[Chars] = mutable.Set.empty

  /** The iterations of the VM on [[extensionRuns]]. */
  private var iterations: Long = 0

  /** Extends the string of the candidate growing exponentially to a string without repetitions whose steps reach the
    * limit, or returns `None` if it finds none, it gives up over `maxExtensionVMIteration`, or it started from the same
    * string before.
    */
  def extend(candidate: Candidate): Option[Candidate] = interrupt:
    if !isExtendable || candidate.measurement.growth != Growth.Exponential then return None

    extensionRuns.clear()
    iterations = 0
    val str = FString(candidate.str.copy(n = candidate.nextCount).toUString).seq
    val start = reduce(str, IndexedSeq.empty)
    if !started.add(start) then return None

    log(s"fuzz: extend ${FString(1, start)}")
    // The match may succeed without the last character, which takes few steps (e.g. on `b` for `(?:bb)*b$`).
    extendFrom(start, IndexedSeq.empty, str.takeRight(1), maxBoostRounds)
      .map(extended => Candidate(FString(1, extended), Measurement.ofConstant(1)))

  /** Returns the steps on the string, which are 0 if it cannot be an attack, or if it is new once the extension gives
    * up.
    */
  private def stepsOf(seq: Chars): Long = interrupt:
    val str = FString(1, seq)
    val givesUp = iterations > maxExtensionVMIteration && !extensionRuns.contains(seq)
    if givesUp || seq.size > maxSize || !str.admitsAnyRepeatCount(ir.unitMode) then 0
    else
      val run = runner.run(str, runner.accelerationOnAttack, limit = exponentialAttackLimit, timeout = attackTimeout)
      if extensionRuns.add(seq) then iterations += run.iterations
      if run.stops then Long.MaxValue else run.steps

  /** Extends the string before the suffix, which becomes `nextSuffix` once no addition increases the steps. */
  @tailrec
  private def extendFrom(str: Chars, suffix: Chars, nextSuffix: Chars, rounds: Int): Option[Chars] =
    if stepsOf(str ++ suffix) >= exponentialAttackLimit then Some(str ++ suffix)
    else if rounds <= 0 then None
    else
      add(str, suffix) match
        case Some(added)            => extendFrom(added, suffix, nextSuffix, rounds - 1)
        case None if suffix.isEmpty => extendFrom(str, nextSuffix, nextSuffix, rounds - 1)
        case None                   => None

  /** Adds the character that increases the steps the most, and the copies of the characters before it. */
  private def add(str: Chars, suffix: Chars): Option[Chars] =
    val additions = for pos <- 0 to str.size; c <- chars yield (str.patch(pos, Seq(c), 0), pos + 1)
    val (added, pos) = additions.maxBy((str, _) => stepsOf(str ++ suffix))
    Option.when(stepsOf(added ++ suffix) > stepsOf(str ++ suffix)):
      reduce((1 to pos).iterator.map(copy(added, suffix, pos, _)).maxBy(str => stepsOf(str ++ suffix)), suffix)

  /** Adds the copies of the `size` characters before the position, as many as they increase the steps. */
  private def copy(str: Chars, suffix: Chars, pos: Int, size: Int): Chars =
    val part = str.slice(pos - size, pos)
    var current = str

    def addCopies(count: Int): Boolean =
      val next = current.patch(pos, IndexedSeq.fill(count)(part).flatten, 0)
      val increases = stepsOf(next ++ suffix) > stepsOf(current ++ suffix)
      if increases then current = next
      increases

    var count = 1
    while addCopies(count) do count *= 2
    while count > 1 do
      count /= 2
      addCopies(count)
    current

  /** Removes the parts that the steps do not need, from the larger ones. */
  private def reduce(str: Chars, suffix: Chars): Chars =
    var current = str
    var steps = stepsOf(str ++ suffix)
    var size = str.size
    while size > 1 do
      size = (size + 1) / 2
      var pos = 0
      while pos < current.size do
        val next = current.patch(pos, Seq.empty, size)
        val nextSteps = stepsOf(next ++ suffix)
        if nextSteps >= steps then
          current = next
          steps = nextSteps
        else pos += size
    current
