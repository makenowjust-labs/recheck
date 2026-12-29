package codes.quine.labs.recheck
package repair

import scala.collection.mutable

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.fuzz.FuzzProgram
import codes.quine.labs.recheck.parameters.Parameters
import codes.quine.labs.recheck.vm.Interpreter
import codes.quine.labs.resyntax.charset.UString

/** RepairCache keeps what the searches of a repair know of the patterns by their sources, which does not depend on the
  * captures to keep: the scores, the steps on attack strings, the examples of the original pattern, and what the edited
  * ones extract from them.
  */
private[repair] final class RepairCache(params: Parameters):

  private val scores = mutable.Map.empty[(String, Boolean), Option[Score]]
  private val programs = mutable.Map.empty[String, FuzzProgram]
  private val steps = mutable.Map.empty[(String, UString), Long]
  private val examples = mutable.Map.empty[String, Seq[ExampleSet.Example]]
  private val extractions = mutable.Map.empty[String, ExampleSet.ExtractionCache]

  private val smallerFuzz = params.copy(
    maxIteration = (params.maxIteration / RepairCache.FuzzScale).max(1),
    maxInitialGenerationSize = (params.maxInitialGenerationSize / RepairCache.FuzzScale).max(1),
    maxGenerationSize = (params.maxGenerationSize / RepairCache.FuzzScale).max(1),
    attackTimeout = params.repairAttackTimeout
  )

  /** Scores the pattern with `params` as [[ReDoS.check]] does. */
  def checkedScoreOf(pattern: Repair.Pattern)(using ctx: Context): Option[Score] =
    scores.getOrElseUpdate((pattern.source, true), Score.of(pattern, params, None))

  /** Scores the pattern after an edit of the one with the score `before`, with the generations of the fuzz checker
    * [[RepairCache.FuzzScale]] times smaller and `params.repairAttackTimeout` for an attack.
    */
  def editedScoreOf(pattern: Repair.Pattern, before: Score)(using ctx: Context): Option[Score] =
    scores.getOrElseUpdate((pattern.source, false), Score.of(pattern, smallerFuzz, Some(before)))

  /** Returns the steps of the pattern on the attack string, up to [[RepairCache.ShortAttackLimit]]. */
  def stepsOf(pattern: Repair.Pattern, attack: UString)(using ctx: Context): Long =
    def run: Long =
      val fuzz = programs.getOrElseUpdate(pattern.source, FuzzProgram.from(pattern.ir))
      val options = Interpreter.Options(
        acceleration = fuzz.accelerationOnAttackOf(params.accelerationMode),
        limit = RepairCache.ShortAttackLimit,
        accelerationHitRatio = params.accelerationHitRatio
      )
      Interpreter.run(fuzz.program, attack, options).steps

    steps.getOrElseUpdate((pattern.source, attack), run)

  def examplesOf(original: Repair.Pattern)(using ctx: Context): Seq[ExampleSet.Example] =
    def make: Seq[ExampleSet.Example] =
      ExampleSet.of(
        original.ir,
        original.repeated,
        maxBackReferenceStrings = params.maxBackReferenceStrings,
        maxDFASize = params.maxDFASize,
        maxNFASize = params.maxNFASize
      )

    examples.getOrElseUpdate(original.source, make)

  /** Returns the extractor of the pattern, which does not run it again on an example of another test. */
  def extractorOf(pattern: Repair.Pattern)(using ctx: Context): ExampleSet.Extractor =
    ExampleSet.Extractor(
      pattern.ir,
      pattern.repeated,
      extractions.getOrElseUpdate(pattern.source, mutable.Map.empty)
    )

private[repair] object RepairCache:

  /** How many times smaller the generations of the fuzz checker are while the repair scores the edits. */
  val FuzzScale = 4

  /** The limit of the steps of a run that compares two patterns. */
  val ShortAttackLimit = 100000
