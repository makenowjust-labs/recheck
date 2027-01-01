package codes.quine.labs.recheck.fuzz

import scala.concurrent.duration.Duration

import codes.quine.labs.recheck.automaton.Complexity
import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.parameters.AlphabetRepresentative
import codes.quine.labs.resyntax.charset.UChar
import codes.quine.labs.resyntax.ir.IRPattern

/** Seeder computes the seeds of the initial generation, the ones of the witnesses of the upper bound first. */
private[fuzz] final class Seeder(
    ir: IRPattern,
    runner: VMRunner,
    upperBound: Option[Seq[Complexity.Vulnerable[UChar]]],
    // Parameters:
    alphabetRepresentative: AlphabetRepresentative,
    dynamicSeedingLimit: Int,
    dynamicSeedingTimeout: Duration,
    incubationLimit: Int,
    incubationTimeout: Duration,
    maxDegree: Int,
    maxGeneStringSize: Int,
    maxInitialGenerationSize: Int,
    maxNFASize: Int,
    maxSimpleRepeatCount: Int
)(using ctx: Context):

  import ctx.*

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

  /** Computes the seeds of the analyses of the pattern (see [[StaticSeeder]] and [[DynamicSeeder]]), which fill the
    * initial generation after the ones of the witnesses.
    */
  def analysisSeed(witnessSeed: Seq[FString]): Seq[FString] = interrupt:
    if witnessSeed.size >= maxInitialGenerationSize then return Seq.empty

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
    val analysisSeed =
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
    val seed = analysisSeed.distinct.diff(witnessSeed).take(maxInitialGenerationSize - witnessSeed.size)

    log(s"""|fuzz: seeding finish
            |  size: ${witnessSeed.size + seed.size}""".stripMargin)
    seed
