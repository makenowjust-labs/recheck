package codes.quine.labs.recheck
package fuzz

import scala.concurrent.duration.Duration

import codes.quine.labs.recheck.automaton.Complexity
import codes.quine.labs.recheck.automaton.Witness
import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.fuzz.Measurer.Measurement
import codes.quine.labs.recheck.parameters.AccelerationMode
import codes.quine.labs.recheck.parameters.Parameters
import codes.quine.labs.recheck.verification.RuntimeAttacker
import codes.quine.labs.recheck.verification.RuntimeAttackerHelper
import codes.quine.labs.resyntax.charset.UChar
import codes.quine.labs.resyntax.dialect.Dialect
import codes.quine.labs.resyntax.ir.IRPattern

/** FuzzHelper provides the parts of the fuzz checker with the default parameters, except the given ones. */
trait FuzzHelper extends RuntimeAttackerHelper:
  self: munit.FunSuite =>

  /** A default context. */
  given ctx: Context = Context()

  /** Parses the pattern of JavaScript. */
  def parse(source: String, flags: String = ""): IRPattern = ReDoS.parse(source, flags, Dialect.JavaScript()).ir

  /** Builds a runner of the pattern. */
  def runnerOf(
      ir: IRPattern,
      accelerationMode: AccelerationMode = Parameters.DefaultAccelerationMode
  ): VMRunner = new VMRunner(
    FuzzProgram.from(ir),
    accelerationHitRatio = Parameters.DefaultAccelerationHitRatio,
    accelerationMode = accelerationMode
  )

  /** Builds a measurer of the pattern. */
  def measurerOf(
      ir: IRPattern,
      runner: VMRunner,
      maxExtraDegree: Int = Parameters.DefaultMaxExtraDegree
  ): Measurer =
    import Parameters.*
    new Measurer(
      ir,
      runner,
      attackLimit = DefaultAttackLimit,
      exponentialAttackLimit = DefaultExponentialAttackLimit,
      incubationLimit = DefaultIncubationLimit,
      incubationTimeout = Duration.Inf,
      maxDegree = DefaultMaxDegree,
      maxExtraDegree = maxExtraDegree,
      maxIncubationBoundedWidth = DefaultMaxIncubationBoundedWidth
    )

  /** Checks the upper bound of the pattern. */
  def upperBoundOf(ir: IRPattern, maxInitialGenerationSize: Int = 100): Option[Seq[Complexity.Vulnerable[UChar]]] =
    import Parameters.*
    UpperBoundChecker.check(
      ir,
      alphabetRepresentative = DefaultAlphabetRepresentative,
      attackLimit = DefaultAttackLimit,
      exponentialAttackLimit = DefaultExponentialAttackLimit,
      maxGeneStringSize = DefaultMaxGeneStringSize,
      maxInitialGenerationSize = maxInitialGenerationSize,
      maxNFASize = DefaultMaxNFASize,
      maxRepeatCount = DefaultMaxRepeatCount
    )

  /** Builds a seeder of the pattern under the upper bound. */
  def seederOf(
      ir: IRPattern,
      runner: VMRunner,
      upperBound: Option[Seq[Complexity.Vulnerable[UChar]]] = None,
      maxInitialGenerationSize: Int = Parameters.DefaultMaxInitialGenerationSize
  )(using ctx: Context): Seeder =
    import Parameters.*
    new Seeder(
      ir,
      runner,
      upperBound,
      alphabetRepresentative = DefaultAlphabetRepresentative,
      dynamicSeedingLimit = DefaultDynamicSeedingLimit,
      dynamicSeedingTimeout = Duration.Inf,
      incubationLimit = DefaultIncubationLimit,
      incubationTimeout = Duration.Inf,
      maxDegree = DefaultMaxDegree,
      maxGeneStringSize = DefaultMaxGeneStringSize,
      maxInitialGenerationSize = maxInitialGenerationSize,
      maxNFASize = DefaultMaxNFASize,
      maxSimpleRepeatCount = DefaultMaxSimpleRepeatCount
    )

  /** Builds a booster of the candidates. */
  def boosterOf(
      measurer: Measurer,
      fuzz: FuzzProgram,
      attackBound: AttackBound = AttackBound.of(None, Parameters.DefaultMaxDegree),
      maxBoostRounds: Int = Parameters.DefaultMaxBoostRounds
  ): Booster =
    import Parameters.*
    new Booster(
      fuzz,
      measurer,
      attackBound,
      alphabetRepresentative = DefaultAlphabetRepresentative,
      incubationLimit = DefaultIncubationLimit,
      maxBoostRounds = maxBoostRounds,
      maxDegree = DefaultMaxDegree
    )

  /** Builds an attacker of the pattern. */
  def attackerOf(
      ir: IRPattern,
      runtimeAttacker: Option[RuntimeAttacker] = None,
      runner: Option[VMRunner] = None,
      attackBound: AttackBound = AttackBound.of(None, Parameters.DefaultMaxDegree),
      maxAttackStringSize: Int = Parameters.DefaultMaxAttackStringSize
  ): Attacker =
    import Parameters.*
    val attackRunner = runner.getOrElse(runnerOf(ir))
    new Attacker(
      ir,
      attackRunner,
      measurerOf(ir, attackRunner),
      runtimeAttacker.getOrElse(runtimeAttackerOf(ir)),
      attackBound,
      alphabetRepresentative = DefaultAlphabetRepresentative,
      attackLimit = DefaultAttackLimit,
      attackTimeout = Duration.Inf,
      boundedWidthRatio = DefaultBoundedWidthRatio,
      exponentialAttackLimit = DefaultExponentialAttackLimit,
      incubationTimeout = Duration.Inf,
      maxAttackStringSize = maxAttackStringSize,
      maxBoostRounds = DefaultMaxBoostRounds,
      maxExtensionVMIteration = DefaultMaxExtensionVMIteration,
      maxGeneStringSize = DefaultMaxGeneStringSize
    )

  /** Measures the growth of the string on the pattern. */
  def measure(ir: IRPattern, str: FString): Measurement =
    measurerOf(ir, runnerOf(ir)).measureFirst(str, Parameters.DefaultIncubationLimit).get

  /** The candidate of the string, whose run does not stop, if its steps on the pattern grow more than linearly. */
  def measuredCandidateOf(ir: IRPattern, str: FString): Option[Candidate] =
    measurerOf(ir, runnerOf(ir)).candidateOf(str, false)

  /** A witness of `^a*$` for the upper bounds in the tests. */
  val witness: Witness[UChar] = Witness(Seq((Seq.empty, Seq('a'))), Seq('!'))

  /** A string of `n` repetitions of the character, followed by `!`. */
  def repeatOf(c: Char, n: Int): FString =
    FString(n, IndexedSeq(FString.Repeat(0, 1), FString.Wrap(c), FString.Wrap('!')))

  /** The degree of the polynomial growth, or `-1` for the exponential one. */
  def degreeOf(measurement: Measurement): Int = measurement.growth match
    case p: Growth.Polynomial => p.degree
    case Growth.Exponential   => -1
