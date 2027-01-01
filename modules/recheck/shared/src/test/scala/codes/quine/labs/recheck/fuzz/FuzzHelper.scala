package codes.quine.labs.recheck
package fuzz

import codes.quine.labs.recheck.automaton.Complexity
import codes.quine.labs.recheck.automaton.Witness
import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.fuzz.Measurer.Measurement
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
  def runnerOf(ir: IRPattern): VMRunner = new VMRunner(
    FuzzProgram.from(ir),
    accelerationHitRatio = Parameters.DefaultAccelerationHitRatio,
    accelerationMode = Parameters.DefaultAccelerationMode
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
      incubationTimeout = DefaultIncubationTimeout,
      maxDegree = DefaultMaxDegree,
      maxExtraDegree = maxExtraDegree,
      maxIncubationBoundedWidth = DefaultMaxIncubationBoundedWidth
    )

  /** Builds an attacker of the pattern. */
  def attackerOf(
      ir: IRPattern,
      runtimeAttacker: Option[RuntimeAttacker] = None,
      upperBound: Option[Seq[Complexity.Vulnerable[UChar]]] = None,
      maxAttackStringSize: Int = Parameters.DefaultMaxAttackStringSize,
      maxBoostIteration: Int = Parameters.DefaultMaxBoostIteration
  ): Attacker =
    import Parameters.*
    val runner = runnerOf(ir)
    new Attacker(
      ir,
      runner,
      measurerOf(ir, runner),
      runtimeAttacker.getOrElse(runtimeAttackerOf(ir)),
      upperBound,
      alphabetRepresentative = DefaultAlphabetRepresentative,
      attackLimit = DefaultAttackLimit,
      attackTimeout = DefaultAttackTimeout,
      boundedWidthRatio = DefaultBoundedWidthRatio,
      exponentialAttackLimit = DefaultExponentialAttackLimit,
      incubationLimit = DefaultIncubationLimit,
      incubationTimeout = DefaultIncubationTimeout,
      maxAttackStringSize = maxAttackStringSize,
      maxBoostIteration = maxBoostIteration,
      maxDegree = DefaultMaxDegree,
      maxGeneStringSize = DefaultMaxGeneStringSize
    )

  /** A witness of `^a*$` for the upper bounds in the tests. */
  val witness: Witness[UChar] = Witness(Seq((Seq.empty, Seq('a'))), Seq('!'))

  /** A string of `n` repetitions of the character, followed by `!`. */
  def repeatOf(c: Char, n: Int): FString =
    FString(n, IndexedSeq(FString.Repeat(0, 1), FString.Wrap(c), FString.Wrap('!')))

  /** The degree of the polynomial growth, or `-1` for the exponential one. */
  def degreeOf(measurement: Measurement): Int = measurement.growth match
    case p: Growth.Polynomial => p.degree
    case Growth.Exponential   => -1
