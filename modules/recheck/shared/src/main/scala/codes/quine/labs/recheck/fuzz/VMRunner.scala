package codes.quine.labs.recheck
package fuzz

import scala.collection.mutable
import scala.concurrent.duration.Duration

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.fuzz.VMRunner.*
import codes.quine.labs.recheck.parameters.AccelerationMode
import codes.quine.labs.recheck.vm.Interpreter
import codes.quine.labs.recheck.vm.Interpreter.Acceleration
import codes.quine.labs.recheck.vm.Interpreter.Options
import codes.quine.labs.recheck.vm.Interpreter.Status
import codes.quine.labs.resyntax.charset.UString

/** VMRunner types. */
private[fuzz] object VMRunner:

  /** Run is the steps and the iterations of a run, with whether it stopped on the limit or the timeout. */
  final case class Run(steps: Int, iterations: Int, stops: Boolean)

/** VMRunner runs the program of a pattern on the VM, and remembers the steps on each string, for one check. */
private[fuzz] final class VMRunner(
    val fuzz: FuzzProgram,
    // Parameters:
    val accelerationHitRatio: Double,
    val accelerationMode: AccelerationMode
)(using ctx: Context):

  /** The acceleration of the runs, except the ones that confirm an attack string. */
  val acceleration: Acceleration = fuzz.accelerationOf(accelerationMode)

  /** The acceleration of the runs that confirm an attack string. */
  val accelerationOnAttack: Acceleration = fuzz.accelerationOnAttackOf(accelerationMode)

  /** The runs of [[run]] on the sequence of each string, by its repeat count and the other arguments. */
  private val runs: mutable.Map[IndexedSeq[FString.FChar], mutable.Map[(Int, Acceleration, Int, Duration), Run]] =
    mutable.Map.empty

  /** Runs the program on the string, unless it ran with the same arguments before. */
  def run(str: FString, acceleration: Acceleration, /* Parameters: */ limit: Int, timeout: Duration): Run =
    runs
      .getOrElseUpdate(str.seq, mutable.Map.empty)
      .getOrElseUpdate(
        (str.n, acceleration, limit, timeout), {
          val result = resultOf(str.toUString, acceleration, limit = limit, timeout = timeout)
          val stops = result.status == Status.Limit || result.status == Status.Timeout
          Run(result.steps, result.iterations, stops)
        }
      )

  /** Returns the most steps of the runs of [[run]] that end on the sequence of the string, which has some. */
  def maxStepsOf(str: FString): Int = runs(str.seq).values.filterNot(_.stops).map(_.steps).max

  /** Runs the program on the input, and returns the whole result, which is not remembered. */
  def resultOf(
      input: UString,
      acceleration: Acceleration,
      needsLoopAnalysis: Boolean = false,
      needsFailedPoints: Boolean = false,
      needsCoverage: Boolean = false,
      needsHeatmap: Boolean = false,
      // Parameters:
      limit: Int,
      timeout: Duration
  ): Interpreter.Result =
    val opts = Options(
      acceleration = acceleration,
      needsLoopAnalysis = needsLoopAnalysis,
      needsFailedPoints = needsFailedPoints,
      needsCoverage = needsCoverage,
      needsHeatmap = needsHeatmap,
      limit = limit,
      accelerationHitRatio = accelerationHitRatio
    )
    Interpreter.runWithTimeout(fuzz.program, input, opts, timeout)
