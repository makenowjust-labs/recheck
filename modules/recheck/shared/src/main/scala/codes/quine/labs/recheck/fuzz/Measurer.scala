package codes.quine.labs.recheck
package fuzz

import scala.concurrent.duration.Duration

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.fuzz.Measurer.*
import codes.quine.labs.recheck.vm.Interpreter.Acceleration
import codes.quine.labs.resyntax.ir.IRNode
import codes.quine.labs.resyntax.ir.IRNodeData
import codes.quine.labs.resyntax.ir.IRPattern
import codes.quine.labs.resyntax.ir.IRQuantifier

/** Measurer types and utilities. */
private[fuzz] object Measurer:

  /** Measurement is the growth of the steps of a string on its repeat counts from `first` to `last`, with whether a run
    * stopped on the next one.
    */
  final case class Measurement(growth: Growth, first: Int, last: Int, stops: Boolean)

  object Measurement:

    /** Returns the measurement of a string without repetitions, whose run stops on its own repeat count. */
    def ofConstant(n: Int): Measurement = Measurement(Growth.Exponential, n, n - 1, true)

  /** Returns the bounded width of the node, the largest width of what it matches when each repetition without the
    * largest count iterates the least times.
    */
  def boundedWidthOf(node: IRNode): Int =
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

/** Measurer measures how the steps of strings grow on their repeat counts. */
private[fuzz] final class Measurer(
    ir: IRPattern,
    runner: VMRunner,
    // Parameters:
    attackLimit: Int,
    exponentialAttackLimit: Int,
    incubationLimit: Int,
    incubationTimeout: Duration,
    maxDegree: Int,
    maxExtraDegree: Int,
    maxIncubationBoundedWidth: Int
)(using ctx: Context):

  import ctx.*

  /** The bounded width of the pattern (see [[Measurer.boundedWidthOf]]). */
  val boundedWidth: Int = boundedWidthOf(ir.node)

  /** The largest degree of the polynomial growth that a measurement tells from the exponential one. */
  private val measuredDegree: Int = maxDegree + maxExtraDegree

  /** The step limit of the runs that measure a growth again, or confirm it, beyond `incubationLimit`. */
  val measurementLimit: Int =
    Math.min(attackLimit.min(exponentialAttackLimit).toDouble, incubationLimit * Math.pow(2, maxDegree + 1)).toInt

  /** Returns the candidate of the string if its steps grow more than linearly, where `stops` tells whether its run
    * stopped on the limit or the timeout.
    */
  def candidateOf(str: FString, stops: Boolean): Option[Candidate] =
    val measurement =
      if str.isConstant then Option.when(stops)(Measurement.ofConstant(str.n))
      else
        measureFirst(str, incubationLimit)
          .filter(_.growth.isSuperLinear)
          .orElse(Option.when(stops)(str).flatMap(measureBelow).filter(_.growth.isSuperLinear))
    measurement.map(Candidate(str, _))

  /** Measures the growth of a candidate again with the larger limit if a run stopped on measuring it, and returns the
    * candidate with it, or `None` if the steps do not grow more than linearly.
    */
  def remeasure(candidate: Candidate): Option[Candidate] =
    if !candidate.measurement.stops || candidate.str.isConstant then Some(candidate)
    else
      measureFirst(candidate.str, measurementLimit)
        .filter(_.growth.isSuperLinear)
        .map(measurement => candidate.copy(measurement = measurement))

  /** Returns the candidate to attack from a string that did not run, where one without repetitions is taken as its run
    * stops, which the attack confirms.
    */
  def candidateToAttack(str: FString): Option[Candidate] = candidateOf(str, str.isConstant).flatMap(remeasure)

  /** Measures the growth of the steps of the string on its first repeat counts, or on the first ones beyond the bounded
    * width of the pattern up to `maxIncubationBoundedWidth` if they tell none.
    */
  def measureFirst(str: FString, /* Parameters: */ limit: Int): Option[Measurement] =
    def measureFrom(count: Int): Option[Measurement] =
      measure(str, count, Int.MaxValue, runner.acceleration, limit = limit, timeout = incubationTimeout)
    measureFrom(1).orElse:
      Option.when(boundedWidth <= maxIncubationBoundedWidth)(str.countBeyond(boundedWidth)).flatMap(measureFrom)

  /** Measures the growth of the steps of the string on the repeat counts up to the largest one whose run ends, from its
    * own.
    */
  def measureBelow(str: FString): Option[Measurement] = interrupt:
    def stopsOn(count: Int): Boolean =
      runner.run(str.copy(n = count), runner.acceleration, limit = measurementLimit, timeout = incubationTimeout).stops
    var count = str.n
    while count > 1 && stopsOn(count) do count /= 2
    val from = (count - measuredDegree - 2).max(1)
    measure(str, from, count, runner.acceleration, limit = measurementLimit, timeout = incubationTimeout)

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
        val run = runner.run(str.copy(n = count), acceleration, limit = limit, timeout = timeout)
        if run.stops then return Some(Measurement(Growth.Exponential, start, count - stride, true))
        window.addOne(run.steps)
        size += 1
        Growth.of(start, stride, window.result(), measuredDegree) match
          case Some(growth) => return Some(Measurement(growth, start, count, false))
          case None         => count += stride
      None

    Iterator((from, 1), (from + 1, 1), (from, 2)).flatMap(measureOn(_, _)).nextOption()
