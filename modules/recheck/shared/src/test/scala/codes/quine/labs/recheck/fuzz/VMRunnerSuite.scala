package codes.quine.labs.recheck
package fuzz

import codes.quine.labs.recheck.fuzz.VMRunner.Run
import codes.quine.labs.recheck.parameters.Parameters
import codes.quine.labs.recheck.vm.Interpreter.Status

class VMRunnerSuite extends munit.FunSuite with FuzzHelper:

  test("VMRunner#run"):
    import Parameters.*
    val runner = runnerOf(parse("^b*b*$"))
    def run(str: FString, limit: Int = DefaultIncubationLimit): Run =
      runner.run(str, runner.acceleration, limit = limit, timeout = DefaultIncubationTimeout)

    assertEquals(run(repeatOf('b', 3)), Run(9, 22, false))
    assertEquals(run(repeatOf('b', 3), limit = 5).stops, true)
    assertEquals(run(repeatOf('b', 4)), Run(14, 28, false))
    // A run is remembered by its arguments.
    val run3 = run(repeatOf('b', 3))
    assert(run(repeatOf('b', 3)) eq run3)

  test("VMRunner#maxStepsOf"):
    import Parameters.*
    val runner = runnerOf(parse("^b*b*$"))
    for (n, limit) <- Seq((3, DefaultIncubationLimit), (4, DefaultIncubationLimit), (5, 5)) do
      runner.run(repeatOf('b', n), runner.acceleration, limit = limit, timeout = DefaultIncubationTimeout)
    // The run that stops does not count, whatever the repeat count of the string is.
    assertEquals(runner.maxStepsOf(repeatOf('b', 1)), 14)

  test("VMRunner#resultOf"):
    import Parameters.*
    val runner = runnerOf(parse("^b*b*$"))
    val input = repeatOf('b', 3).toUString
    val plain =
      runner.resultOf(input, runner.acceleration, limit = DefaultIncubationLimit, timeout = DefaultIncubationTimeout)
    assertEquals((plain.status, plain.steps), (Status.Fail, 9))
    assert(plain.coverage.isEmpty && plain.heatmap.isEmpty && plain.loops.isEmpty && plain.failedPoints.isEmpty)
    val detailed = runner.resultOf(
      input,
      runner.acceleration,
      needsLoopAnalysis = true,
      needsFailedPoints = true,
      needsCoverage = true,
      needsHeatmap = true,
      limit = DefaultIncubationLimit,
      timeout = DefaultIncubationTimeout
    )
    assert(detailed.coverage.nonEmpty && detailed.heatmap.nonEmpty)
    assert(detailed.loops.nonEmpty && detailed.failedPoints.nonEmpty)
