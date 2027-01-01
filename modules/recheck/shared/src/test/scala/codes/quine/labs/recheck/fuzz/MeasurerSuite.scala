package codes.quine.labs.recheck
package fuzz

import scala.concurrent.duration.Duration

import codes.quine.labs.recheck.fuzz.Measurer.Measurement
import codes.quine.labs.recheck.parameters.Parameters
import codes.quine.labs.resyntax.charset.UString

class MeasurerSuite extends munit.FunSuite with FuzzHelper:

  test("Measurer.boundedWidthOf"):
    def boundedWidthOf(source: String, flags: String = ""): Int = Measurer.boundedWidthOf(parse(source, flags).node)
    assertEquals(boundedWidthOf("abc"), 3)
    assertEquals(boundedWidthOf("ab|cde"), 3)
    // A repetition without the largest count iterates the least times, or once.
    assertEquals(boundedWidthOf("a*b+c?"), 3)
    assertEquals(boundedWidthOf("a{3}b{2,5}c{4,}"), 12)
    assertEquals(boundedWidthOf("(?:ab{3}){2}"), 8)
    // A class of strings is as wide as its longest string.
    assertEquals(boundedWidthOf("[\\q{abc|d}]e", "v"), 4)

  test("Measurer#candidateOf"):
    val ir = parse("^(?:b*b*$|(?:c|c)*$)")
    val measurer = measurerOf(ir, runnerOf(ir))
    assertEquals(measurer.candidateOf(repeatOf('b', 1), false).map(c => degreeOf(c.measurement)), Some(2))
    // A string whose steps grow linearly is not a candidate.
    val linear = FString(1000, IndexedSeq(FString.Repeat(0, 1), FString.Wrap('x')))
    assertEquals(measurer.candidateOf(linear, false), None)
    // A string without repetitions is a candidate if its run stops.
    val constant = FString(UString.from(Seq.fill(40)('c'.toInt) :+ '!'.toInt))
    assertEquals(measurer.candidateOf(constant, false), None)
    assertEquals(measurer.candidateOf(constant, true).map(c => degreeOf(c.measurement)), Some(-1))

  test("Measurer#candidateOf: a string whose run stops without the growth on the first counts"):
    // The steps grow on the counts beyond the bounded width of the pattern only, which the first counts are not.
    val ir = parse("^(?:a{300}a*a*)?$")
    val measurer = measurerOf(ir, runnerOf(ir))
    assertEquals(measurer.candidateOf(repeatOf('a', 1000), false), None)
    assertEquals(measurer.candidateOf(repeatOf('a', 1000), true).map(c => degreeOf(c.measurement)), Some(2))

  test("Measurer#remeasure"):
    val ir = parse("^(?:(?:c|c)*$|(?:a|a|a|a){8}$)")
    val measurer = measurerOf(ir, runnerOf(ir))
    def remeasure(c: Char): Option[Measurement] =
      val candidate = Candidate(repeatOf(c, 1), Measurement(Growth.Exponential, 1, 10, true))
      measurer.remeasure(candidate).map(_.measurement)

    assertEquals(remeasure('c').map(degreeOf), Some(-1))
    // The steps grow exponentially only up to the count, which the larger limit tells.
    assertEquals(remeasure('a'), None)
    // The growth without a run that stops, and the one of a string without repetitions, are not measured again.
    val ended = Candidate(repeatOf('a', 1), Measurement(Growth.Exponential, 1, 10, false))
    assertEquals(measurer.remeasure(ended), Some(ended))
    val constant = Candidate(FString(UString('a')), Measurement.ofConstant(1))
    assertEquals(measurer.remeasure(constant), Some(constant))

  test("Measurer#measure"):
    import Parameters.*
    def measure(
        source: String,
        c: Char,
        limit: Int = DefaultIncubationLimit,
        to: Int = Int.MaxValue,
        maxExtraDegree: Int = DefaultMaxExtraDegree
    ): Option[Measurement] =
      val ir = parse(source)
      val runner = runnerOf(ir)
      measurerOf(ir, runner, maxExtraDegree)
        .measure(repeatOf(c, 1), 1, to, runner.acceleration, limit = limit, timeout = Duration.Inf)

    // The fewest counts tell the growth.
    assertEquals(measure("^a*$", 'a').map(m => (degreeOf(m), m.first, m.last, m.stops)), Some((1, 1, 4, false)))
    assertEquals(measure("^b*b*$", 'b').map(m => (degreeOf(m), m.first, m.last, m.stops)), Some((2, 1, 5, false)))
    assertEquals(measure("^(?:c|c)*$", 'c').map(m => (degreeOf(m), m.first, m.stops)), Some((-1, 1, false)))
    // A run that stops tells the exponential growth.
    assertEquals(measure("^(?:c|c)*$", 'c', limit = 100).map(m => (degreeOf(m), m.stops)), Some((-1, true)))
    // The steps are a polynomial on every second count when a loop reads the repeated part twice.
    assertEquals(
      measure("^(?:dd)*(?:dd)*$", 'd').map(_.growth).collect { case p: Growth.Polynomial => (p.degree, p.stride) },
      Some((2, 2))
    )
    // A polynomial of a degree above `maxDegree` plus `maxExtraDegree` is taken for the exponential growth.
    assertEquals(measure("^a*a*a*a*a*$", 'a').map(degreeOf), Some(5))
    assertEquals(measure("^a*a*a*a*a*$", 'a', maxExtraDegree = 0).map(degreeOf), Some(-1))
    // The counts above `to` do not run.
    assertEquals(measure("^b*b*$", 'b', to = 4), None)

  test("Measurer#measureBelow"):
    val ir = parse("^b*b*$")
    val measurement = measurerOf(ir, runnerOf(ir)).measureBelow(repeatOf('b', 100))
    assertEquals(measurement.map(m => (degreeOf(m), m.first, m.last)), Some((2, 91, 95)))
