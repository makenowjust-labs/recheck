package codes.quine.labs.recheck
package fuzz

import scala.collection.mutable
import scala.concurrent.duration.Duration

import codes.quine.labs.recheck.fuzz.Generation.Trace
import codes.quine.labs.recheck.parameters.Parameters
import codes.quine.labs.resyntax.charset.UString

class PopulationSuite extends munit.FunSuite with FuzzHelper:

  /** Builds a population of the pattern with the default parameters, except the given ones. */
  def populationOf(
      source: String,
      flags: String = "",
      gen: Generation = Generation.empty,
      inputs: mutable.Set[UString] = mutable.Set.empty,
      failedFingerprints: mutable.Set[FString.Fingerprint] = mutable.Set.empty,
      isAvoided: FString => Boolean = _ => false,
      maxGenerationSize: Int = Parameters.DefaultMaxGenerationSize
  ): Population =
    import Parameters.*
    val ir = parse(source, flags)
    val runner = runnerOf(ir)
    new Population(
      gen,
      runner,
      measurerOf(ir, runner),
      inputs,
      failedFingerprints,
      isAvoided,
      incubationLimit = DefaultIncubationLimit,
      incubationTimeout = Duration.Inf,
      maxAttackCandidates = DefaultMaxAttackCandidates,
      maxDegree = DefaultMaxDegree,
      maxGeneStringSize = DefaultMaxGeneStringSize,
      maxGenerationSize = maxGenerationSize
    )

  /** The strings and the degrees of the candidates after executing the strings. */
  def candidatesOf(pop: Population, strs: FString*): Seq[(FString, Int)] =
    strs.foreach(pop.execute)
    pop.candidates.values.map(c => (c.str, degreeOf(c.measurement))).toSeq

  test("Population#execute: strings that some repeat count makes no string of the mode"):
    val source = "^[\\uD800-\\uDBFF]*[\\uDC00-\\uDFFF]*$"
    val (high, low) = (FString.Wrap(0xd800), FString.Wrap(0xdc00))
    // A high surrogate followed by a low surrogate is one code point in `UTF16CodePoint`, so the string is discarded.
    for seq <- Seq(
        IndexedSeq(high, low),
        IndexedSeq(high, FString.Repeat(0, 1), low),
        IndexedSeq(FString.Repeat(0, 2), low, high)
      )
    do
      val inputs = mutable.Set.empty[UString]
      populationOf(source, "u", inputs = inputs).execute(FString(1, seq))
      assertEquals(inputs.toSet, Set.empty, seq)
    val inputs = mutable.Set.empty[UString]
    populationOf(source, "u", inputs = inputs).execute(FString(1, IndexedSeq(low, high)))
    assertEquals(inputs.toSet, Set(UString(0xdc00, 0xd800)))

  test("Population#execute: candidates"):
    val inputs = mutable.Set.empty[UString]
    val pop = populationOf("^(?:a|a)*$", inputs = inputs)
    val max = Parameters.DefaultMaxAttackCandidates
    val strs = (1 to max + 1).map: k =>
      FString(30, IndexedSeq(FString.Repeat(0, 1), FString.Wrap('a'), FString.Wrap('a' + k)))
    // The same fingerprint is one candidate, and no string runs after `maxAttackCandidates` candidates.
    pop.execute(strs(0))
    pop.execute(strs(0).copy(n = 31))
    pop.execute(strs(0).copy(seq = FString.Repeat(2, 1) +: strs(0).seq.tail))
    assert(!pop.isFull)
    assertEquals(candidatesOf(pop, strs*).map(_._1), strs.take(max))
    assertEquals(inputs.size, max + 2)
    assert(pop.isFull)

  test("Population#execute: the growth of the steps"):
    val seq = repeatOf('a', 1).seq
    // A string of a few steps is a candidate when its steps grow more than linearly.
    val inputs = mutable.Set.empty[UString]
    val quadratic = populationOf("^a*a*$", inputs = inputs)
    assertEquals(candidatesOf(quadratic, FString(1, seq)), Seq((FString(1, seq), 2)))
    assertEquals(inputs.toSet, Set(UString('a', '!')))
    assertEquals(candidatesOf(populationOf("^a*$"), FString(1, seq), FString(1000, seq)), Seq.empty)
    // The growth is measured even after the run of the input.
    val pop = populationOf("^a*a*$")
    assertEquals(
      candidatesOf(pop, FString(UString('a', '!')), FString(1, seq), FString(3, seq)),
      Seq((FString(1, seq), 2))
    )

  test("Population#execute: a string whose run stops without the growth on the first counts"):
    // The steps grow on the counts beyond the bounded width of the pattern only, which the first counts are not.
    val pop = populationOf("^(?:a{300}a*a*)?$")
    assertEquals(candidatesOf(pop, repeatOf('a', 1)), Seq.empty)
    assertEquals(candidatesOf(pop, repeatOf('a', 1000)), Seq((repeatOf('a', 1000), 2)))

  test("Population#execute: a string reaching a new coverage item repeats as a whole"):
    val pop = populationOf("foo.+bar")
    val str = FString(UString('f', 'o', 'o', 'x', 'x'))
    val whole = FString(1, FString.Repeat(0, 5) +: str.seq)
    assertEquals(candidatesOf(pop, str).map(_._1), Seq(whole))
    // The string reaches no new coverage item.
    assertEquals(candidatesOf(pop, FString(UString('f', 'o', 'o', 'x', 'x', 'x'))).map(_._1), Seq(whole))

  test("Population#execute: the fingerprints to run no attack from"):
    val str = repeatOf('a', 30)
    val pop = populationOf("^(?:a|a)*$", failedFingerprints = mutable.Set(str.fingerprint))
    assertEquals(candidatesOf(pop, str), Seq.empty)
    // The run stops for the steps on each character, though they grow linearly.
    val failed = mutable.Set.empty[FString.Fingerprint]
    val linear = populationOf(s"^(?:${"(?=a)" * 20}a)*$$", failedFingerprints = failed)
    assertEquals(candidatesOf(linear, repeatOf('a', 10)), Seq.empty)
    assertEquals(failed.toSet, Set.empty)
    assertEquals(candidatesOf(linear, repeatOf('a', 2000)), Seq.empty)
    assertEquals(failed.toSet, Set(repeatOf('a', 1).fingerprint))

  test("Population#toGeneration: strings with an avoided attack rank last"):
    val strs = Seq(1, 2, 3).map(n => FString(n, IndexedSeq(FString.Repeat(0, 1), FString.Wrap('a'))))
    val traces = strs.zip(Seq(3.0, 2.0, 1.0)).map((s, rate) => Trace(s, rate, 0, Set.empty)).toIndexedSeq
    def generationOf(traces: IndexedSeq[Trace]): Generation =
      val gen = Generation(0, traces, Set.empty)
      populationOf("^(a|a)*$", gen = gen, isAvoided = _ == strs(0), maxGenerationSize = 2).toGeneration
    assertEquals(generationOf(traces), Generation(1, traces.drop(1), Set.empty))
    // A string with an avoided attack remains when the generation has room.
    assertEquals(generationOf(traces.take(1)).traces, traces.take(1))
    assertEquals(generationOf(IndexedSeq.empty), Generation.empty)
