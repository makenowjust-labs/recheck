package codes.quine.labs.recheck
package fuzz

import scala.collection.mutable
import scala.concurrent.duration.*

import codes.quine.labs.recheck.diagnostics.RuntimeAttack
import codes.quine.labs.recheck.diagnostics.RuntimeAttackResult
import codes.quine.labs.recheck.fuzz.Generation.Trace
import codes.quine.labs.recheck.parameters.Parameters
import codes.quine.labs.recheck.vm.Interpreter.CoverageItem
import codes.quine.labs.recheck.vm.Interpreter.CoverageLocation
import codes.quine.labs.resyntax.charset.UString

class PopulationSuite extends munit.FunSuite with FuzzHelper:

  /** Builds a population of the pattern with the default parameters, except the given ones. */
  def populationOf(
      source: String,
      flags: String = "",
      gen: Generation = Generation.empty,
      attacker: Option[Attacker] = None,
      inputs: mutable.Set[UString] = mutable.Set.empty,
      maxGenerationSize: Int = Parameters.DefaultMaxGenerationSize
  ): Population =
    import Parameters.*
    val ir = parse(source, flags)
    val runner = runnerOf(ir)
    new Population(
      gen,
      runner,
      measurerOf(ir, runner),
      attacker.getOrElse(attackerOf(ir)),
      inputs,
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
    val pop = populationOf("^(?:[a-z]|[a-z])*$", inputs = inputs)
    val max = Parameters.DefaultMaxAttackCandidates
    val strs = (0 to max).map: k =>
      FString(30, IndexedSeq(FString.Repeat(0, 1), FString.Wrap('a' + k), FString.Wrap('!')))
    // The same fingerprint is one candidate.
    assert(pop.execute(strs(0)))
    assert(!pop.execute(strs(0)))
    pop.execute(strs(0).copy(n = 31))
    pop.execute(strs(0).copy(seq = FString.Repeat(2, 1) +: strs(0).seq.tail))
    // The candidates of the same repeated parts count once, and no string runs after `maxAttackCandidates` of them.
    val sameParts = strs(0).copy(seq = strs(0).seq.init :+ FString.Wrap('?'))
    pop.execute(sameParts)
    assertEquals(candidatesOf(pop, strs.take(max - 1)*).size, max)
    assert(!pop.isFull)
    assertEquals(candidatesOf(pop, strs*).map(_._1), strs(0) +: sameParts +: strs.slice(1, max))
    assertEquals(inputs.size, max + 3)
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

  test("Population#execute: the excluded strings"):
    val source = "^(?:a|a)*$"
    val attacker = attackerOf(parse(source))
    attacker.exclude(repeatOf('a', 1))
    assertEquals(candidatesOf(populationOf(source, attacker = Some(attacker)), repeatOf('a', 30)), Seq.empty)
    // The run stops for the steps on each character, though they grow linearly.
    val linearSource = s"^(?:${"(?=a)" * 20}a)*$$"
    val linearAttacker = attackerOf(parse(linearSource))
    val linear = populationOf(linearSource, attacker = Some(linearAttacker))
    assertEquals(candidatesOf(linear, repeatOf('a', 10)), Seq.empty)
    assert(!linearAttacker.isExcluded(repeatOf('a', 1)))
    assertEquals(candidatesOf(linear, repeatOf('a', 2000)), Seq.empty)
    assert(linearAttacker.isExcluded(repeatOf('a', 1)))

  test("Population#toGeneration: the shortest strings covering what the fastest ones do not"):
    val items = Seq(true, false).map(CoverageItem(CoverageLocation(0, Vector.empty), _))
    def trace(n: Int, rate: Double, covered: CoverageItem): Trace =
      Trace(FString(UString.from(Seq.fill(n)('a'.toInt))), rate, 0, Set(covered))
    val fast = Seq(trace(1, 5.0, items(0)), trace(2, 4.0, items(0)), trace(3, 3.0, items(0)))
    val slow = Seq(trace(5, 2.0, items(1)), trace(4, 1.0, items(1)))
    val gen = Generation(0, (fast ++ slow).toIndexedSeq, items.toSet)
    def next(maxGenerationSize: Int): Generation =
      populationOf("^a*$", gen = gen, maxGenerationSize = maxGenerationSize).toGeneration
    assertEquals(next(3), Generation(3.0, IndexedSeq(fast(0), fast(1), slow(1)), items.toSet))
    // The fastest ones cover everything.
    assertEquals(next(4), Generation(2.0, (fast :+ slow(0)).toIndexedSeq, items.toSet))

  test("Population#toGeneration: the strings covering what no other one does remain"):
    val items = (0 to 2).map(k => CoverageItem(CoverageLocation(k, Vector.empty), true))
    def trace(n: Int, covered: CoverageItem*): Trace =
      Trace(FString(UString.from(Seq.fill(n)('a'.toInt))), 10.0 - n, 0, covered.toSet)
    def next(traces: Trace*): Seq[Trace] =
      val gen = Generation(0, traces.toIndexedSeq, items.toSet)
      populationOf("^a*$", gen = gen, maxGenerationSize = 3).toGeneration.traces

    val (common, alone, covering) =
      (Seq(trace(1, items(0)), trace(2, items(0))), trace(3, items(1)), trace(4, items(2)))
    assertEquals(next(common :+ alone :+ covering*), Seq(common(0), alone, covering))
    // The fastest ones remain when each of them covers something alone.
    val fastest = items.zipWithIndex.map((item, k) => trace(k + 1, item))
    val other = CoverageItem(CoverageLocation(3, Vector.empty), true)
    assertEquals(next(fastest :+ trace(4, other)*), fastest)

  test("Population#toGeneration: strings with an avoided attack rank last"):
    val source = "^(a|a)*$"
    val ir = parse(source)
    val finish = Some(RuntimeAttack("node v0", 1.second, RuntimeAttackResult.Finish(1.millis)))
    val attacker = attackerOf(ir, Some(runtimeAttackerOf(ir, _ => finish)))
    val strs = Seq(1, 2, 3).map(repeatOf('a', _))
    val traces = strs.zip(Seq(3.0, 2.0, 1.0)).map((s, rate) => Trace(s, rate, 0, Set.empty)).toIndexedSeq
    def generationOf(traces: IndexedSeq[Trace]): Generation =
      val gen = Generation(0, traces, Set.empty)
      populationOf(source, gen = gen, attacker = Some(attacker), maxGenerationSize = 2).toGeneration
    assertEquals(generationOf(traces), Generation(2, traces.take(2), Set.empty))
    assertEquals(measuredCandidateOf(ir, strs(0)).flatMap(attacker.attack), None)
    assertEquals(generationOf(traces), Generation(1, traces.drop(1), Set.empty))
    // A string with an avoided attack remains when the generation has room.
    assertEquals(generationOf(traces.take(1)).traces, traces.take(1))
    assertEquals(generationOf(IndexedSeq.empty), Generation.empty)
