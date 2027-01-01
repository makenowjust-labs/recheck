package codes.quine.labs.recheck
package fuzz

import scala.concurrent.duration.*

import codes.quine.labs.recheck.automaton.Complexity
import codes.quine.labs.recheck.automaton.Witness
import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.diagnostics.AttackComplexity
import codes.quine.labs.recheck.diagnostics.AttackPattern
import codes.quine.labs.recheck.diagnostics.Hotspot
import codes.quine.labs.recheck.diagnostics.RuntimeAttack
import codes.quine.labs.recheck.diagnostics.RuntimeAttackResult
import codes.quine.labs.recheck.fuzz.Attacker.Candidate
import codes.quine.labs.recheck.fuzz.Attacker.Measurement
import codes.quine.labs.recheck.parameters.Parameters
import codes.quine.labs.recheck.verification.RuntimeAttackerHelper
import codes.quine.labs.resyntax.charset.UChar
import codes.quine.labs.resyntax.charset.UString
import codes.quine.labs.resyntax.dialect.Dialect
import codes.quine.labs.resyntax.ir.IRPattern

class AttackerSuite extends munit.FunSuite with RuntimeAttackerHelper:

  /** A default context. */
  given ctx: Context = Context()

  /** Builds an attacker of the pattern with the default parameters, except the given ones. */
  def attackerOf(
      ir: IRPattern,
      upperBound: Option[Seq[Complexity.Vulnerable[UChar]]] = None,
      maxExtraDegree: Int = Parameters.DefaultMaxExtraDegree,
      maxAttackStringSize: Int = Parameters.DefaultMaxAttackStringSize,
      maxBoostIteration: Int = Parameters.DefaultMaxBoostIteration,
      execute: AttackPattern => Option[RuntimeAttack] = _ => None
  ): Attacker =
    import Parameters.*
    new Attacker(
      ir,
      FuzzProgram.from(ir),
      runtimeAttackerOf(ir, execute),
      upperBound,
      accelerationHitRatio = DefaultAccelerationHitRatio,
      accelerationMode = DefaultAccelerationMode,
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
      maxExtraDegree = maxExtraDegree,
      maxGeneStringSize = DefaultMaxGeneStringSize,
      maxIncubationBoundedWidth = DefaultMaxIncubationBoundedWidth
    )

  /** A witness of `^a*$` for the upper bounds in the tests. */
  val witness: Witness[UChar] = Witness(Seq((Seq.empty, Seq('a'))), Seq('!'))

  test("Attacker#triesExponential"):
    val ir = ReDoS.parse("^a*$", "", Dialect.JavaScript()).ir
    assert(attackerOf(ir).triesExponential)
    assert(attackerOf(ir, Some(Seq(Complexity.Exponential(witness)))).triesExponential)
    assert(!attackerOf(ir, Some(Seq(Complexity.Polynomial(2, witness)))).triesExponential)

  test("Attacker#maxTriedDegree"):
    val ir = ReDoS.parse("^a*$", "", Dialect.JavaScript()).ir
    def maxTriedDegree(upperBound: Option[Seq[Complexity.Vulnerable[UChar]]]): Int =
      attackerOf(ir, upperBound).maxTriedDegree

    assertEquals(maxTriedDegree(None), Parameters.DefaultMaxDegree)
    assertEquals(maxTriedDegree(Some(Seq(Complexity.Exponential(witness)))), Parameters.DefaultMaxDegree)
    assertEquals(maxTriedDegree(Some(Seq(Complexity.Polynomial(3, witness), Complexity.Polynomial(2, witness)))), 3)
    assertEquals(
      maxTriedDegree(Some(Seq(Complexity.Polynomial(Parameters.DefaultMaxDegree + 1, witness)))),
      Parameters.DefaultMaxDegree
    )

  /** A string of `n` repetitions of the character, followed by `!`. */
  def repeatOf(c: Char, n: Int): FString =
    FString(n, IndexedSeq(FString.Repeat(0, 1), FString.Wrap(c), FString.Wrap('!')))

  /** The degree of the polynomial growth, or `-1` for the exponential one. */
  def degreeOf(measurement: Measurement): Int = measurement.growth match
    case p: Growth.Polynomial => p.degree
    case Growth.Exponential   => -1

  test("Attacker.boundedWidthOf"):
    def boundedWidthOf(source: String, flags: String = ""): Int =
      Attacker.boundedWidthOf(ReDoS.parse(source, flags, Dialect.JavaScript()).ir.node)
    assertEquals(boundedWidthOf("abc"), 3)
    assertEquals(boundedWidthOf("ab|cde"), 3)
    // A repetition without the largest count iterates the least times, or once.
    assertEquals(boundedWidthOf("a*b+c?"), 3)
    assertEquals(boundedWidthOf("a{3}b{2,5}c{4,}"), 12)
    assertEquals(boundedWidthOf("(?:ab{3}){2}"), 8)
    // A class of strings is as wide as its longest string.
    assertEquals(boundedWidthOf("[\\q{abc|d}]e", "v"), 4)

  test("Attacker#stepsOn"):
    import Parameters.*
    val attacker = attackerOf(ReDoS.parse("^b*b*$", "", Dialect.JavaScript()).ir)
    def stepsOn(str: FString, limit: Int): Option[Long] =
      attacker.stepsOn(str, 3, attacker.fuzz.accelerationOf(DefaultAccelerationMode), limit, DefaultIncubationTimeout)

    assertEquals(stepsOn(repeatOf('b', 1), DefaultIncubationLimit), Some(9L))
    // A run that stops on the limit has no steps.
    assertEquals(stepsOn(repeatOf('b', 1), 5), None)
    // A run is remembered by its arguments, whatever the repeat count of the string is.
    assertEquals(stepsOn(repeatOf('b', 100), DefaultIncubationLimit), Some(9L))
    assertEquals(attacker.runs.values.map(_.size).toSeq, Seq(2))

  test("Attacker#measure"):
    import Parameters.*
    val ir = ReDoS.parse("^(?:a*$|b*b*$|(?:c|c)*$|(?:dd)*(?:dd)*$)", "", Dialect.JavaScript()).ir
    val attacker = attackerOf(ir)
    def measureBy(attacker: Attacker, c: Char, limit: Int, to: Int): Option[Measurement] =
      val acceleration = attacker.fuzz.accelerationOf(DefaultAccelerationMode)
      attacker.measure(repeatOf(c, 1), 1, to, acceleration, limit, DefaultIncubationTimeout)

    def measure(c: Char, limit: Int = DefaultIncubationLimit, to: Int = Int.MaxValue): Option[Measurement] =
      measureBy(attacker, c, limit, to)

    // The fewest counts tell the growth.
    assertEquals(measure('a').map(m => (degreeOf(m), m.first, m.last, m.stops)), Some((1, 1, 4, false)))
    assertEquals(measure('b').map(m => (degreeOf(m), m.first, m.last, m.stops)), Some((2, 1, 5, false)))
    assertEquals(measure('c').map(m => (degreeOf(m), m.first, m.stops)), Some((-1, 1, false)))
    // A run that stops tells the exponential growth.
    assertEquals(measure('c', limit = 100).map(m => (degreeOf(m), m.stops)), Some((-1, true)))
    // The steps are a polynomial on every second count when a loop reads the repeated part twice.
    assertEquals(measure('d').map(_.growth).collect { case p: Growth.Polynomial => (p.degree, p.stride) }, Some((2, 2)))
    // A polynomial of a degree above `maxDegree` plus `maxExtraDegree` is taken for the exponential growth.
    val quintic = ReDoS.parse("^a*a*a*a*a*$", "", Dialect.JavaScript()).ir
    def degreeWith(maxExtraDegree: Int): Option[Int] =
      val attacker = attackerOf(quintic, maxExtraDegree = maxExtraDegree)
      measureBy(attacker, 'a', DefaultIncubationLimit, Int.MaxValue).map(degreeOf)
    assertEquals(degreeWith(DefaultMaxExtraDegree), Some(5))
    assertEquals(degreeWith(0), Some(-1))
    // The counts above `to` do not run.
    assertEquals(measure('b', to = 4), None)

  test("Attacker#measureBelow"):
    val attacker = attackerOf(ReDoS.parse("^b*b*$", "", Dialect.JavaScript()).ir)
    assertEquals(attacker.measureBelow(repeatOf('b', 100)).map(m => (degreeOf(m), m.first, m.last)), Some((2, 91, 95)))

  test("Attacker#confirm"):
    def confirm(source: String, str: FString): Option[Int] =
      val attacker = attackerOf(ReDoS.parse(source, "", Dialect.JavaScript()).ir)
      attacker.measureFirst(str, Parameters.DefaultIncubationLimit).flatMap(attacker.confirm(str, _)).map(degreeOf)

    assertEquals(confirm("^b*b*$", repeatOf('b', 1)), Some(2))
    assertEquals(confirm("^(?:c|c)*$", repeatOf('c', 1)), Some(-1))
    // The steps grow quadratically up to 100 characters, and linearly on longer strings (#1310).
    assertEquals(confirm("^.*?=[^&]{100}", FString(1, IndexedSeq(FString.Repeat(0, 1), FString.Wrap('=')))), None)
    assertEquals(confirm("[a-z0-9]{100,}", FString(1, IndexedSeq(FString.Repeat(0, 1), FString.Wrap('a')))), None)
    // The growth beyond the bounded width is the one of the attack.
    assertEquals(confirm("^(?:b{0,20}c|b*b*b*$)", repeatOf('b', 1)), Some(3))
    // The steps grow quadratically until the twelfth copy, on which the match succeeds, though the copies are longer
    // than twice the bounded width before it.
    val copies = FString(1, FString.Repeat(0, 6) +: "00000;".map(c => FString.Wrap(c.toInt)))
    assertEquals(confirm("(?:\\d+;){12}", copies), None)
    assertEquals(confirm("^(?:\\d+;)*(?:\\d+;)*$", FString(1, copies.seq :+ FString.Wrap('!'))), Some(2))
    // The steps cannot reach the limit of the polynomial growth.
    val bounded = attackerOf(ReDoS.parse("^b{0,500}b{0,500}b{0,500}$", "", Dialect.JavaScript()).ir)
    val cubic = bounded.measureFirst(repeatOf('b', 1), Parameters.DefaultIncubationLimit).get
    assertEquals(degreeOf(cubic), 3)
    assertEquals(bounded.confirm(repeatOf('b', 1), cubic), None)
    assertEquals(bounded.runs.values.flatMap(_.keys).map(_._1).max, cubic.last)
    // A string without repetitions is confirmed if its run stops.
    val exponential = attackerOf(ReDoS.parse("^(?:c|c)*$", "", Dialect.JavaScript()).ir)
    val measurement = Measurement(Growth.Exponential, 1, 0, true)
    assertEquals(
      exponential.confirm(FString(UString.from(Seq.fill(40)('c'.toInt) :+ '!'.toInt)), measurement),
      Some(measurement)
    )
    assertEquals(exponential.confirm(FString(UString('c', '!')), measurement), None)

  test("Attacker#attackCount"):
    val attacker = attackerOf(ReDoS.parse("^b*b*$", "", Dialect.JavaScript()).ir)
    val square = Growth.Polynomial(1, 1, Vector(1, 3, 2))
    // The least count of `n * n` steps reaching the limit.
    assertEquals(attacker.attackCount(repeatOf('b', 1), square), Some(38730))
    assertEquals(attacker.attackCount(repeatOf('b', 1), Growth.Exponential), Some(26))
    // The largest count within `maxAttackStringSize` when the steps do not reach the limit.
    val long = FString(1, FString.Repeat(0, 100) +: IndexedSeq.fill(100)(FString.Wrap('b')))
    assertEquals(attacker.attackCount(long, square), Some(3000))
    // No count when one copy of the repeated part is longer than `maxAttackStringSize`.
    val size = Parameters.DefaultMaxAttackStringSize + 1
    val tooLong = FString(1, FString.Repeat(0, size) +: IndexedSeq.fill(size)(FString.Wrap('b')))
    assertEquals(attacker.attackCount(tooLong, square), None)
    assertEquals(attacker.attackCount(tooLong, Growth.Exponential), None)
    // Nor when a string without repetitions is.
    val constant = FString(UString.from(Seq.fill(size)('b'.toInt)))
    assertEquals(attacker.attackCount(constant, Growth.Exponential), None)
    assertEquals(attacker.attackCount(FString(UString('b')), Growth.Exponential).isDefined, true)

  /** The candidates of the strings, whose runs do not stop. */
  def candidatesOf(attacker: Attacker, strs: FString*): Seq[Candidate] =
    strs.flatMap(attacker.candidateOf(_, false))

  test("Attacker#candidateOf"):
    val attacker = attackerOf(ReDoS.parse("^(?:b*b*$|(?:c|c)*$)", "", Dialect.JavaScript()).ir)
    assertEquals(candidatesOf(attacker, repeatOf('b', 1)).map(c => degreeOf(c.measurement)), Seq(2))
    // A string whose steps grow linearly is not a candidate.
    assertEquals(candidatesOf(attacker, FString(1000, IndexedSeq(FString.Repeat(0, 1), FString.Wrap('x')))), Seq.empty)
    // A string without repetitions is a candidate if its run stops.
    val constant = FString(UString.from(Seq.fill(40)('c'.toInt) :+ '!'.toInt))
    assertEquals(attacker.candidateOf(constant, false), None)
    assertEquals(attacker.candidateOf(constant, true).map(c => degreeOf(c.measurement)), Some(-1))

  test("Attacker#attack: the steepest candidate first"):
    val ir = ReDoS.parse("^(?:b*b*$|(?:c|c)*$)", "", Dialect.JavaScript()).ir
    val attacker = attackerOf(ir)
    val results = attacker.attack(candidatesOf(attacker, repeatOf('b', 1), repeatOf('c', 1)).iterator)
    assertEquals(results.next().complexity, AttackComplexity.Exponential(true))
    assertEquals(results.next().complexity, AttackComplexity.Polynomial(2, true))

  test("Attacker#attackDropped"):
    // The ways are `4^8` on `a` however many times it repeats, and `4^16` with `b` after it.
    val source = "^(?:(?:a|a|a|a){8}(?:b|b|b|b){8}|(?:c|c|c|c){8}(?:d|d|d|d){8})$"
    def attackDropped(attacker: Attacker, str: FString): Option[AttackComplexity] =
      assertEquals(attacker.ordered(candidatesOf(attacker, str)), Seq.empty)
      attacker.attackDropped().map(_.complexity)

    val attacker = attackerOf(ReDoS.parse(source, "", Dialect.JavaScript()).ir)
    assertEquals(attackDropped(attacker, repeatOf('a', 1)), Some(AttackComplexity.Exponential(true)))
    // Extending a candidate is tried once for the pattern.
    assertEquals(attackDropped(attacker, repeatOf('c', 1)), None)
    assertEquals(attackDropped(attackerOf(attacker.ir), repeatOf('c', 1)), Some(AttackComplexity.Exponential(true)))
    // A string longer than the bounded width is not extended.
    val long = FString(1, repeatOf('a', 1).seq ++ IndexedSeq.fill(32)(FString.Wrap('!')))
    assertEquals(attackDropped(attackerOf(attacker.ir), long), None)

  test("Attacker#attack: the dropped candidate after the others"):
    val ir = ReDoS.parse("^(?:(?:a|a|a|a){8}(?:b|b|b|b){8}$|c*c*$)", "", Dialect.JavaScript()).ir
    val attacker = attackerOf(ir)
    val results = attacker.attack(candidatesOf(attacker, repeatOf('a', 1), repeatOf('c', 1)).iterator)
    assertEquals(
      results.map(_.complexity).toSeq,
      Seq(AttackComplexity.Polynomial(2, true), AttackComplexity.Exponential(true))
    )

  test("Attacker#additionsOf"):
    val attacker = attackerOf(ReDoS.parse("^a*b$", "", Dialect.JavaScript()).ir)
    val seq = IndexedSeq(FString.Repeat(0, 1), FString.Wrap('a'))
    val additions = attacker.additionsOf(FString(5, seq))
    // A character and its repetition are added at the start and at the end of the repetition.
    assert(additions.contains(FString(1, FString.Wrap('b') +: seq)))
    assert(additions.contains(FString(1, seq :+ FString.Wrap('b'))))
    assert(additions.contains(FString(1, seq ++ IndexedSeq(FString.Repeat(0, 1), FString.Wrap('b')))))
    assertEquals(additions.size, 2 * 2 * attacker.fuzz.alphabet.pairs.size)

  test("Attacker#boost"):
    val attacker = attackerOf(ReDoS.parse("\\s*<(\\w+)(?:[^>]+)?>", "", Dialect.JavaScript()).ir)
    // The steps of `<{n}0{n}` grow quadratically, where only the last `<` goes on to `\w+`.
    val seq = IndexedSeq(FString.Repeat(0, 1), FString.Wrap('<'), FString.Repeat(0, 1), FString.Wrap('0'))
    val candidate = candidatesOf(attacker, FString(1, seq)).head
    assertEquals(degreeOf(candidate.measurement), 2)
    // Without the repetition of `<`, a repetition of a space before it makes the steps cubic.
    val boosted = attacker.boost(candidate).get
    assertEquals(degreeOf(boosted.measurement), 3)
    assertEquals(boosted.str.countRepeat, 2)
    // A fingerprint is boosted once.
    assertEquals(attacker.boost(candidate), None)
    // No candidate is boosted with `maxBoostIteration` of 0.
    val unboosted = attackerOf(attacker.ir, maxBoostIteration = 0)
    assertEquals(unboosted.boost(candidatesOf(unboosted, FString(1, seq)).head), None)

  test("Attacker#extend"):
    def extend(
        source: String,
        c: Char,
        upperBound: Option[Seq[Complexity.Vulnerable[UChar]]] = None,
        maxAttackStringSize: Int = Parameters.DefaultMaxAttackStringSize,
        maxBoostIteration: Int = Parameters.DefaultMaxBoostIteration
    ): Option[String] =
      val attacker = attackerOf(
        ReDoS.parse(source, "", Dialect.JavaScript()).ir,
        upperBound = upperBound,
        maxAttackStringSize = maxAttackStringSize,
        maxBoostIteration = maxBoostIteration
      )
      val candidate = Candidate(repeatOf(c, 1), Measurement(Growth.Exponential, 1, 10, true))
      val extended = attacker.extend(candidate)
      // A string is extended once.
      assertEquals(attacker.extend(candidate), None)
      extended.map(_.str.toUString.iterator.map(_.toChar).mkString)

    // The steps are `2^22 - 2` on `a`, and `2^21` on each `b`.
    assertEquals(extend("^(?:a|a){21}b{25}$", 'a'), Some("a" * 21 + "b" * 22))
    assertEquals(extend("^(?:a|a){21}(?:bc){12}$", 'a'), Some("a" * 21 + "bc" * 11))
    assertEquals(extend("^(?:a|a){21}(?=b{25}$)", 'a'), Some("a" * 21 + "b" * 22))
    // The steps grow exponentially up to the counts, even if the upper bound is polynomial.
    val polynomial = Some(Seq(Complexity.Polynomial(2, witness)))
    val alternatives = "^(?:a|a){21}b{25}$|^c{25}c{25}$"
    assertEquals(extend(alternatives, 'a', upperBound = polynomial), Some("a" * 21 + "b" * 22))
    // The string is within `maxAttackStringSize`.
    assertEquals(extend("^(?:a|a){21}b{25}$", 'a', maxAttackStringSize = 43), Some("a" * 21 + "b" * 22))
    assertEquals(extend("^(?:a|a){21}b{25}$", 'a', maxAttackStringSize = 42), None)
    // The steps cannot reach the limit.
    assertEquals(extend("^(?:a|a){20}b{20}$", 'a'), None)
    assertEquals(extend("^(?:a|a){21}b{25}$", 'a', maxBoostIteration = 0), None)
    // A string growing polynomially is not extended.
    val attacker = attackerOf(ReDoS.parse("^(?:a|a){21}b{25}$", "", Dialect.JavaScript()).ir)
    val quadratic = Measurement(Growth.Polynomial(1, 1, Vector(1, 3, 2)), 1, 10, false)
    assertEquals(attacker.extend(Candidate(repeatOf('a', 1), quadratic)), None)

  /** Runs the attack on the pattern `from` again on the pattern `to`, and returns the complexity. */
  def attackAgain(from: String, to: String, str: FString): Option[AttackComplexity] =
    val before = attackerOf(ReDoS.parse(from, "", Dialect.JavaScript()).ir)
    val attack = before.attack(candidatesOf(before, str).iterator).next()
    val after = attackerOf(ReDoS.parse(to, "", Dialect.JavaScript()).ir)
    Attacker
      .attackAgain(
        after.ir,
        after.fuzz,
        after.runtimeAttacker,
        attack.complexity,
        attack.attack,
        accelerationHitRatio = after.accelerationHitRatio,
        accelerationMode = after.accelerationMode,
        alphabetRepresentative = after.alphabetRepresentative,
        attackLimit = after.attackLimit,
        attackTimeout = after.attackTimeout,
        boundedWidthRatio = after.boundedWidthRatio,
        exponentialAttackLimit = after.exponentialAttackLimit,
        incubationLimit = after.incubationLimit,
        incubationTimeout = after.incubationTimeout,
        maxAttackStringSize = after.maxAttackStringSize,
        maxBoostIteration = after.maxBoostIteration,
        maxDegree = after.maxDegree,
        maxExtraDegree = after.maxExtraDegree,
        maxGeneStringSize = after.maxGeneStringSize,
        maxIncubationBoundedWidth = after.maxIncubationBoundedWidth
      )
      .map(_.complexity)

  test("Attacker.attackAgain: the same polynomial complexity"):
    assertEquals(attackAgain("^b*b*$", "^b+b*$", repeatOf('b', 1)), Some(AttackComplexity.Polynomial(2, true)))

  test("Attacker.attackAgain: the same exponential complexity"):
    assertEquals(attackAgain("^(?:c|c)*$", "^(?:c|c)+$", repeatOf('c', 1)), Some(AttackComplexity.Exponential(true)))

  test("Attacker.attackAgain: a worse complexity"):
    assertEquals(attackAgain("^b*b*$", "^b*b*b*$", repeatOf('b', 1)), None)

  test("Attacker.attackAgain: a better complexity"):
    assertEquals(attackAgain("^b*b*b*$", "^b*b*$", repeatOf('b', 1)), None)

  test("Attacker.attackAgain: a linear pattern"):
    assertEquals(attackAgain("^b*b*$", "^b*$", repeatOf('b', 1)), None)

  test("Attacker#attack: the degree is exact"):
    // The steps of the lower degrees are many, which a slope of the steps takes for the cubic growth.
    val ir = ReDoS.parse("^(?:a|b)*[ab]*[ab]*[ab]*$", "", Dialect.JavaScript()).ir
    val attacker = attackerOf(ir)
    val results = attacker.attack(candidatesOf(attacker, repeatOf('a', 1)).iterator)
    assertEquals(results.next().complexity, AttackComplexity.Polynomial(4, true))

  test("Attacker#attack: the fingerprints of failed attacks"):
    // The steps grow quadratically up to 100 characters, and the match succeeds on longer strings (#1310).
    val ir = ReDoS.parse("[a-z0-9]{100,}", "", Dialect.JavaScript()).ir
    val attacker = attackerOf(ir)
    val str = FString(30, IndexedSeq(FString.Repeat(0, 1), FString.Wrap('a')))
    val same = FString(15, IndexedSeq(FString.Repeat(0, 1), FString.Wrap('a'), FString.Repeat(0, 1), FString.Wrap('a')))
    val candidates = candidatesOf(attacker, str)
    assertEquals(candidates.map(_.str), Seq(str))
    assertEquals(attacker.attack(candidates.iterator).toSeq, Seq.empty)
    assertEquals(attacker.failedFingerprints.toSet, Set(str.fingerprint))
    // A string of the fingerprint is not a candidate any more.
    assertEquals(candidatesOf(attacker, same), Seq.empty)

  test("Attacker#attack: the literals that an attack lacks"):
    def attackOn(source: String): (Option[String], Int) =
      var count = 0
      // The runtime gives up before the matching on a string without `]`.
      def execute(attack: AttackPattern): Option[RuntimeAttack] =
        count += 1
        val isSlow = attack.asUString.iterator.contains(']'.toInt)
        val result = if isSlow then RuntimeAttackResult.Timeout else RuntimeAttackResult.Finish(1.millis)
        Some(RuntimeAttack("php v0", 1.second, result))

      val attacker = attackerOf(ReDoS.parse(source, "", Dialect.JavaScript()).ir, execute = execute)
      val str = FString(1, IndexedSeq(FString.Repeat(0, 2), FString.Wrap('['), FString.Wrap('\\')))
      val diagnostics = attacker.attack(candidatesOf(attacker, str).iterator).nextOption()
      (diagnostics.map(_.attack.suffix.iterator.map(_.toChar).mkString), count)

    assertEquals(attackOn("\\[.+?(?<!\\\\)\\]"), (Some("]"), 1))
    // The match succeeds with the literal, so the attack without it runs.
    assertEquals(attackOn("\\[.+?\\]"), (None, 1))
    // The attack without the literal does not run after the refuted one with it.
    assertEquals(attackOn("\\[.+?(?<!\\\\)\\n"), (None, 1))

  test("Attacker#hotspotOf"):
    val source = "^x*(?:a|a)*b*b*$"
    val attacker = attackerOf(ReDoS.parse(source, "", Dialect.JavaScript()).ir)
    val str = FString(1, IndexedSeq(FString.Wrap('x'), FString.Repeat(0, 1), FString.Wrap('b'), FString.Wrap('!')))
    val measurement = attacker.measureFirst(str, Parameters.DefaultIncubationLimit).get
    // Both of `b*` read the repeated `b`, the more the more it repeats, and `x*` reads `x` once.
    assertEquals(
      attacker.hotspotOf(str, measurement),
      Hotspot(
        Seq(Hotspot.Spot(1, 2, Hotspot.Cold), Hotspot.Spot(11, 12, Hotspot.Hot), Hotspot.Spot(13, 14, Hotspot.Hot))
      )
    )

  test("Attacker#hotspotOf: the parts through which the degree of the heat rises are warm"):
    import Hotspot.{Cold, Hot, Spot, Warm}
    def hotspot(source: String, str: FString): Hotspot =
      val attacker = attackerOf(ReDoS.parse(source, "", Dialect.JavaScript()).ir)
      attacker.hotspotOf(str, attacker.measureFirst(str, Parameters.DefaultIncubationLimit).get)
    def wrap(s: String): IndexedSeq[FString.FChar] = s.map(c => FString.Wrap(c.toInt))

    // Each start of the search reads `{{` on the way to the loop, and each backtracking reads the first `}` after it.
    assertEquals(
      hotspot("{{([\\s\\S]+?)}}", FString(1, FString.Repeat(0, 3) +: wrap("{{}"))),
      Hotspot(Seq(Spot(0, 2, Warm), Spot(3, 9, Hot), Spot(12, 13, Cold)))
    )
    // `x` between the two pairs of the loops is read fewer times than the loop before it, unlike `b` between the two
    // loops of the last pair.
    val str = FString(1, (FString.Repeat(0, 1) +: wrap("ax")) ++ (FString.Repeat(0, 1) +: wrap("b!")))
    assertEquals(
      hotspot("^a*a*x.*b.*b$", str),
      Hotspot:
        Seq(
          Spot(1, 2, Hot),
          Spot(3, 4, Hot),
          Spot(5, 6, Cold),
          Spot(6, 7, Hot),
          Spot(8, 9, Warm),
          Spot(9, 10, Hot),
          Spot(11, 12, Cold)
        )
    )
    // The third `a` is read as many times as the loop before it, but the first `b*` next from it is of the same degree.
    assertEquals(
      hotspot("^a*a*ab*b*$", FString(1, (FString.Repeat(0, 1) +: wrap("a")) ++ (FString.Repeat(0, 1) +: wrap("b!")))),
      Hotspot(Seq(Spot(1, 2, Hot), Spot(3, 4, Hot), Spot(5, 6, Cold), Spot(6, 7, Hot), Spot(8, 9, Hot)))
    )

  test("Attacker#hotspotOf: the other parts that the runs read are cold"):
    val source = "^(?:xy|x\\s*\\s*$)"
    val attacker = attackerOf(ReDoS.parse(source, "", Dialect.JavaScript()).ir)
    val str = FString(1, IndexedSeq(FString.Wrap('x'), FString.Repeat(0, 1), FString.Wrap(' '), FString.Wrap('!')))
    val measurement = attacker.measureFirst(str, Parameters.DefaultIncubationLimit).get
    // The first `x` is read too, though the matching does not go on from it to the hot `\s*`, and `y` is not read.
    assertEquals(
      attacker.hotspotOf(str, measurement),
      Hotspot(
        Seq(
          Hotspot.Spot(4, 5, Hotspot.Cold),
          Hotspot.Spot(7, 8, Hotspot.Cold),
          Hotspot.Spot(8, 10, Hotspot.Hot),
          Hotspot.Spot(11, 13, Hotspot.Hot)
        )
      )
    )

  test("Attacker#hotspotOf: a string without repetitions"):
    val attacker = attackerOf(ReDoS.parse("^x(?:c|c)*$", "", Dialect.JavaScript()).ir)
    val str = FString(UString.from('x'.toInt +: Seq.fill(12)('c'.toInt) :+ '!'.toInt))
    // Both of `c` read the characters more times than the string has, and `x` reads one once.
    assertEquals(
      attacker.hotspotOf(str, Measurement(Growth.Exponential, 1, 0, true)),
      Hotspot(Seq(Hotspot.Spot(1, 2, Hotspot.Cold), Hotspot.Spot(5, 6, Hotspot.Hot), Hotspot.Spot(7, 8, Hotspot.Hot)))
    )

  test("Attacker#hotspotOf: the parts read after many steps"):
    val attacker = attackerOf(ReDoS.parse("^(?:(?:a|a)*!|a*a*!)", "", Dialect.JavaScript()).ir)
    val str = FString(1, IndexedSeq(FString.Repeat(0, 1), FString.Wrap('a')))
    // The second alternative is read after the `2^n` ways of the first one, which the runs memoize.
    assertEquals(
      attacker.hotspotOf(str, Measurement(Growth.Exponential, 16, 25, false)),
      Hotspot(
        Seq(
          Hotspot.Spot(7, 8, Hotspot.Hot),
          Hotspot.Spot(9, 10, Hotspot.Hot),
          Hotspot.Spot(14, 15, Hotspot.Hot),
          Hotspot.Spot(16, 17, Hotspot.Hot)
        )
      )
    )
