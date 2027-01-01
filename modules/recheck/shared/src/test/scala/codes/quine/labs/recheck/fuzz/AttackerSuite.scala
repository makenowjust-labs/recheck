package codes.quine.labs.recheck
package fuzz

import codes.quine.labs.recheck.automaton.Complexity
import codes.quine.labs.recheck.diagnostics.AttackComplexity
import codes.quine.labs.recheck.diagnostics.Hotspot
import codes.quine.labs.recheck.fuzz.Measurer.Measurement
import codes.quine.labs.recheck.parameters.Parameters
import codes.quine.labs.resyntax.charset.UChar
import codes.quine.labs.resyntax.charset.UString
import codes.quine.labs.resyntax.dialect.Dialect

class AttackerSuite extends munit.FunSuite with FuzzHelper:

  test("Attacker#triesExponential"):
    val ir = ReDoS.parse("^a*$", "", Dialect.JavaScript()).ir
    def triesExponential(complexity: Complexity.Vulnerable[UChar]): Boolean =
      attackerOf(ir, upperBound = Some(Seq(complexity))).triesExponential
    assert(attackerOf(ir).triesExponential)
    assert(triesExponential(Complexity.Exponential(witness)))
    assert(!triesExponential(Complexity.Polynomial(2, witness)))

  test("Attacker#maxTriedDegree"):
    val ir = ReDoS.parse("^a*$", "", Dialect.JavaScript()).ir
    def maxTriedDegree(upperBound: Option[Seq[Complexity.Vulnerable[UChar]]]): Int =
      attackerOf(ir, upperBound = upperBound).maxTriedDegree

    assertEquals(maxTriedDegree(None), Parameters.DefaultMaxDegree)
    assertEquals(maxTriedDegree(Some(Seq(Complexity.Exponential(witness)))), Parameters.DefaultMaxDegree)
    assertEquals(maxTriedDegree(Some(Seq(Complexity.Polynomial(3, witness), Complexity.Polynomial(2, witness)))), 3)
    assertEquals(
      maxTriedDegree(Some(Seq(Complexity.Polynomial(Parameters.DefaultMaxDegree + 1, witness)))),
      Parameters.DefaultMaxDegree
    )

  test("Attacker#confirm"):
    def confirm(source: String, str: FString): Option[Int] =
      val attacker = attackerOf(ReDoS.parse(source, "", Dialect.JavaScript()).ir)
      attacker.measurer
        .measureFirst(str, Parameters.DefaultIncubationLimit)
        .flatMap(attacker.confirm(str, _))
        .map(degreeOf)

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
    val cubic = bounded.measurer.measureFirst(repeatOf('b', 1), Parameters.DefaultIncubationLimit).get
    assertEquals(degreeOf(cubic), 3)
    val steps = bounded.runner.maxStepsOf(repeatOf('b', 1))
    assertEquals(bounded.confirm(repeatOf('b', 1), cubic), None)
    assertEquals(bounded.runner.maxStepsOf(repeatOf('b', 1)), steps)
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
    assertEquals(additions.size, 2 * 2 * attacker.runner.fuzz.alphabet.pairs.size)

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
    val after = parse(to)
    import Parameters.*
    Attacker
      .attackAgain(
        after,
        FuzzProgram.from(after),
        runtimeAttackerOf(after),
        attack.complexity,
        attack.attack,
        accelerationHitRatio = DefaultAccelerationHitRatio,
        accelerationMode = DefaultAccelerationMode,
        alphabetRepresentative = DefaultAlphabetRepresentative,
        attackLimit = DefaultAttackLimit,
        attackTimeout = DefaultAttackTimeout,
        boundedWidthRatio = DefaultBoundedWidthRatio,
        exponentialAttackLimit = DefaultExponentialAttackLimit,
        incubationLimit = DefaultIncubationLimit,
        incubationTimeout = DefaultIncubationTimeout,
        maxAttackStringSize = DefaultMaxAttackStringSize,
        maxBoostIteration = DefaultMaxBoostIteration,
        maxDegree = DefaultMaxDegree,
        maxExtraDegree = DefaultMaxExtraDegree,
        maxGeneStringSize = DefaultMaxGeneStringSize,
        maxIncubationBoundedWidth = DefaultMaxIncubationBoundedWidth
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

  test("Attacker#hotspotOf"):
    val source = "^x*(?:a|a)*b*b*$"
    val attacker = attackerOf(ReDoS.parse(source, "", Dialect.JavaScript()).ir)
    val str = FString(1, IndexedSeq(FString.Wrap('x'), FString.Repeat(0, 1), FString.Wrap('b'), FString.Wrap('!')))
    val measurement = attacker.measurer.measureFirst(str, Parameters.DefaultIncubationLimit).get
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
      attacker.hotspotOf(str, attacker.measurer.measureFirst(str, Parameters.DefaultIncubationLimit).get)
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
    val measurement = attacker.measurer.measureFirst(str, Parameters.DefaultIncubationLimit).get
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
