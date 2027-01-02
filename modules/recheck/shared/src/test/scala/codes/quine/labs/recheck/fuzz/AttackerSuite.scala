package codes.quine.labs.recheck
package fuzz

import scala.concurrent.duration.*

import codes.quine.labs.recheck.diagnostics.AttackComplexity
import codes.quine.labs.recheck.diagnostics.AttackPattern
import codes.quine.labs.recheck.diagnostics.Diagnostics
import codes.quine.labs.recheck.diagnostics.Hotspot
import codes.quine.labs.recheck.diagnostics.RuntimeAttack
import codes.quine.labs.recheck.diagnostics.RuntimeAttackResult
import codes.quine.labs.recheck.fuzz.Measurer.Measurement
import codes.quine.labs.recheck.parameters.Parameters
import codes.quine.labs.recheck.verification.RuntimeAttacker
import codes.quine.labs.resyntax.charset.UString
import codes.quine.labs.resyntax.dialect.Dialect
import codes.quine.labs.resyntax.ir.IRPattern

class AttackerSuite extends munit.FunSuite with FuzzHelper:

  test("Attacker#confirm"):
    def confirm(source: String, str: FString): Option[Int] =
      val ir = parse(source)
      attackerOf(ir).confirm(str, measure(ir, str)).map(degreeOf)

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
    val bounded = parse("^b{0,500}b{0,500}b{0,500}$")
    val runner = runnerOf(bounded)
    val cubic = measurerOf(bounded, runner).measureFirst(repeatOf('b', 1), Parameters.DefaultIncubationLimit).get
    assertEquals(degreeOf(cubic), 3)
    val steps = runner.maxRunStepsOf(repeatOf('b', 1))
    assertEquals(attackerOf(bounded, runner = Some(runner)).confirm(repeatOf('b', 1), cubic), None)
    assertEquals(runner.maxRunStepsOf(repeatOf('b', 1)), steps)
    // A string without repetitions is confirmed if its run stops.
    val exponential = attackerOf(parse("^(?:c|c)*$"))
    val measurement = Measurement(Growth.Exponential, 1, 0, true)
    assertEquals(
      exponential.confirm(FString(UString.from(Seq.fill(40)('c'.toInt) :+ '!'.toInt)), measurement),
      Some(measurement)
    )
    assertEquals(exponential.confirm(FString(UString('c', '!')), measurement), None)

  test("Attacker#attackCount"):
    val attacker = attackerOf(parse("^b*b*$"))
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

  /** Runs the attack from the string on the pattern, whose run does not stop. */
  def attack(ir: IRPattern, attacker: Attacker, str: FString): Option[Diagnostics.Vulnerable] =
    measuredCandidateOf(ir, str).flatMap(attacker.attack)

  test("Attacker#attack: the attack of the extended string after a failure"):
    val candidate = Candidate(repeatOf('a', 1), Measurement(Growth.Exponential, 1, 10, true))
    def attackSize(maxAttackStringSize: Int, attackBound: AttackBound = AttackBound(true, 4)): Option[Long] =
      val ir = parse("^(?:a|a){21}b{25}$|^c{25}c{25}$")
      val attacker = attackerOf(ir, attackBound = attackBound, maxAttackStringSize = maxAttackStringSize)
      val result = attacker.attack(candidate)
      assertEquals(attacker.attackExtended(candidate), None)
      result.map(_.attack.size)

    // The steps are `2^22 - 2` on `a`, and `2^21` on each `b`.
    assertEquals(attackSize(maxAttackStringSize = 43), Some(43L))
    assertEquals(attackSize(maxAttackStringSize = 42), None)
    // The steps grow exponentially up to the counts, even if the upper bound is polynomial.
    assertEquals(attackSize(maxAttackStringSize = 43, attackBound = AttackBound(false, 2)), Some(43L))
    // A polynomial upper bound of this degree allows the steps on the string.
    assertEquals(attackSize(maxAttackStringSize = 43, attackBound = AttackBound(false, 5)), None)

  test("Attacker#confirm: the attack strings within the bounded width"):
    // The steps grow quadratically up to 30 characters.
    val ir = parse("[a-z]{30,}")
    val str = repeatOf('a', 10)
    val measurement = measure(ir, str)
    assertEquals(degreeOf(measurement), 2)
    for maxAttackStringSize <- Seq(25, 400) do
      assertEquals(attackerOf(ir, maxAttackStringSize = maxAttackStringSize).confirm(str, measurement), None)

  /** Runs the attack on the pattern `from` again on the pattern `to`, and returns the complexity. */
  def attackAgain(from: String, to: String, str: FString): Option[AttackComplexity] =
    val (before, after) = (parse(from), parse(to))
    val diagnostics = attack(before, attackerOf(before), str).get
    import Parameters.*
    Attacker
      .attackAgain(
        after,
        FuzzProgram.from(after),
        runtimeAttackerOf(after),
        diagnostics.complexity,
        diagnostics.attack,
        accelerationHitRatio = DefaultAccelerationHitRatio,
        accelerationMode = DefaultAccelerationMode,
        alphabetRepresentative = DefaultAlphabetRepresentative,
        attackLimit = DefaultAttackLimit,
        attackTimeout = Duration.Inf,
        boundedWidthRatio = DefaultBoundedWidthRatio,
        exponentialAttackLimit = DefaultExponentialAttackLimit,
        incubationLimit = DefaultIncubationLimit,
        incubationTimeout = Duration.Inf,
        maxAttackStringSize = DefaultMaxAttackStringSize,
        maxBoostRounds = DefaultMaxBoostRounds,
        maxDegree = DefaultMaxDegree,
        maxExtensionVMIteration = DefaultMaxExtensionVMIteration,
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
    val ir = parse("^(?:a|b)*[ab]*[ab]*[ab]*$")
    val diagnostics = attack(ir, attackerOf(ir), repeatOf('a', 1))
    assertEquals(diagnostics.map(_.complexity), Some(AttackComplexity.Polynomial(4, true)))

  test("Attacker#attack: the excluded strings"):
    // The steps grow quadratically up to 100 characters, and the match succeeds on longer strings (#1310).
    val bounded = parse("[a-z0-9]{100,}")
    val failing = attackerOf(bounded)
    val str = FString(30, IndexedSeq(FString.Repeat(0, 1), FString.Wrap('a')))
    assert(!failing.isExcluded(str))
    assertEquals(attack(bounded, failing, str), None)
    assert(failing.isExcluded(str))
    // No attack runs from a string of the same fingerprint.
    val quadratic = parse("^b*b*$")
    val excluding = attackerOf(quadratic)
    excluding.exclude(repeatOf('b', 30))
    assertEquals(attack(quadratic, excluding, repeatOf('b', 1)), None)

  test("Attacker#attack: the literals that an attack lacks"):
    def attackOn(source: String): (Option[String], Int) =
      var count = 0
      // The runtime gives up before the matching on a string without `]`.
      def execute(attack: AttackPattern): Option[RuntimeAttack] =
        count += 1
        val isSlow = attack.asUString.iterator.contains(']'.toInt)
        val result = if isSlow then RuntimeAttackResult.Timeout else RuntimeAttackResult.Finish(1.millis)
        Some(RuntimeAttack("php v0", 1.second, result))

      val ir = parse(source)
      val str = FString(1, IndexedSeq(FString.Repeat(0, 2), FString.Wrap('['), FString.Wrap('\\')))
      val diagnostics = attack(ir, attackerOf(ir, Some(runtimeAttackerOf(ir, execute))), str)
      (diagnostics.map(_.attack.suffix.iterator.map(_.toChar).mkString), count)

    // The character before the literal, which `.` does not read, makes the match fail.
    assertEquals(attackOn("\\[.+?\\]"), (Some("\u2028]"), 1))
    // The literals have as many characters around them as a match reads.
    assertEquals(attackOn("\\[.+?\\]\\n{2}x"), (Some("[]\n[x"), 1))
    // The match succeeds with the literal, so the attack without it runs.
    assertEquals(attackOn("\\[[^]*?\\]"), (None, 1))
    // The attack without the literal does not run after the refuted one with it.
    assertEquals(attackOn("\\[.+?(?<!\\\\)\\n"), (None, 1))

  test("Attacker#attack: the literals that an attack lacks change the growth"):
    def attackOn(source: String, dialect: Dialect, isSlow: AttackPattern => Boolean) =
      def execute(attack: AttackPattern): Option[RuntimeAttack] =
        val result = if isSlow(attack) then RuntimeAttackResult.Timeout else RuntimeAttackResult.Finish(1.millis)
        Some(RuntimeAttack("php v0", 1.second, result))
      val ir = ReDoS.parse(source, "", dialect).ir
      val str = FString(1, IndexedSeq(FString.Repeat(0, 1), FString.Wrap('a')))
      attack(ir, attackerOf(ir, Some(runtimeAttackerOf(ir, execute))), str)
        .map(d => (d.complexity, d.attack.suffix.iterator.map(_.toChar).mkString))

    def hasLiteral(attack: AttackPattern): Boolean = attack.suffix.iterator.nonEmpty
    // The steps grow quadratically with `b`, so the exponential attack without it runs first.
    val atomic = "(?>(?:[^b]|[^b])*b)\\d"
    assertEquals(attackOn(atomic, Dialect.PCRE(), _ => true), Some((AttackComplexity.Exponential(true), "")))
    assertEquals(attackOn(atomic, Dialect.PCRE(), hasLiteral), Some((AttackComplexity.Polynomial(2, true), "bbb")))
    // The steps grow exponentially with `c`, whose refuted attack tells nothing about the quadratic one without it.
    val lookAhead = "(?:a(?=a*c)|a(?=a*c))*c\\d"
    assertEquals(
      attackOn(lookAhead, Dialect.JavaScript(), _ => true),
      Some((AttackComplexity.Exponential(true), "aca"))
    )
    assertEquals(
      attackOn(lookAhead, Dialect.JavaScript(), !hasLiteral(_)),
      Some((AttackComplexity.Polynomial(2, true), ""))
    )

  /** Returns the result of a runtime that is slow on the attack if `isSlow`. */
  def resultIf(isSlow: Boolean): Option[RuntimeAttack] =
    val result = if isSlow then RuntimeAttackResult.Timeout else RuntimeAttackResult.Finish(1.millis)
    Some(RuntimeAttack("node v0", 1.second, result))

  test("Attacker#attack: the characters around the literals that an attack lacks are too many"):
    val ir = parse("\\[.+?\\][^]{2400}")
    val attacker = attackerOf(ir, Some(runtimeAttackerOf(ir, attack => resultIf(attack.suffix.nonEmpty))))
    val str = FString(1, IndexedSeq(FString.Repeat(0, 2), FString.Wrap('['), FString.Wrap('\\')))
    assertEquals(attack(ir, attacker, str).map(_.attack.suffix), Some(UString(']')))

  test("Attacker#attackDeferred: the attack without the literals, with which it fails on the VM"):
    val ir = parse("[^]{100,}c")
    def execute(attack: AttackPattern): Option[RuntimeAttack] =
      val chars = attack.asUString.iterator.toSet
      resultIf(!chars.contains('c') && chars.exists(_ > 0xff))

    val attacker = attackerOf(ir, Some(runtimeAttackerOf(ir, execute)))
    def strOf(c: Char): FString = FString(1, IndexedSeq(FString.Repeat(0, 1), FString.Wrap(c)))

    for c <- Seq('a', '\u3042') do assertEquals(attack(ir, attacker, strOf(c)), None)
    assertEquals(attacker.attackDeferred().nextOption().map(_.attack.pumps.map(_._2)), Some(Seq(UString('\u3042'))))

  test("Attacker#attackDeferred: the growth that changes beyond the bounded width"):
    // The steps grow exponentially up to 20 characters, and quadratically on longer strings.
    val ir = parse("^(?:(?:b|b){20}c|b*b*$)")
    val str = repeatOf('b', 1)
    val runtimeAttacker = runtimeAttackerOf(ir, attack => resultIf(attack.size > 1000))
    val attacker = attackerOf(ir, Some(runtimeAttacker))
    val exponential = AttackComplexity.Exponential(true)
    assertEquals(
      runtimeAttacker.attack(exponential, str.toAttackPattern(ir.unitMode), Hotspot.empty),
      RuntimeAttacker.Outcome.Refuted
    )
    assertEquals(attack(ir, attacker, str), None)
    val complexities = attacker.attackDeferred().map(_.complexity)
    assertEquals(complexities.nextOption(), Some(AttackComplexity.Polynomial(2, true)))

  test("Attacker#attack: the skipped attacks are not confirmed on the VM"):
    val ir = parse("^b*b*$")
    val finish = Some(RuntimeAttack("node v0", 1.second, RuntimeAttackResult.Finish(1.millis)))
    val runner = runnerOf(ir)
    val attacker = attackerOf(ir, Some(runtimeAttackerOf(ir, _ => finish)), Some(runner))

    /** Whether the VM runs the string on a larger repeat count than the measured ones for the attack. */
    def confirms(str: FString): Boolean =
      val candidate = measurerOf(ir, runner).candidateOf(str, false).get
      val steps = runner.maxRunStepsOf(str)
      assertEquals(attacker.attack(candidate), None)
      assert(attacker.isAvoided(str))
      runner.maxRunStepsOf(str) > steps

    assert(confirms(repeatOf('b', 1)))
    // The attack of `bb` is the same as the refuted one of `b`.
    assert(
      !confirms(FString(1, IndexedSeq(FString.Repeat(0, 2), FString.Wrap('b'), FString.Wrap('b'), FString.Wrap('!'))))
    )

  test("Attacker#isAvoided: an attack refuted with the literals that it lacks"):
    val ir = parse("\\[.+?(?<!\\\\)\\n")
    val finish = Some(RuntimeAttack("php v0", 1.second, RuntimeAttackResult.Finish(1.millis)))
    val attacker = attackerOf(ir, Some(runtimeAttackerOf(ir, _ => finish)))
    val str = FString(1, IndexedSeq(FString.Repeat(0, 2), FString.Wrap('['), FString.Wrap('\\')))
    assert(!attacker.isAvoided(str))
    assertEquals(attack(ir, attacker, str), None)
    assert(attacker.isAvoided(str))

  test("Attacker#isAvoided"):
    val ir = parse("^(a|a)*$")
    val finish = Some(RuntimeAttack("node v0", 1.second, RuntimeAttackResult.Finish(1.millis)))
    val attacker = attackerOf(ir, Some(runtimeAttackerOf(ir, _ => finish)))
    // The runtime refutes the attack.
    assertEquals(attack(ir, attacker, repeatOf('a', 1)), None)
    assert(attacker.isAvoided(repeatOf('a', 1)))
    assert(!attacker.isAvoided(repeatOf('a', 2)))
    // An attack of another complexity is not the refuted one.
    val (_, pattern, hotspot) = attacker.attacks(repeatOf('a', 1)).head
    attacker.attacks(repeatOf('a', 2)) = List((AttackComplexity.Polynomial(2, true), pattern, hotspot))
    assert(!attacker.isAvoided(repeatOf('a', 2)))

  test("Attacker#hotspotOf"):
    val ir = parse("^x*(?:a|a)*b*b*$")
    val str = FString(1, IndexedSeq(FString.Wrap('x'), FString.Repeat(0, 1), FString.Wrap('b'), FString.Wrap('!')))
    // Both of `b*` read the repeated `b`, the more the more it repeats, and `x*` reads `x` once.
    assertEquals(
      attackerOf(ir).hotspotOf(str, measure(ir, str)),
      Hotspot(
        Seq(Hotspot.Spot(1, 2, Hotspot.Cold), Hotspot.Spot(11, 12, Hotspot.Hot), Hotspot.Spot(13, 14, Hotspot.Hot))
      )
    )

  test("Attacker#hotspotOf: the parts through which the degree of the heat rises are warm"):
    import Hotspot.{Cold, Hot, Spot, Warm}
    def hotspot(source: String, str: FString): Hotspot =
      val ir = parse(source)
      attackerOf(ir).hotspotOf(str, measure(ir, str))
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
    val ir = parse("^(?:xy|x\\s*\\s*$)")
    val str = FString(1, IndexedSeq(FString.Wrap('x'), FString.Repeat(0, 1), FString.Wrap(' '), FString.Wrap('!')))
    // The first `x` is read too, though the matching does not go on from it to the hot `\s*`, and `y` is not read.
    assertEquals(
      attackerOf(ir).hotspotOf(str, measure(ir, str)),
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
    val attacker = attackerOf(parse("^x(?:c|c)*$"))
    val str = FString(UString.from('x'.toInt +: Seq.fill(12)('c'.toInt) :+ '!'.toInt))
    // Both of `c` read the characters more times than the string has, and `x` reads one once.
    assertEquals(
      attacker.hotspotOf(str, Measurement(Growth.Exponential, 1, 0, true)),
      Hotspot(Seq(Hotspot.Spot(1, 2, Hotspot.Cold), Hotspot.Spot(5, 6, Hotspot.Hot), Hotspot.Spot(7, 8, Hotspot.Hot)))
    )

  test("Attacker#hotspotOf: the parts read after many steps"):
    val attacker = attackerOf(parse("^(?:(?:a|a)*!|a*a*!)"))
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
