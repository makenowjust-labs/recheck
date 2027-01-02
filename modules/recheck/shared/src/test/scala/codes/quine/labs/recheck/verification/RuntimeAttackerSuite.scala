package codes.quine.labs.recheck.verification

import scala.concurrent.duration.*

import codes.quine.labs.recheck.ReDoS
import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.diagnostics.AttackComplexity
import codes.quine.labs.recheck.diagnostics.AttackPattern
import codes.quine.labs.recheck.diagnostics.Diagnostics
import codes.quine.labs.recheck.diagnostics.DiagnosticsState
import codes.quine.labs.recheck.diagnostics.Hotspot
import codes.quine.labs.recheck.diagnostics.Hotspot.*
import codes.quine.labs.recheck.diagnostics.RefutedAttack
import codes.quine.labs.recheck.diagnostics.RuntimeAttack
import codes.quine.labs.recheck.diagnostics.RuntimeAttackResult
import codes.quine.labs.recheck.diagnostics.Warning
import codes.quine.labs.recheck.exception.RuntimeAttacksRefutedException
import codes.quine.labs.recheck.parameters.AttackStringCharacteristics
import codes.quine.labs.recheck.parameters.Parameters
import codes.quine.labs.recheck.verification.RuntimeAttacker.*
import codes.quine.labs.resyntax.ast.SourceLocation
import codes.quine.labs.resyntax.charset.CharSet
import codes.quine.labs.resyntax.charset.UnitMode
import codes.quine.labs.resyntax.dialect.Dialect
import codes.quine.labs.resyntax.dialect.UsageKind
import codes.quine.labs.resyntax.ir.IRRequiredLiterals

class RuntimeAttackerSuite extends munit.FunSuite:

  /** A default context. */
  given ctx: Context = Context()

  def attackOf(prefix: String, pump: String, suffix: String, n: Int): AttackPattern =
    AttackPattern(
      Seq((UnitMode.UTF16.decode(prefix), UnitMode.UTF16.decode(pump), 0)),
      UnitMode.UTF16.decode(suffix),
      n
    )

  val hotspot: Hotspot = Hotspot(Seq(Spot(1, 2, Hot)))

  def runtimeAttack(result: RuntimeAttackResult): Option[RuntimeAttack] =
    Some(RuntimeAttack("node v0", 1.second, result))

  val finish: Option[RuntimeAttack] = runtimeAttack(RuntimeAttackResult.Finish(1.millis))

  val timeout: Option[RuntimeAttack] = runtimeAttack(RuntimeAttackResult.Timeout)

  /** Returns the state of a checking of `^a*a*$` and its runtime attacker, whose runtime gives the results in order and
    * whose attack strings have 10 repeats.
    */
  def runtimeAttackerOf(
      results: Seq[Option[RuntimeAttack]],
      maxRefutedAttacks: Int = 100,
      requiredLiterals: IRRequiredLiterals = IRRequiredLiterals.empty,
      nestedRepeats: Set[SourceLocation] = Set.empty
  ): (DiagnosticsState, RuntimeAttacker) =
    val state = new DiagnosticsState("^a*a*$", "", Diagnostics.Dialect.JavaScript)
    state.unitMode = Some(UnitMode.UTF16)
    state.usage = Some(UsageKind.Match)
    state.checker = Some(Diagnostics.Checker.Automaton)
    val rest = results.iterator
    val limit = Parameters.DefaultRuntimeAttackLimit
    val attacker = new RuntimeAttacker(
      state,
      _ => rest.next(),
      Set.empty,
      nestedRepeats,
      Seq.empty,
      requiredLiterals,
      UnitMode.UTF16,
      limit,
      10,
      maxRefutedAttacks
    )
    (state, attacker)

  def attack(attacker: RuntimeAttacker, degree: Int): Outcome =
    attacker.attack(AttackComplexity.Polynomial(degree, false), attackOf("", "a", "", 1), hotspot)

  def refuted(degree: Int): RefutedAttack =
    RefutedAttack(AttackComplexity.Polynomial(degree, false), attackOf("", "a", "", 10), hotspot, finish.get)

  def vulnerable(
      degree: Int,
      runtimeAttack: Option[RuntimeAttack],
      refutedAttacks: Seq[RefutedAttack]
  ): Diagnostics.Vulnerable =
    Diagnostics.Vulnerable(
      "^a*a*$",
      "",
      Diagnostics.Dialect.JavaScript,
      UnitMode.UTF16,
      UsageKind.Match,
      AttackComplexity.Polynomial(degree, false),
      attackOf("", "a", "", 10),
      hotspot,
      runtimeAttack,
      refutedAttacks,
      Diagnostics.Checker.Automaton
    )

  test("RuntimeAttacker#isRefuted"):
    val (_, attacker) = runtimeAttackerOf(Seq(finish))
    def isRefuted(degree: Int): Boolean =
      attacker.isRefuted(AttackComplexity.Polynomial(degree, false), attackOf("", "a", "", 1), hotspot)

    assert(!isRefuted(3))
    attack(attacker, 3)
    assert(isRefuted(3))
    assert(!isRefuted(2))

  test("RuntimeAttacker#missingLiterals"):
    val Seq(ab, c) = Seq("ab", "c").map(s => IRRequiredLiterals.of(s.map(c => CharSet.single(c)))): @unchecked
    val (_, attacker) = runtimeAttackerOf(Seq.empty, requiredLiterals = ab ++ c)
    assertEquals(attacker.missingLiterals(attackOf("", "a", "b", 2)), c)
    assertEquals(attacker.missingLiterals(attackOf("", "ba", "c", 2)), IRRequiredLiterals.empty)

  test("RuntimeAttacker#attack"):
    // A refuted attack is recorded, and the diagnostics of the one that is not refuted have it.
    val (state, attacker) = runtimeAttackerOf(Seq(finish, timeout))
    assertEquals(attack(attacker, 3), Outcome.Refuted)
    assertEquals(state.refutedAttacks.toSeq, Seq(refuted(3)))
    // The same attack as a refuted one is not run, so the next one takes the next result.
    assertEquals(attack(attacker, 3), Outcome.Refuted)
    assertEquals(attack(attacker, 2), Outcome.Succeeded(vulnerable(2, timeout, Seq(refuted(3)))))
    // An attack that is not run is not refuted.
    assertEquals(attack(runtimeAttackerOf(Seq(None))._2, 3), Outcome.Succeeded(vulnerable(3, None, Seq.empty)))

    // It stops at the limit of refuted attacks.
    val (limitedState, limited) = runtimeAttackerOf(Seq(finish, finish), maxRefutedAttacks = 2)
    assertEquals(attack(limited, 4), Outcome.Refuted)
    intercept[RuntimeAttacksRefutedException](attack(limited, 3))
    assertEquals(limitedState.refutedAttacks.toSeq, Seq(refuted(4), refuted(3)))
    // A non-positive limit stops at the first refuted attack.
    intercept[RuntimeAttacksRefutedException](attack(runtimeAttackerOf(Seq(finish), maxRefutedAttacks = 0)._2, 3))

  test("RuntimeAttacker#attack: the literals that every match reads"):
    val b = IRRequiredLiterals.of(Seq(CharSet.single('b')))
    def attackWith(attacker: RuntimeAttacker, suffix: String): Outcome =
      attacker.attack(AttackComplexity.Polynomial(2, false), attackOf("", "a", suffix, 1), hotspot)

    def refutedSuffixes(suffixes: String*): Seq[String] =
      val (state, attacker) = runtimeAttackerOf(Seq(finish, finish), requiredLiterals = b)
      for suffix <- suffixes do assertEquals(attackWith(attacker, suffix), Outcome.Refuted)
      state.refutedAttacks.toSeq.map(_.attack.suffix.iterator.map(_.toChar).mkString)

    assertEquals(refutedSuffixes("c", "b"), Seq("c", "b"))
    // A refuted attack with the literals refutes the one without them.
    assertEquals(refutedSuffixes("b", "c"), Seq("b"))

  /** Returns a runtime attacker that refuted the attacks of two degrees and deferred the ones with another suffix. */
  def deferringAttackerOf(results: Option[RuntimeAttack]*): RuntimeAttacker =
    val b = IRRequiredLiterals.of(Seq(CharSet.single('b')))
    val (_, attacker) = runtimeAttackerOf(Seq(finish, finish) ++ results, requiredLiterals = b)
    assert(!attacker.hasRefuted)
    for degree <- Seq(3, 2) do
      val complexity = AttackComplexity.Polynomial(degree, false)
      def run(suffix: String): Outcome = attacker.attack(complexity, attackOf("", "a", suffix, 1), hotspot)

      def skip(suffix: String): Option[Outcome] =
        attacker.skip(complexity, attackOf("", "a", suffix, 1), hotspot, false)(diagnosticsOf(run(suffix)))

      assertEquals(skip("c"), None)
      assertEquals(run("c"), Outcome.Refuted)
      assert(attacker.hasRefuted)
      assertEquals(skip("c"), Some(Outcome.Refuted))
      assertEquals(skip("b"), Some(Outcome.Deferred))
      // The attack tells that its string is too long.
      assertEquals(skip("b" * 11), None)
    attacker

  def diagnosticsOf(outcome: Outcome): Option[Diagnostics.Vulnerable] = outcome match
    case Outcome.Succeeded(diagnostics) => Some(diagnostics)
    case _                              => None

  test("RuntimeAttacker#attackNextDeferred"):
    val attacker = deferringAttackerOf(finish, timeout)
    // The runtime refuted attacks before the first call.
    assertEquals(attacker.attackNextDeferred(), None)
    // The first deferred attack is refuted, and the second one is confirmed.
    assertEquals(attacker.attackNextDeferred(), None)
    assertEquals(attacker.attackNextDeferred().map(_.complexity), Some(AttackComplexity.Polynomial(2, false)))
    assertEquals(attacker.attackNextDeferred(), None)

  test("RuntimeAttacker#attackDeferred"):
    val attacker = deferringAttackerOf(finish, timeout)
    assertEquals(attacker.attackDeferred().map(_.complexity).toSeq, Seq(AttackComplexity.Polynomial(2, false)))
    assertEquals(attacker.attackDeferred().toSeq, Seq.empty)

  test("RuntimeAttacker#attackDeferred: the attacks of the same key"):
    val quadratic = AttackComplexity.Polynomial(2, false)

    /** Defers the attacks named `a`, `b`, and so on, and returns the names of the ones that run. Each one is of the
      * suffix, and runs on the runtime, or fails before it.
      */
    def deferredRuns(results: Option[RuntimeAttack]*)(attacks: (String, Boolean, Boolean)*): String =
      val runs = new StringBuilder
      val sets = IRRequiredLiterals.of(Seq(CharSet.single('b')))
      val (_, attacker) = runtimeAttackerOf(finish +: results, requiredLiterals = sets)
      assertEquals(attacker.attack(quadratic, attackOf("", "a", "", 1), hotspot), Outcome.Refuted)
      for ((suffix, mayChange, fails), i) <- attacks.zipWithIndex do
        val attack = attackOf("", "a", suffix, 1)
        val outcome = attacker.skip(quadratic, attack, hotspot, mayChange):
          runs.append(('a' + i).toChar)
          if fails then None else diagnosticsOf(attacker.attack(quadratic, attack, hotspot))
        assertEquals(outcome, Some(Outcome.Deferred))
      attacker.attackDeferred().nextOption()
      runs.result()

    // The next one runs after one that fails before the runtime.
    assertEquals(deferredRuns(timeout)(("b", false, true), ("b", false, false), ("b", false, false)), "ab")
    // The rest does not run after the runtime refutes one, except the ones whose complexity may change.
    assertEquals(deferredRuns(finish)(("b", false, false), ("b", false, false), ("b", true, false)), "ac")
    // The ones of another key run first, and the one that may change is deferred though it is the same as a refuted one.
    assertEquals(deferredRuns(timeout)(("b", false, true), ("b", false, false), ("", true, true)), "acb")

  val engineError: Option[RuntimeAttack] = runtimeAttack(RuntimeAttackResult.EngineError("stack overflow"))

  /** Runs exponential attacks whose first results are the given ones on the hot spot at 1–2, and returns the state and
    * the runtime attacker, whose next results are `rest`.
    */
  def exponentialAttackerOf(nestedRepeats: SourceLocation*)(results: Option[RuntimeAttack]*)(
      rest: Option[RuntimeAttack]*
  ): (DiagnosticsState, RuntimeAttacker) =
    val (state, attacker) = runtimeAttackerOf(results ++ rest, nestedRepeats = nestedRepeats.toSet)
    for i <- results.indices do
      val spots = Hotspot(Seq(Spot(1, 2, Hot), Spot(i + 2, i + 3, Cold)))
      assertEquals(
        attacker.attack(AttackComplexity.Exponential(false), attackOf("b" * i, "a", "", 1), spots),
        Outcome.Refuted
      )
    (state, attacker)

  test("RuntimeAttacker#attackNestedRepeats"):
    val quadratic = AttackComplexity.Polynomial(2, true)
    val (state, attacker) = exponentialAttackerOf(SourceLocation(1, 2))(finish)(timeout)
    val Some(diagnostics) = attacker.attackNestedRepeats(): @unchecked
    assertEquals(diagnostics.complexity, quadratic)
    assertEquals(diagnostics.runtimeAttack, timeout)
    assertEquals(diagnostics.refutedAttacks.map(_.complexity), Seq(AttackComplexity.Exponential(false)))
    assertEquals(state.refutedAttacks.toSeq, diagnostics.refutedAttacks)

    // The quadratic attack that the runtime refutes is one of the refuted attacks, and it does not run again.
    val (refutedState, refutedAttacker) = exponentialAttackerOf(SourceLocation(1, 2))(finish)(finish)
    assertEquals(refutedAttacker.attackNestedRepeats(), None)
    assertEquals(
      refutedState.refutedAttacks.map(_.complexity).toSeq,
      Seq(AttackComplexity.Exponential(false), quadratic)
    )
    assertEquals(refutedAttacker.attackNestedRepeats(), None)

    // Another attack does not run again: one on other spots, one with an engine error, and a polynomial one.
    assertEquals(exponentialAttackerOf()(finish)()._2.attackNestedRepeats(), None)
    assertEquals(exponentialAttackerOf(SourceLocation(2, 3))(finish)()._2.attackNestedRepeats(), None)
    assertEquals(exponentialAttackerOf(SourceLocation(1, 2))(engineError)()._2.attackNestedRepeats(), None)
    val (_, polynomial) = runtimeAttackerOf(Seq(finish), nestedRepeats = Set(SourceLocation(1, 2)))
    assertEquals(attack(polynomial, 3), Outcome.Refuted)
    assertEquals(polynomial.attackNestedRepeats(), None)

  test("RuntimeAttacker#attack: the attacks on the nested repeats at the limit of the refuted attacks"):
    def attackOn(results: Option[RuntimeAttack]*): (DiagnosticsState, () => Outcome) =
      val (state, attacker) =
        runtimeAttackerOf(results, maxRefutedAttacks = 1, nestedRepeats = Set(SourceLocation(1, 2)))
      (state, () => attacker.attack(AttackComplexity.Exponential(false), attackOf("", "a", "", 1), hotspot))

    attackOn(finish, timeout)._2() match
      case Outcome.Succeeded(d) => assertEquals(d.complexity, AttackComplexity.Polynomial(2, true))
      case outcome              => fail(s"Unexpected: $outcome")
    val (state, run) = attackOn(finish, finish)
    intercept[RuntimeAttacksRefutedException](run())
    assertEquals(state.refutedAttacks.size, 2)

  test("RuntimeAttacker#attack: the size of the attack string"):
    def outcomeOf(attack: AttackPattern): (Outcome, Seq[RefutedAttack]) =
      val (state, attacker) = runtimeAttackerOf(Seq(None))
      (attacker.attack(AttackComplexity.Polynomial(2, false), attack, hotspot), state.refutedAttacks.toSeq)

    def sizeOf(attack: AttackPattern): Option[Long] = outcomeOf(attack)._1 match
      case Outcome.Succeeded(diagnostics) => Some(diagnostics.attack.size)
      case _                              => None

    // The repetition is shortened, but the other parts are not.
    assertEquals(sizeOf(attackOf("", "a", "b", 100)), Some(10L))
    assertEquals(sizeOf(AttackPattern(Seq.empty, UnitMode.UTF16.decode("a" * 10), 1)), Some(10L))
    // An attack string that is too long is not run, and it is not refuted.
    assertEquals(outcomeOf(AttackPattern(Seq.empty, UnitMode.UTF16.decode("a" * 11), 1)), (Outcome.TooLong, Seq.empty))
    assertEquals(outcomeOf(attackOf("a" * 11, "a", "", 1)), (Outcome.TooLong, Seq.empty))

  test("RuntimeAttacker#attack: the warning of the attack strings that are too long"):
    val (state, attacker) = runtimeAttackerOf(Seq(None))
    attack(attacker, 2)
    assertEquals(state.warnings.toSeq, Seq.empty)
    // Only the first one gives the warning, whose string has the repetitions that the runtime needs.
    for size <- Seq(11, 12) do
      attacker.attack(AttackComplexity.Exponential(false), attackOf("b" * size, "a", "", 1), hotspot)
    val message =
      "The attack string 'bbbbbbbbbbb' + 'a'.repeat(31) (length: 42) is longer than maxRuntimeAttackStringSize"
    assertEquals(state.warnings.toSeq, Seq(Warning.AttackStringTooLong(message)))

  test("RuntimeAttacker.characteristicSets"):
    def setsOf(source: String, characteristics: AttackStringCharacteristics): Seq[CharSet] =
      RuntimeAttacker.characteristicSets(ReDoS.parse(source, "", Dialect.JavaScript()).ir, characteristics)

    val rest = CharSet.range(0x00, 0xffff).diff(CharSet.of('a', 'b', 'c', 'd'))

    assertEquals(setsOf("ab[cd]", AttackStringCharacteristics.None), Seq.empty)
    assertEquals(setsOf("ab[cd]", AttackStringCharacteristics.Latin1), Seq(CharSet.range(0x100, 0xffff)))
    assertEquals(setsOf("ab[cd]", AttackStringCharacteristics.CharClass).toSet, Set(CharSet.range('c', 'd'), rest))
    assertEquals(
      setsOf("ab[cd]", AttackStringCharacteristics.Alphabet).toSet,
      Set(CharSet.single('a'), CharSet.single('b'), CharSet.range('c', 'd'), rest)
    )
    // A set of characters that is in the set of a literal character is not of `CharClass`.
    assertEquals(
      setsOf("a[ab]", AttackStringCharacteristics.CharClass).toSet,
      Set(CharSet.single('b'), CharSet.range(0x00, 0xffff).diff(CharSet.of('a', 'b')))
    )

  test("RuntimeAttacker.AttackKey"):
    val readStarts = Set(SourceLocation(0, 1), SourceLocation(2, 3), SourceLocation(4, 5), SourceLocation(6, 7))
    val attack = attackOf("", "a", "", 10)
    def key(complexity: AttackComplexity.Vulnerable, hotspot: Hotspot): AttackKey =
      AttackKey(complexity, attack, hotspot, readStarts, Seq.empty, IRRequiredLiterals.empty)

    val hotspot = Hotspot(Seq(Spot(0, 1, Warm), Spot(2, 3, Cold), Spot(4, 5, Hot), Spot(6, 7, Hot)))
    assertEquals(
      key(AttackComplexity.Exponential(true), hotspot),
      AttackKey(None, Seq(Spot(0, 1, Warm), Spot(2, 3, Cold), Spot(4, 5, Hot), Spot(6, 7, Hot)), Set.empty, true)
    )
    assertEquals(
      key(AttackComplexity.Polynomial(2, false), hotspot),
      key(AttackComplexity.Polynomial(2, true), hotspot)
    )
    assertNotEquals(
      key(AttackComplexity.Polynomial(2, false), hotspot),
      key(AttackComplexity.Polynomial(2, false), Hotspot(Seq(Spot(0, 1, Warm), Spot(4, 5, Hot), Spot(6, 7, Hot))))
    )
    assertNotEquals(
      key(AttackComplexity.Polynomial(2, false), hotspot),
      key(AttackComplexity.Polynomial(3, false), hotspot)
    )

    // A part is in the spots as its character read first.
    val ir = ReDoS.parse("form.*edit_profile", "", Dialect.JavaScript()).ir
    val quadratic = AttackComplexity.Polynomial(2, true)
    def partKey(partSize: Int)(spots: Spot*): AttackKey =
      AttackKey(quadratic, attack, Hotspot(spots), ir.readStartLocations(partSize), Seq.empty, IRRequiredLiterals.empty)

    val form = Seq(Spot(0, 4, Warm), Spot(4, 5, Hot))
    assertEquals(
      partKey(1)(form :+ Spot(6, 7, Warm)*),
      AttackKey(Some(2), Seq(Spot(0, 1, Warm), Spot(4, 5, Hot), Spot(6, 7, Warm)), Set.empty, true)
    )
    assertEquals(partKey(1)(form :+ Spot(6, 12, Warm)*), partKey(1)(form :+ Spot(6, 7, Warm)*))
    assertEquals(partKey(1)(form :+ Spot(6, 18, Warm)*), partKey(1)(form :+ Spot(6, 7, Warm)*))
    assertNotEquals(partKey(1)(form*), partKey(1)(form :+ Spot(6, 7, Warm)*))
    // With three characters of a part, the spots tell the first three characters read of `edit_profile` apart.
    assertNotEquals(partKey(3)(form :+ Spot(6, 8, Warm)*), partKey(3)(form :+ Spot(6, 7, Warm)*))
    assertNotEquals(partKey(3)(form :+ Spot(6, 9, Warm)*), partKey(3)(form :+ Spot(6, 8, Warm)*))
    assertEquals(partKey(3)(form :+ Spot(6, 12, Warm)*), partKey(3)(form :+ Spot(6, 9, Warm)*))
    // A spot over a part and the characters around it has each of them.
    val around = ReDoS.parse("\\dab\\d", "", Dialect.JavaScript()).ir.readStartLocations(1)
    assertEquals(
      AttackKey(quadratic, attack, Hotspot(Seq(Spot(0, 6, Warm))), around, Seq.empty, IRRequiredLiterals.empty),
      AttackKey(Some(2), Seq(Spot(0, 2, Warm), Spot(2, 3, Warm), Spot(4, 6, Warm)), Set.empty, true)
    )

    // The characteristics are the sets that have a character of the prefixes, the pumps and the suffix.
    val sets = Seq(CharSet.single('a'), CharSet.single('b'), CharSet.single('c'), CharSet.single('d'))
    def characteristicsOf(attack: AttackPattern): Set[Int] =
      AttackKey(quadratic, attack, Hotspot.empty, Set.empty, sets, IRRequiredLiterals.empty).characteristics

    assertEquals(characteristicsOf(attackOf("", "a", "", 10)), Set(0))
    assertEquals(characteristicsOf(attackOf("b", "aa", "d", 10)), Set(0, 1, 3))
    assertEquals(characteristicsOf(attackOf("", "x", "", 10)), Set.empty)

    def hasRequiredLiterals(attack: AttackPattern): Boolean =
      AttackKey(
        quadratic,
        attack,
        Hotspot.empty,
        Set.empty,
        Seq.empty,
        IRRequiredLiterals.of(sets.take(2)) ++ IRRequiredLiterals.of(sets.drop(3))
      ).hasRequiredLiterals

    assert(hasRequiredLiterals(attackOf("", "ab", "d", 10)))
    assert(!hasRequiredLiterals(attackOf("", "ab", "", 10)))
    assert(!hasRequiredLiterals(attackOf("d", "ab", "", 10)))
