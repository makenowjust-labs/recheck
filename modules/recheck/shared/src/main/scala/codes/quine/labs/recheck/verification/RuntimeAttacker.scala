package codes.quine.labs.recheck.verification

import scala.collection.mutable

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.diagnostics.AttackComplexity
import codes.quine.labs.recheck.diagnostics.AttackPattern
import codes.quine.labs.recheck.diagnostics.AttackPatternStyle
import codes.quine.labs.recheck.diagnostics.Diagnostics
import codes.quine.labs.recheck.diagnostics.DiagnosticsState
import codes.quine.labs.recheck.diagnostics.Hotspot
import codes.quine.labs.recheck.diagnostics.RefutedAttack
import codes.quine.labs.recheck.diagnostics.RuntimeAttack
import codes.quine.labs.recheck.diagnostics.RuntimeAttackResult
import codes.quine.labs.recheck.diagnostics.Warning
import codes.quine.labs.recheck.exception.RuntimeAttacksRefutedException
import codes.quine.labs.recheck.parameters.AttackStringCharacteristics
import codes.quine.labs.recheck.verification.RuntimeAttacker.*
import codes.quine.labs.resyntax.ast.SourceLocation
import codes.quine.labs.resyntax.charset.CharSet
import codes.quine.labs.resyntax.charset.UnitMode
import codes.quine.labs.resyntax.ir.IRPattern
import codes.quine.labs.resyntax.ir.IRRequiredLiterals
import codes.quine.labs.resyntax.ir.alphabet.PatternAlphabet

/** RuntimeAttacker runs the attacks of a checking on the runtime, and remembers the ones that the runtime refutes. */
final class RuntimeAttacker(
    state: DiagnosticsState,
    execute: AttackPattern => Option[RuntimeAttack],
    readStarts: Set[SourceLocation],
    nestedRepeats: Set[SourceLocation],
    sets: Seq[CharSet],
    requiredLiterals: IRRequiredLiterals,
    unitMode: UnitMode,
    // Parameters:
    limit: Int,
    val maxSize: Int,
    maxRefutedAttacks: Int
)(using ctx: Context):

  /** The keys of the attacks that the runtime refuted. */
  private val refutedKeys: mutable.Set[AttackKey] = mutable.Set.empty

  /** The places of the refuted attacks (see [[AttackKey.place]]). */
  private val refutedPlaces: mutable.Set[(Option[Int], Seq[Hotspot.Spot])] = mutable.Set.empty

  /** The deferred attacks by their keys, in the order of the checking. Each key has one at least. */
  private val deferredAttacks: mutable.LinkedHashMap[AttackKey, Vector[DeferredAttack]] = mutable.LinkedHashMap.empty

  /** The number of the refuted attacks at the end of the last [[attackNextDeferred]]. */
  private var lastRefutedCount: Int = 0

  /** Whether the state has the warning of an attack string that is too long, which only the first one gives. */
  private var warnedTooLong: Boolean = false

  /** Whether the runtime refuted an attack. */
  def hasRefuted: Boolean = refutedKeys.nonEmpty

  /** Whether an attack of the complexity, the string and the hotspot is the same as a refuted one (see [[AttackKey]]).
    */
  def isRefuted(complexity: AttackComplexity.Vulnerable, attack: AttackPattern, hotspot: Hotspot): Boolean =
    refutedKeys.contains(keyOf(complexity, attack, hotspot))

  /** Returns the key of the attack. */
  private def keyOf(complexity: AttackComplexity.Vulnerable, attack: AttackPattern, hotspot: Hotspot): AttackKey =
    AttackKey(complexity, attack, hotspot, readStarts, sets, requiredLiterals)

  /** Returns the literals that every match reads (see [[IRPattern.requiredLiterals]]) and the attack string lacks. */
  def missingLiterals(attack: AttackPattern): IRRequiredLiterals = attack.missingLiterals(requiredLiterals)

  /** Returns the outcome of the attack if it does not run now: it is the same as a refuted one, or it is deferred with
    * `run`, as it is at the same place as a refuted one, which the runtime mostly refutes too.
    *
    * An attack whose complexity may change before it runs (`mayChange`) is deferred even if it is the same as a refuted
    * one.
    */
  def skip(complexity: AttackComplexity.Vulnerable, attack: AttackPattern, hotspot: Hotspot, mayChange: Boolean)(
      run: => Option[Diagnostics.Vulnerable]
  ): Option[Outcome] =
    val adjusted = attack.adjust(complexity, unitMode, limit, maxSize)
    val key = keyOf(complexity, adjusted, hotspot)
    if adjusted.size > maxSize then None
    else if refutedKeys.contains(key) && !mayChange then
      ctx.log("runtime attack: skip the same attack as a refuted one")
      Some(Outcome.Refuted)
    else if refutedPlaces.contains(key.place) then
      ctx.log("runtime attack: defer the attack at the same place as a refuted one")
      deferredAttacks(key) = deferredAttacks.getOrElse(key, Vector.empty) :+ DeferredAttack(mayChange, () => run)
      Some(Outcome.Deferred)
    else None

  /** Runs the attack on the runtime, whose string repeats as many times as the runtime needs up to `maxSize`.
    *
    * At the limit of the refuted attacks, it runs [[attackNestedRepeats]], and throws
    * [[RuntimeAttacksRefutedException]] without its result.
    */
  def attack(complexity: AttackComplexity.Vulnerable, attack: AttackPattern, hotspot: Hotspot): Outcome =
    run(complexity, attack, hotspot) match
      case Outcome.Refuted if state.refutedAttacks.size >= maxRefutedAttacks =>
        attackNestedRepeats().fold(throw new RuntimeAttacksRefutedException)(Outcome.Succeeded(_))
      case outcome => outcome

  /** Runs the refuted exponential attacks on the nested repeats again as quadratic ones, which have longer strings,
    * until the runtime confirms one.
    *
    * An engine that remembers where the outer repeat failed (e.g. Java and Perl) still runs the inner one from each
    * position, so the matching takes quadratic time at least (e.g. `^(?:a+)+$` on `'a'.repeat(n) + '!'`), while the
    * string of an exponential attack is too short to tell it. An attack that the runtime refutes by an engine error
    * does not run again.
    */
  def attackNestedRepeats(): Option[Diagnostics.Vulnerable] =
    def isNested(hotspot: Hotspot): Boolean = hotspot.spots.exists: spot =>
      spot.temperature == Hotspot.Hot &&
        nestedRepeats.exists(loc => spot.start <= loc.start && loc.end <= spot.end)

    state.refutedAttacks.toSeq.iterator
      .collect:
        case RefutedAttack(
              AttackComplexity.Exponential(_),
              attack,
              hotspot,
              RuntimeAttack(_, _, RuntimeAttackResult.Finish(_))
            ) if isNested(hotspot) =>
          ctx.log("runtime attack: run an exponential attack on the nested repeats as a quadratic one")
          run(AttackComplexity.Polynomial(2, true), attack, hotspot)
      .collectFirst { case Outcome.Succeeded(diagnostics) => diagnostics }

  /** Runs the attack as [[attack]] does, but without the limit of the refuted attacks. */
  private def run(complexity: AttackComplexity.Vulnerable, attack: AttackPattern, hotspot: Hotspot): Outcome =
    val adjusted = attack.adjust(complexity, unitMode, limit, maxSize)
    if adjusted.size > maxSize then
      ctx.log("runtime attack: skip an attack string that is too long")
      if !warnedTooLong then
        warnedTooLong = true
        val needed = attack.adjust(complexity, unitMode, limit, Int.MaxValue)
        val string = needed.toString(AttackPatternStyle.of(state.dialect, unitMode))
        state.warnings += Warning.AttackStringTooLong(
          s"The attack string $string (length: ${needed.size}) is longer than maxRuntimeAttackStringSize"
        )
      return Outcome.TooLong

    val key = keyOf(complexity, adjusted, hotspot)
    if refutedKeys.contains(key) then
      ctx.log("runtime attack: skip the same attack as a refuted one")
      Outcome.Refuted
    else
      execute(adjusted) match
        case Some(runtimeAttack) if !runtimeAttack.isConfirmed =>
          state.refutedAttacks += RefutedAttack(complexity, adjusted, hotspot, runtimeAttack)
          // An engine that is fast on a string with the literals is fast without them too.
          for refuted <- Seq(key, key.copy(hasRequiredLiterals = false)) do
            refutedKeys += refuted
            deferredAttacks.updateWith(refuted)(_.map(_.filter(_.mayChange)).filter(_.nonEmpty))
          refutedPlaces += key.place
          Outcome.Refuted
        case runtimeAttack => Outcome.Succeeded(state.vulnerable(complexity, adjusted, hotspot, runtimeAttack))

  /** Runs the first one of the deferred attacks, unless the runtime refuted another attack after the last call. */
  def attackNextDeferred(): Option[Diagnostics.Vulnerable] =
    val result = if state.refutedAttacks.size == lastRefutedCount then attackFirstDeferred() else None
    lastRefutedCount = state.refutedAttacks.size
    result

  /** Runs all the deferred attacks. */
  def attackDeferred(): Iterator[Diagnostics.Vulnerable] =
    Iterator.continually(()).takeWhile(_ => deferredAttacks.nonEmpty).flatMap(_ => attackFirstDeferred())

  /** Runs the first one of the deferred attacks if any. The next one of the same key runs after the ones of the others.
    */
  private def attackFirstDeferred(): Option[Diagnostics.Vulnerable] =
    deferredAttacks.headOption.flatMap: (key, attacks) =>
      deferredAttacks.remove(key)
      if attacks.size > 1 then deferredAttacks(key) = attacks.tail
      attacks.head.run()

object RuntimeAttacker:

  /** Outcome is an outcome of an attack. */
  enum Outcome:

    /** Succeeded is an attack that the runtime confirms, or that is not run. */
    case Succeeded(diagnostics: Diagnostics.Vulnerable)

    /** Refuted is an attack that the runtime refutes, or that is the same as a refuted one. */
    case Refuted

    /** Deferred is an attack that runs after the ones at other places. */
    case Deferred

    /** TooLong is an attack that is not run, since the fixed parts of its string are longer than the limit. */
    case TooLong

  /** DeferredAttack is an attack to run later by `run`, whose complexity may change before it runs if `mayChange`. */
  final private case class DeferredAttack(mayChange: Boolean, run: () => Option[Diagnostics.Vulnerable])

  /** Returns the sets of characters that tell an attack string from another in [[AttackKey]]. */
  def characteristicSets(
      ir: IRPattern,
      // Parameters:
      attackStringCharacteristics: AttackStringCharacteristics
  ): Seq[CharSet] =
    def atoms: Seq[CharSet] = PatternAlphabet.of(ir).pairs.map(_._1)

    attackStringCharacteristics match
      case AttackStringCharacteristics.None      => Seq.empty
      case AttackStringCharacteristics.Latin1    => Seq(ir.universe.diff(CharSet.range(0x00, 0xff)))
      case AttackStringCharacteristics.CharClass =>
        val literals = ir.literalSets
        atoms.filterNot(atom => literals.exists(atom.subsetOf))
      case AttackStringCharacteristics.Alphabet => atoms

  /** AttackKey identifies the attacks that are the same one for the runtime. */
  private[recheck] final case class AttackKey(
      /** The degree of the polynomial complexity, or `None` for the exponential one. */
      degree: Option[Int],
      /** The spots of the hotspot at the locations where the engine starts to read the pattern (see
        * [[IRPattern.readStartLocations]]), which have a part of the pattern as its characters read first up to
        * `maxRefutedAttackPartSize`.
        *
        * The attacks that differ only in how many characters of a part they read after them are the same one (e.g.
        * `form.*edit_profile` on the repetitions of `formedit` and of `formedit_p`).
        *
        * The warm and cold spots tell apart the attacks that grow at the same hot spots through different parts of the
        * pattern, one of which an engine may refute while it confirms another (e.g. `x[^∆]*∆y` on `'x'.repeat(n)`,
        * which V8 refutes as a Latin-1 string, and on a string with `∆`).
        */
      spots: Seq[Hotspot.Spot],
      /** The indices of the sets (see [[characteristicSets]]) that have a character of the attack string. */
      characteristics: Set[Int],
      /** Whether the attack string has the literals that every match reads in order and enough characters around them,
        * since an engine may fail at once on a string without them (e.g. PCRE2 on the repetitions of `[` for
        * `\[.+?\]`).
        */
      hasRequiredLiterals: Boolean
  ):

    /** The degree and the hot spots, by which the steps of the attacks grow in the same way. */
    def place: (Option[Int], Seq[Hotspot.Spot]) = (degree, spots.filter(_.temperature == Hotspot.Hot))

  private[recheck] object AttackKey:

    def apply(
        complexity: AttackComplexity.Vulnerable,
        attack: AttackPattern,
        hotspot: Hotspot,
        readStarts: Set[SourceLocation],
        sets: Seq[CharSet],
        requiredLiterals: IRRequiredLiterals
    ): AttackKey =
      val chars = (attack.pumps.iterator.flatMap((s, t, _) => s.iterator ++ t.iterator) ++ attack.suffix.iterator).toSet
      val characteristics = sets.indices.filter(i => chars.exists(sets(i).contains)).toSet
      val degree = complexity match
        case AttackComplexity.Polynomial(degree, _) => Some(degree)
        case AttackComplexity.Exponential(_)        => None
      val spots =
        for
          loc <- readStarts.toSeq.sortBy(loc => (loc.start, loc.end))
          spot <- hotspot.spots.find(spot => spot.start <= loc.start && loc.end <= spot.end)
        yield Hotspot.Spot(loc.start, loc.end, spot.temperature)
      AttackKey(degree, spots, characteristics, attack.missingLiterals(requiredLiterals).isEmpty)
