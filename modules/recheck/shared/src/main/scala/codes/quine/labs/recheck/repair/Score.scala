package codes.quine.labs.recheck
package repair

import codes.quine.labs.recheck.automaton.Complexity
import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.diagnostics.AttackComplexity
import codes.quine.labs.recheck.diagnostics.AttackPattern
import codes.quine.labs.recheck.diagnostics.Diagnostics
import codes.quine.labs.recheck.diagnostics.Hotspot
import codes.quine.labs.recheck.exception.UnsupportedException
import codes.quine.labs.recheck.parameters.Checker
import codes.quine.labs.recheck.parameters.Parameters
import codes.quine.labs.resyntax.ast.SourceLocation
import codes.quine.labs.resyntax.ir.IRPattern

/** Score is the vulnerabilities of a pattern that the checker finds, with their count, the spots of the worst one, the
  * complexity, and the attack string if the fuzz checker finds one.
  */
private[repair] final case class Score(
    count: Int,
    spots: Set[SourceLocation],
    complexity: AttackComplexity,
    attack: Option[AttackPattern] = None
):

  def isSafe: Boolean = count == 0

  /** The degree of the complexity, which is `1` for every safe one, as it is linear at most, or the maximum integer for
    * the exponential one, which is above every polynomial.
    */
  def degree: Int = complexity match
    case _: AttackComplexity.Safe               => 1
    case AttackComplexity.Polynomial(degree, _) => degree
    case _: AttackComplexity.Exponential        => Int.MaxValue

  /** Tests whether this is better, where the count of the fuzz checker, which finds one in a run, compares with none.
    */
  def >(that: Score): Boolean =
    degree < that.degree ||
      (degree == that.degree && !complexity.isFuzz && !that.complexity.isFuzz && count < that.count)

private[repair] object Score:

  /** The vulnerabilities counted at most. */
  val MaxCount = 64

  /** Checks the pattern by the checker of the parameters as [[ReDoS.check]] does, without runtime attacks, or returns
    * `None` if the checker does not support it.
    *
    * The attack of `before`, the score of the pattern before an edit, comes first, since most of the edits do not
    * remove it and the checkers take longer.
    */
  def of(pattern: Repair.Pattern, params: Parameters, before: Option[Score])(using ctx: Context): Option[Score] =
    def checked: Score = params.checker match
      case Checker.Automaton => ofAutomaton(pattern.ir, params)
      case Checker.Fuzz      => ofFuzz(pattern, params)
      // Without runtime attacks, no attack is refuted, so the fuzz checker runs only if the automaton checker gives up.
      case Checker.Auto =>
        try ofAutomaton(pattern.ir, params)
        catch case _: UnsupportedException => ofFuzz(pattern, params)

    try Some(before.flatMap(ofAttack(pattern, params, _)).getOrElse(checked))
    catch case _: UnsupportedException => None

  /** Scores the pattern by the vulnerable complexities that the automaton checker finds, from the worst. */
  private def ofAutomaton(ir: IRPattern, params: Parameters)(using ctx: Context): Score =
    // The safe ones follow the vulnerable ones.
    val found = Checkers.findAutomatonComplexities(ir, params).take(MaxCount).toSeq
    found.headOption match
      case Some(worst: Complexity.Vulnerable[?]) =>
        val count = found.count(_.isInstanceOf[Complexity.Vulnerable[?]])
        Score(count, hotSpots(worst.hotspot), worst.toAttackComplexity)
      case safe =>
        Checkers.checkStepBound(ir, params)
        ofSafe(safe.fold(AttackComplexity.Safe(false))(_.toAttackComplexity))

  /** Scores the pattern by the first attack that the fuzz checker finds, which would run again for another one. */
  private def ofFuzz(pattern: Repair.Pattern, params: Parameters)(using ctx: Context): Score =
    Checkers.checkFuzzWithoutRuntimeAttacks(pattern.ir, pattern.usage, params) match
      case d: Diagnostics.Vulnerable => ofVulnerable(d)
      case d: Diagnostics.Safe       => ofSafe(d.complexity)
      // The fuzz checker throws the exceptions instead of giving the unknown diagnostics.
      // $COVERAGE-OFF$
      case _: Diagnostics.Unknown => sys.error("unreachable")
      // $COVERAGE-ON$

  /** Scores the pattern by the attack of the score before an edit, if it is as bad after the edit. */
  private def ofAttack(pattern: Repair.Pattern, params: Parameters, before: Score)(using ctx: Context): Option[Score] =
    (before.complexity, before.attack) match
      case (complexity: AttackComplexity.Vulnerable, Some(attack)) =>
        Checkers.attackAgain(pattern.ir, pattern.usage, params, complexity, attack).map(ofVulnerable)
      case _ => None

  private def ofVulnerable(d: Diagnostics.Vulnerable): Score =
    Score(1, hotSpots(d.hotspot), d.complexity, Some(d.attack))

  private def hotSpots(hotspot: Hotspot): Set[SourceLocation] =
    hotspot.spots.collect { case Hotspot.Spot(start, end, Hotspot.Hot) => SourceLocation(start, end) }.toSet

  private def ofSafe(complexity: AttackComplexity): Score = Score(0, Set.empty, complexity)
