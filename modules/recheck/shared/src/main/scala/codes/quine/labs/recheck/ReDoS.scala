package codes.quine.labs.recheck

import scala.collection.mutable

import codes.quine.labs.recheck.CheckerRunner.*
import codes.quine.labs.recheck.automaton.Complexity
import codes.quine.labs.recheck.context.CancellationToken
import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.diagnostics.AttackComplexity
import codes.quine.labs.recheck.diagnostics.Diagnostics
import codes.quine.labs.recheck.diagnostics.DiagnosticsState
import codes.quine.labs.recheck.exception.ReDoSException
import codes.quine.labs.recheck.exception.UnsupportedException
import codes.quine.labs.recheck.parameters.Checker
import codes.quine.labs.recheck.parameters.Parameters
import codes.quine.labs.recheck.repair.Keep
import codes.quine.labs.recheck.repair.Repair
import codes.quine.labs.recheck.repair.Rx
import codes.quine.labs.recheck.verification.RuntimeAttacker
import codes.quine.labs.recheck.verification.RuntimeAttacker.Outcome
import codes.quine.labs.resyntax.charset.UChar
import codes.quine.labs.resyntax.dialect.Dialect
import codes.quine.labs.resyntax.ir.IRPattern
import codes.quine.labs.resyntax.ir.build.IRBuildResult

/** ReDoS is a ReDoS checker frontend. */
object ReDoS:

  /** Returns the diagnostics of the given RegExp pattern.
    *
    * The pattern and the flags are of `params.dialect`. The result is the first vulnerable diagnostics whose runtime
    * attack is not run or confirms the attack, or else the safe or unknown diagnostics, with the attacks refuted before
    * them.
    *
    * An attack with the same complexity, spots of its hotspot, and characteristics of its string as a refuted one is
    * skipped (see [[RuntimeAttacker]]). When runtime-attack verification refutes `maxRefutedAttacks` attacks, the
    * result is unknown with [[Diagnostics.ErrorKind.RuntimeAttacksRefuted]]. Before the safe result or this one, the
    * refuted exponential attacks on the nested repeats run again as quadratic ones (see
    * [[RuntimeAttacker.attackNestedRepeats]]).
    */
  def check(
      source: String,
      flags: String,
      params: Parameters = Parameters(),
      token: Option[CancellationToken] = None
  ): Diagnostics =
    given ctx: Context = Context(params.timeout, token, params.logger)
    val state = new DiagnosticsState(source, flags, Diagnostics.Dialect.from(params.dialect))

    try
      val IRBuildResult(ir, usage) = parse(source, flags, params.dialect)
      state.unitMode = Some(ir.unitMode)
      state.usage = Some(usage)
      val runtimeAttacker = runtimeAttackerOf(source, flags, ir, usage, params, state)
      params.checker match
        case Checker.Automaton => checkAutomaton(ir, params, state, runtimeAttacker, mutable.ArrayBuffer.empty)
        case Checker.Fuzz      => checkFuzz(ir, params, state, runtimeAttacker, Seq.empty)
        case Checker.Auto      => checkAuto(ir, params, state, runtimeAttacker)
    catch case ex: ReDoSException => state.unknown(ex)

  /** Returns a better RegExp for the given one, keeping what `keep` tells of its matches.
    *
    * The pattern and the flags are of `params.dialect`. The repair edits the pattern around the hotspots that the
    * checker of `params.checker` finds as [[check]] does, only by the edits that keep the matches of the examples made
    * from the original, until it is safe or no edit makes it better. The result has the complexity of the repaired
    * RegExp, and an input on which the matches differ if they do (see [[Rx.Comparison]]). Without a safe repair keeping
    * what `keep` tells, a safe repair keeping less (the captures without the range of the match, then the range, and
    * then only whether it matches) is the result, whose `comparison.kept` tells what it keeps. The time is limited by
    * `params.repairTimeout`.
    */
  def repair(
      source: String,
      flags: String,
      params: Parameters = Parameters(),
      keep: Keep = Keep.All,
      token: Option[CancellationToken] = None
  ): Rx =
    given ctx: Context = Context(params.repairTimeout, token, params.logger)
    try Repair.run(source, flags, params, keep)
    catch
      case ex: ReDoSException =>
        Rx.Unknown(source, flags, Diagnostics.Dialect.from(params.dialect), Some(Diagnostics.ErrorKind.from(ex)))

  /** Parses the pattern and the flags in the dialect, and builds its IR with the resolved usage (see
    * [[PatternParser]]).
    */
  private[recheck] def parse(source: String, flags: String, dialect: Dialect)(using ctx: Context): IRBuildResult =
    PatternParser.parse(source, flags, dialect)._3

  /** Runs the automaton checker, and returns the diagnostics of its first attack that the runtime does not refute, or
    * the safe ones.
    *
    * `attacks` collects the vulnerable complexities that it finds.
    */
  private def checkAutomaton(
      ir: IRPattern,
      params: Parameters,
      state: DiagnosticsState,
      runtimeAttacker: RuntimeAttacker,
      attacks: mutable.Buffer[Complexity.Vulnerable[UChar]]
  )(using ctx: Context): Diagnostics =
    state.checker = Some(Diagnostics.Checker.Automaton)
    var hasTooLong = false

    // The safe complexities follow the vulnerable ones.
    val (vulnerable, rest) = findAutomatonComplexities(ir, params).span(_.isInstanceOf[Complexity.Vulnerable[?]])
    val diagnostics = vulnerable
      .collect:
        case vul: Complexity.Vulnerable[UChar] => vul
      .flatMap: vul =>
        attacks += vul
        runtimeAttacker.attack(
          vul.toAttackComplexity,
          vul.witness.buildAttackPattern(1, ir.unitMode),
          vul.hotspot
        ) match
          case Outcome.Succeeded(diagnostics)     => Some(diagnostics)
          case Outcome.Refuted | Outcome.Deferred => None
          case Outcome.TooLong                    =>
            hasTooLong = true
            None

    // On `Checker.Auto`, the fuzz checker looks for another attack before them.
    def nested: Option[Diagnostics] =
      if params.checker == Checker.Automaton then runtimeAttacker.attackNestedRepeats() else None

    diagnostics
      .nextOption()
      .orElse(nested)
      .getOrElse:
        if attacks.isEmpty then checkStepBound(ir, params)
        val complexity = rest.nextOption() match
          case Some(safe: Complexity.Safe) if !hasTooLong => safe.toAttackComplexity
          case _                                          => AttackComplexity.Safe(false)
        state.safe(complexity)

  /** Runs the automaton checker, or the fuzz checker if the automaton checker does not support the pattern, and returns
    * its diagnostics.
    *
    * When every attack of the automaton checker is refuted or too long, the fuzz checker looks for another attack.
    * Those attacks are its upper bound and its seeds (see [[FuzzChecker.check]]). If it does not finish, for the time
    * or for the limit of the refuted attacks, the result is the safe diagnostics of the automaton checker, with the
    * attacks refuted by then and the warnings.
    */
  private def checkAuto(
      ir: IRPattern,
      params: Parameters,
      state: DiagnosticsState,
      runtimeAttacker: RuntimeAttacker
  )(using ctx: Context): Diagnostics =
    def isUnfinished(d: Diagnostics): Boolean = d match
      case d: Diagnostics.Unknown =>
        d.error == Diagnostics.ErrorKind.Timeout || d.error == Diagnostics.ErrorKind.RuntimeAttacksRefuted
      case _ => false

    val attacks = mutable.ArrayBuffer.empty[Complexity.Vulnerable[UChar]]
    val diagnostics =
      try checkAutomaton(ir, params, state, runtimeAttacker, attacks)
      catch case _: UnsupportedException => checkFuzz(ir, params, state, runtimeAttacker, Seq.empty)
    diagnostics match
      case safe: Diagnostics.Safe if safe.checker == Diagnostics.Checker.Automaton && attacks.nonEmpty =>
        ctx.log("auto: retry with the fuzz checker")
        val retried =
          try checkFuzz(ir, params, state, runtimeAttacker, attacks.toSeq)
          catch case ex: ReDoSException => state.unknown(ex)
        if isUnfinished(retried) then
          ctx.log("auto: the fuzz checker did not finish")
          safe.copy(refutedAttacks = state.refutedAttacks.toSeq, warnings = state.warnings.toSeq)
        else retried
      case _ => diagnostics
