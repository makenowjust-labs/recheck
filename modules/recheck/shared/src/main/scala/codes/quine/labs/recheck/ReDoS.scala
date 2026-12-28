package codes.quine.labs.recheck

import scala.collection.mutable
import scala.util.Random

import codes.quine.labs.recheck.automaton.AutomatonChecker
import codes.quine.labs.recheck.automaton.Complexity
import codes.quine.labs.recheck.automaton.EpsNFABuilder
import codes.quine.labs.recheck.automaton.StepBound
import codes.quine.labs.recheck.context.CancellationToken
import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.diagnostics.AttackComplexity
import codes.quine.labs.recheck.diagnostics.AttackPattern
import codes.quine.labs.recheck.diagnostics.Diagnostics
import codes.quine.labs.recheck.diagnostics.DiagnosticsState
import codes.quine.labs.recheck.exception.InvalidRegExpException
import codes.quine.labs.recheck.exception.ReDoSException
import codes.quine.labs.recheck.exception.UnsupportedException
import codes.quine.labs.recheck.fuzz.FuzzChecker
import codes.quine.labs.recheck.fuzz.FuzzProgram
import codes.quine.labs.recheck.parameters.Checker
import codes.quine.labs.recheck.parameters.Parameters
import codes.quine.labs.recheck.verification.RuntimeAttackExecutor
import codes.quine.labs.recheck.verification.RuntimeAttacker
import codes.quine.labs.recheck.verification.RuntimeAttacker.Outcome
import codes.quine.labs.resyntax.ast.FlagSet
import codes.quine.labs.resyntax.ast.FlagSetException
import codes.quine.labs.resyntax.charset.UChar
import codes.quine.labs.resyntax.dialect.Dialect
import codes.quine.labs.resyntax.dialect.UsageKind
import codes.quine.labs.resyntax.ir.IRPattern
import codes.quine.labs.resyntax.ir.build.IRBuilder
import codes.quine.labs.resyntax.ir.build.IRBuildingException
import codes.quine.labs.resyntax.ir.build.MultiFoldingLimitException
import codes.quine.labs.resyntax.parser.NestingLimitException
import codes.quine.labs.resyntax.parser.ParseResult
import codes.quine.labs.resyntax.parser.Parser
import codes.quine.labs.resyntax.parser.ParsingException
import codes.quine.labs.resyntax.parser.SplitCharacterException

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
    * result is unknown with [[Diagnostics.ErrorKind.RuntimeAttacksRefuted]].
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
      val ir = parse(source, flags, params.dialect)
      state.unitMode = Some(ir.mode)
      state.usage = Some(usageOf(params.dialect, ir))
      val runtimeAttacker = runtimeAttackerOf(source, flags, ir, params, state)
      params.checker match
        case Checker.Automaton => checkAutomaton(ir, params, state, runtimeAttacker, mutable.ArrayBuffer.empty)
        case Checker.Fuzz      => checkFuzz(ir, params, state, runtimeAttacker, Seq.empty)
        case Checker.Auto      => checkAuto(ir, params, state, runtimeAttacker)
    catch case ex: ReDoSException => state.unknown(ex)

  /** Returns the runtime attacker of the checking of the pattern, which runs the attack strings on the runtime of the
    * dialect.
    */
  private def runtimeAttackerOf(
      source: String,
      flags: String,
      ir: IRPattern,
      params: Parameters,
      state: DiagnosticsState
  )(using ctx: Context): RuntimeAttacker =
    val execute = (attack: AttackPattern) =>
      if params.runtimeAttack then
        RuntimeAttackExecutor.execute(
          source,
          flags,
          params.dialect,
          ir.mode,
          usageOf(params.dialect, ir),
          attack,
          runtimeAttackCommand = params.runtimeAttackCommand,
          runtimeAttackCompileTimeout = params.runtimeAttackCompileTimeout,
          runtimeAttackTimeout = params.runtimeAttackTimeout
        )
      else None
    new RuntimeAttacker(
      state,
      execute,
      ir.readStartLocations(params.maxRefutedAttackPartSize),
      RuntimeAttacker.characteristicSets(ir, params.attackStringCharacteristics),
      ir.mode,
      limit = params.runtimeAttackLimit,
      maxSize = params.maxRuntimeAttackStringSize,
      maxRefutedAttacks = params.maxRefutedAttacks
    )

  /** Parses the pattern and the flags in the dialect, and builds its IR.
    *
    * It throws [[InvalidRegExpException]] on an invalid pattern, and [[UnsupportedException]] on a pattern nested too
    * deeply, with a character split across nodes, or with too many multi-character case foldings in a literal.
    */
  private[recheck] def parse(source: String, flags: String, dialect: Dialect)(using ctx: Context): IRPattern =
    ctx.log("parse: start")
    val flagSet = ctx.interrupt(parseFlags(flags, dialect))
    val result = ctx.interrupt(parseSource(source, flagSet, dialect))
    val ir = ctx.interrupt(buildIR(result, flagSet, dialect))
    ctx.log(s"parse: finish\n  pattern: /$source/$flags")
    ir

  /** Returns the usage that the pattern is checked for, where `Auto` is `MatchLoop` if the IR repeats the search. */
  private[recheck] def usageOf(dialect: Dialect, ir: IRPattern): Diagnostics.Usage = dialect.usageKind match
    case UsageKind.Auto =>
      if ir.matchLoop.isDefined then Diagnostics.Usage.MatchLoop else Diagnostics.Usage.Match
    case UsageKind.Match               => Diagnostics.Usage.Match
    case UsageKind.PrefixMatch         => Diagnostics.Usage.PrefixMatch
    case UsageKind.FullMatch           => Diagnostics.Usage.FullMatch
    case UsageKind.MatchLoop           => Diagnostics.Usage.MatchLoop
    case UsageKind.ContiguousMatchLoop => Diagnostics.Usage.ContiguousMatchLoop

  private def parseFlags(flags: String, dialect: Dialect): FlagSet =
    try FlagSet.parse(flags, dialect)
    catch case ex: FlagSetException => throw new InvalidRegExpException(ex.getMessage)

  private def parseSource(source: String, flagSet: FlagSet, dialect: Dialect): ParseResult =
    try Parser.parse(source, flagSet, dialect)
    catch
      case ex: ParsingException        => throw new InvalidRegExpException(ex.getMessage)
      case ex: NestingLimitException   => throw new UnsupportedException(ex.getMessage)
      case ex: SplitCharacterException => throw new UnsupportedException(ex.getMessage)

  private def buildIR(result: ParseResult, flagSet: FlagSet, dialect: Dialect): IRPattern =
    try IRBuilder.build(result, flagSet, dialect)
    catch
      case ex: IRBuildingException        => throw new InvalidRegExpException(ex.getMessage)
      case ex: MultiFoldingLimitException => throw new UnsupportedException(ex.getMessage)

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
    import params.*
    state.checker = Some(Diagnostics.Checker.Automaton)
    val maxNFASize = if checker == Checker.Auto then params.maxNFASize else Int.MaxValue
    val maxDFASize = if checker == Checker.Auto then params.maxDFASize else Int.MaxValue

    def complexities: Iterator[Complexity[UChar]] =
      if checker == Checker.Auto && ir.repeatCount >= maxRepeatCount then
        ctx.log("auto: exceed maxRepeatCount")
        throw UnsupportedException("The pattern contains too many repeat")
      else if ir.isBounded then
        ctx.log("automaton: constant pattern")
        Iterator.empty
      else if checker == Checker.Auto && ir.size >= maxPatternSize then
        ctx.log("auto: exceed maxPatternSize")
        throw UnsupportedException("The pattern is too large")
      else
        val epsNFA =
          EpsNFABuilder.build(ir, maxBackReferenceStrings = maxBackReferenceStrings, maxNFASize = maxNFASize)
        val orderedNFA = epsNFA.toOrderedNFA(false, maxDFASize = maxDFASize, maxNFASize = maxNFASize).rename
        AutomatonChecker.check(
          epsNFA.restrictInputs(orderedNFA).mapAlphabet(alphabetRepresentative.of),
          false,
          maxDFASize = maxDFASize,
          maxNFASize = maxNFASize
        )

    var hasTooLong = false

    // The safe complexities follow the vulnerable ones.
    val (vulnerable, rest) = complexities.span(_.isInstanceOf[Complexity.Vulnerable[?]])
    val diagnostics = vulnerable
      .collect:
        case vul: Complexity.Vulnerable[UChar] => vul
      .flatMap: vul =>
        attacks += vul
        runtimeAttacker.attack(vul.toAttackComplexity, vul.witness.buildAttackPattern(1, ir.mode), vul.hotspot) match
          case Outcome.Succeeded(diagnostics) => Some(diagnostics)
          case Outcome.Refuted                => None
          case Outcome.TooLong                =>
            hasTooLong = true
            None

    diagnostics
      .nextOption()
      .getOrElse:
        // The automaton checker does not tell a large constant (e.g. the `3^20` paths of `(?:a|a|a){20}`).
        def reaches: Boolean = StepBound.reaches(
          ir,
          attackLimit = attackLimit,
          exponentialAttackLimit = exponentialAttackLimit,
          maxGeneStringSize = maxGeneStringSize,
          maxNFASize = maxNFASize,
          maxRepeatCount = maxRepeatCount
        )
        if checker == Checker.Auto && attacks.isEmpty && reaches then
          ctx.log("auto: exceed the attack limit")
          throw UnsupportedException("The pattern takes too many steps")
        val complexity = rest.nextOption() match
          case Some(safe: Complexity.Safe) if !hasTooLong => safe.toAttackComplexity
          case _                                          => AttackComplexity.Safe(false)
        state.safe(complexity)

  /** Runs the fuzz checker, and returns the diagnostics of its first attack that the runtime does not refute, or the
    * safe ones.
    *
    * `automatonAttacks` are the attacks that the automaton checker found, which are the upper bound if there is any
    * (see [[FuzzChecker.check]]).
    */
  private def checkFuzz(
      ir: IRPattern,
      params: Parameters,
      state: DiagnosticsState,
      runtimeAttacker: RuntimeAttacker,
      automatonAttacks: Seq[Complexity.Vulnerable[UChar]]
  )(using ctx: Context): Diagnostics =
    import params.*
    state.checker = Some(Diagnostics.Checker.Fuzz)
    val (results, safeComplexity, upperBound) = FuzzChecker.check(
      ir,
      FuzzProgram.from(ir),
      new Random(randomSeed),
      runtimeAttacker,
      automatonAttacks,
      accelerationHitRatio = accelerationHitRatio,
      accelerationMode = accelerationMode,
      alphabetRepresentative = alphabetRepresentative,
      attackLimit = attackLimit,
      attackTimeout = attackTimeout,
      boundedWidthRatio = boundedWidthRatio,
      crossoverSize = crossoverSize,
      exponentialAttackLimit = exponentialAttackLimit,
      incubationLimit = incubationLimit,
      incubationTimeout = incubationTimeout,
      maxAttackCandidates = maxAttackCandidates,
      maxAttackStringSize = maxAttackStringSize,
      maxBoostIteration = maxBoostIteration,
      maxDegree = maxDegree,
      maxExtraDegree = maxExtraDegree,
      maxGeneStringSize = maxGeneStringSize,
      maxGenerationSize = maxGenerationSize,
      maxIncubationBoundedWidth = maxIncubationBoundedWidth,
      maxInitialGenerationSize = maxInitialGenerationSize,
      maxIteration = maxIteration,
      maxNFASize = maxNFASize,
      maxRepeatCount = maxRepeatCount,
      maxSimpleRepeatCount = maxSimpleRepeatCount,
      mutationSize = mutationSize,
      seeder = seeder,
      seedingLimit = seedingLimit,
      seedingTimeout = seedingTimeout
    )
    // The fuzzing starts on the first iteration, so the diagnostics of an error in it have the upper bound.
    state.upperBound = upperBound
    results.nextOption().getOrElse(state.safe(safeComplexity))

  /** Runs the automaton checker, or the fuzz checker if the automaton checker does not support the pattern, and returns
    * its diagnostics.
    *
    * When every attack of the automaton checker is refuted or too long, the fuzz checker looks for another attack.
    * Those attacks are its upper bound and its seeds (see [[FuzzChecker.check]]). If it does not finish, for the time
    * or for the limit of the refuted attacks, the result is the safe diagnostics of the automaton checker, with the
    * attacks refuted by then.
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
          safe.copy(refutedAttacks = state.refutedAttacks.toSeq)
        else retried
      case _ => diagnostics
