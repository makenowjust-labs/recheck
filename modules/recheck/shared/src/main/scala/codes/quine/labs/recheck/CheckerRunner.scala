package codes.quine.labs.recheck

import scala.util.Random

import codes.quine.labs.recheck.automaton.AutomatonChecker
import codes.quine.labs.recheck.automaton.Complexity
import codes.quine.labs.recheck.automaton.EpsNFABuilder
import codes.quine.labs.recheck.automaton.StepBound
import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.diagnostics.AttackComplexity
import codes.quine.labs.recheck.diagnostics.AttackPattern
import codes.quine.labs.recheck.diagnostics.Diagnostics
import codes.quine.labs.recheck.diagnostics.DiagnosticsState
import codes.quine.labs.recheck.diagnostics.Warning
import codes.quine.labs.recheck.exception.UnsupportedException
import codes.quine.labs.recheck.fuzz.Attacker
import codes.quine.labs.recheck.fuzz.FuzzChecker
import codes.quine.labs.recheck.fuzz.FuzzProgram
import codes.quine.labs.recheck.parameters.Checker
import codes.quine.labs.recheck.parameters.Parameters
import codes.quine.labs.recheck.verification.RuntimeAttackExecutor
import codes.quine.labs.recheck.verification.RuntimeAttacker
import codes.quine.labs.resyntax.charset.UChar
import codes.quine.labs.resyntax.dialect.UsageKind
import codes.quine.labs.resyntax.ir.IRPattern
import codes.quine.labs.resyntax.ir.IRRequiredLiterals

/** CheckerRunner runs the automaton checker and the fuzz checker by the parameters, for the checks and the repairs of
  * [[ReDoS]].
  */
private[recheck] object CheckerRunner:

  /** Returns the runtime attacker of the checking of the pattern, which runs the attack strings on the runtime of the
    * dialect.
    */
  def runtimeAttackerOf(
      source: String,
      flags: String,
      ir: IRPattern,
      usage: UsageKind,
      params: Parameters,
      state: DiagnosticsState
  )(using ctx: Context): RuntimeAttacker =
    val execute = (attack: AttackPattern) =>
      if params.runtimeAttack then
        val result = RuntimeAttackExecutor.execute(
          source,
          flags,
          params.dialect,
          ir.unitMode,
          usage,
          attack,
          runtimeAttackCommand = params.runtimeAttackCommand,
          runtimeAttackCompileTimeout = params.runtimeAttackCompileTimeout,
          runtimeAttackTimeout = params.runtimeAttackTimeout
        )
        for reason <- result.left do state.warnings += Warning.RuntimeAttackUnsupported(reason)
        result.toOption
      else None
    // Only the verification uses them.
    val (readStarts, nestedRepeats, sets, requiredLiterals) =
      if params.runtimeAttack then
        (
          ir.readStartLocations(params.maxRefutedAttackPartSize),
          ir.nestedRepeatLocations,
          RuntimeAttacker.characteristicSets(ir, params.attackStringCharacteristics),
          ir.requiredLiterals
        )
      else (Set.empty, Set.empty, Seq.empty, IRRequiredLiterals.empty)
    new RuntimeAttacker(
      state,
      execute,
      readStarts,
      nestedRepeats,
      sets,
      requiredLiterals,
      ir.unitMode,
      limit = params.runtimeAttackLimit,
      maxSize = params.maxRuntimeAttackStringSize,
      maxRefutedAttacks = params.maxRefutedAttacks
    )

  /** Finds the complexities by the automaton checker, the vulnerable ones from the worst followed by the safe one if
    * any.
    *
    * It throws [[UnsupportedException]] when it gives up.
    */
  def findAutomatonComplexities(ir: IRPattern, params: Parameters)(using
      ctx: Context
  ): Iterator[Complexity[UChar]] =
    import params.*
    val maxNFASize = if checker == Checker.Auto then params.maxNFASize else Int.MaxValue
    val maxDFASize = if checker == Checker.Auto then params.maxDFASize else Int.MaxValue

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
        EpsNFABuilder.build(ir, Set.empty, maxBackReferenceStrings = maxBackReferenceStrings, maxNFASize = maxNFASize)
      val orderedNFA = epsNFA.toOrderedNFA(false, maxDFASize = maxDFASize, maxNFASize = maxNFASize).rename
      AutomatonChecker.check(
        epsNFA.restrictInputs(orderedNFA).mapAlphabet(alphabetRepresentative.of),
        false,
        maxDFASize = maxDFASize,
        maxNFASize = maxNFASize
      )

  /** Checks the steps of a pattern without vulnerable complexities on [[Checker.Auto]], since the automaton checker
    * does not tell a large constant (e.g. the `3^20` paths of `(?:a|a|a){20}`).
    *
    * It throws [[UnsupportedException]] when they may reach an attack limit.
    */
  def checkStepBound(ir: IRPattern, params: Parameters)(using ctx: Context): Unit =
    import params.*
    def reaches: Boolean = StepBound.reaches(
      ir,
      attackLimit = attackLimit,
      exponentialAttackLimit = exponentialAttackLimit,
      maxGeneStringSize = maxGeneStringSize,
      maxNFASize = maxNFASize,
      maxRepeatCount = maxRepeatCount
    )
    if checker == Checker.Auto && reaches then
      ctx.log("auto: exceed the attack limit")
      throw UnsupportedException("The pattern takes too many steps")

  /** Runs the fuzz checker, and returns the diagnostics of its first attack that the runtime does not refute, or the
    * safe ones.
    *
    * `automatonAttacks` are the attacks that the automaton checker found, which are the upper bound if there is any
    * (see [[FuzzChecker.check]]).
    */
  def checkFuzz(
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
      dynamicSeedingLimit = dynamicSeedingLimit,
      dynamicSeedingTimeout = dynamicSeedingTimeout,
      exponentialAttackLimit = exponentialAttackLimit,
      incubationLimit = incubationLimit,
      incubationTimeout = incubationTimeout,
      maxAttackCandidates = maxAttackCandidates,
      maxAttackStringSize = maxAttackStringSize,
      maxBoostRounds = maxBoostRounds,
      maxDegree = maxDegree,
      maxExtensionVMIteration = maxExtensionVMIteration,
      maxExtraDegree = maxExtraDegree,
      maxGeneStringSize = maxGeneStringSize,
      maxGenerationSize = maxGenerationSize,
      maxIncubationBoundedWidth = maxIncubationBoundedWidth,
      maxInitialGenerationSize = maxInitialGenerationSize,
      maxIteration = maxIteration,
      maxNFASize = maxNFASize,
      maxRepeatCount = maxRepeatCount,
      maxSimpleRepeatCount = maxSimpleRepeatCount,
      mutationSize = mutationSize
    )
    // The fuzzing starts on the first iteration, so the diagnostics of an error in it have the upper bound.
    state.upperBound = upperBound
    results.nextOption().orElse(runtimeAttacker.attackNestedRepeats()).getOrElse(state.safe(safeComplexity))

  /** Runs the fuzz checker as [[ReDoS.check]] does, but without runtime attacks, and returns its diagnostics. */
  def checkFuzzWithoutRuntimeAttacks(ir: IRPattern, usage: UsageKind, params: Parameters)(using
      ctx: Context
  ): Diagnostics =
    val (state, runtimeAttacker) = withoutRuntimeAttacks(ir, usage, params)
    checkFuzz(ir, params, state, runtimeAttacker, Seq.empty)

  /** Runs the attack on a similar pattern again without runtime attacks (see [[Attacker.attackAgain]]). */
  def attackAgain(
      ir: IRPattern,
      usage: UsageKind,
      params: Parameters,
      complexity: AttackComplexity.Vulnerable,
      attack: AttackPattern
  )(using ctx: Context): Option[Diagnostics.Vulnerable] =
    import params.*
    val (_, runtimeAttacker) = withoutRuntimeAttacks(ir, usage, params)
    Attacker.attackAgain(
      ir,
      FuzzProgram.from(ir),
      runtimeAttacker,
      complexity,
      attack,
      accelerationHitRatio = accelerationHitRatio,
      accelerationMode = accelerationMode,
      alphabetRepresentative = alphabetRepresentative,
      attackLimit = attackLimit,
      attackTimeout = attackTimeout,
      boundedWidthRatio = boundedWidthRatio,
      exponentialAttackLimit = exponentialAttackLimit,
      incubationLimit = incubationLimit,
      incubationTimeout = incubationTimeout,
      maxAttackStringSize = maxAttackStringSize,
      maxBoostRounds = maxBoostRounds,
      maxDegree = maxDegree,
      maxExtensionVMIteration = maxExtensionVMIteration,
      maxExtraDegree = maxExtraDegree,
      maxGeneStringSize = maxGeneStringSize,
      maxIncubationBoundedWidth = maxIncubationBoundedWidth
    )

  /** Returns the state of the diagnostics and the runtime attacker for a check without runtime attacks. */
  private def withoutRuntimeAttacks(ir: IRPattern, usage: UsageKind, params: Parameters)(using
      ctx: Context
  ): (DiagnosticsState, RuntimeAttacker) =
    val state = new DiagnosticsState("", "", Diagnostics.Dialect.from(params.dialect))
    state.unitMode = Some(ir.unitMode)
    state.usage = Some(usage)
    state.checker = Some(Diagnostics.Checker.Fuzz)
    (state, runtimeAttackerOf("", "", ir, usage, params.copy(runtimeAttack = false), state))
