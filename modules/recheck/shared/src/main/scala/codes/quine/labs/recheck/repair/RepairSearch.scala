package codes.quine.labs.recheck
package repair

import scala.annotation.tailrec
import scala.collection.mutable

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.diagnostics.AttackComplexity
import codes.quine.labs.recheck.diagnostics.AttackPattern
import codes.quine.labs.recheck.exception.TimeoutException
import codes.quine.labs.recheck.exception.UnsupportedException
import codes.quine.labs.recheck.parameters.Parameters
import codes.quine.labs.recheck.repair.RepairSearch.*
import codes.quine.labs.recheck.vm.Interpreter
import codes.quine.labs.recheck.vm.ProgramBuilder
import codes.quine.labs.resyntax.ast.SourceLocation
import codes.quine.labs.resyntax.charset.UString
import codes.quine.labs.resyntax.ir.IRPattern

/** RepairSearch searches for a safe pattern by edits around the hotspots that extracts the same from the examples of
  * the original (see [[ExampleSet]]), where `captures` are the indices of the captures to keep and `0` is the whole
  * match.
  *
  * The checker of `params` checks the original and the result as [[ReDoS.check]] does, so a safe result is what it
  * finds safe, and [[RepairCache]] scores the edits with a smaller fuzzing. Each round drops the edits that change an
  * example, and takes a safe one of the rest, or else the best one by the complexity after it. Of the edits keeping the
  * complexity that the fuzz checker finds, the ones on which some attack strings of the search work no more are better.
  * Without a better edit, it tries the next edits after each of the first [[MaxNeutral]] edits keeping the score, up to
  * [[MaxNeutralDepth]] of them in turn, and takes them if they end better. It stops when the pattern is safe, no edit
  * makes it better, or after [[MaxRounds]] rounds. An edit may remove a capture not kept, which renumbers the later
  * ones.
  *
  * When the time runs out after a round, the result is the pattern of the rounds so far. Its complexity is the score of
  * the edit if the time does not allow checking it, and it is compared with the original only if the time allows.
  */
private[repair] final class RepairSearch(
    original: Repair.Pattern,
    captures: Seq[Int],
    params: Parameters,
    cache: RepairCache
)(using ctx: Context):

  /** The shortened attack strings that the fuzz checker finds in the search. */
  private val attacks = mutable.LinkedHashSet.empty[UString]

  /** The edits chosen from the states with the neutral edits left. */
  private val steps = mutable.Map.empty[(State, Int), Option[State]]

  /** Runs the search.
    *
    * It throws [[UnsupportedException]] when the checker does not support the original pattern.
    */
  def run(): Result =
    cache.checkedScoreOf(original) match
      case None                        => throw new UnsupportedException("the checker cannot check the pattern")
      case Some(score) if score.isSafe => Result.Safe
      case Some(score)                 =>
        val started = System.nanoTime()
        val examples = ExampleSet(captures, cache.examplesOf(original))
        ctx.log(s"repair: ${examples.examples.size} examples made in ${millisFrom(started)} ms")
        attacks ++= score.attack.map(shorten)
        val fixed = checkedLoop(State(original, captures, score), examples, 0)
        if fixed.pattern eq original then Result.NotFound
        else
          ctx.log("repair: comparison with the original")
          val comparison =
            try compare(fixed)
            catch case _: TimeoutException => Rx.ComparisonKind.Unknown
          Result.Repaired(fixed.pattern, fixed.indices, fixed.score.complexity, comparison)

  /** Returns the state after the rounds from `current` with the score as [[ReDoS.check]] does, which finds
    * vulnerabilities that the smaller fuzzing of the rounds does not. The rounds go on from the ones that it finds.
    */
  @tailrec
  private def checkedLoop(current: State, examples: ExampleSet, round: Int): State =
    val (fixed, next) = loop(current, examples, round)
    if (fixed eq current) || !fixed.score.complexity.isFuzz then fixed
    else
      ctx.log("repair: check of the result")
      val score =
        try cache.checkedScoreOf(fixed.pattern).getOrElse(fixed.score)
        catch case _: TimeoutException => fixed.score
      val checked = fixed.copy(score = score)
      attacks ++= score.attack.map(shorten)
      // The rounds have already tried the edits around the same spots.
      if score.isSafe || score.spots == fixed.score.spots then checked else checkedLoop(checked, examples, next)

  /** Returns the state after the rounds from `current` with the number of the next round. */
  @tailrec
  private def loop(current: State, examples: ExampleSet, round: Int): (State, Int) =
    if current.score.isSafe || round >= MaxRounds then (current, round)
    else
      ctx.log(s"repair: round $round from /${current.pattern.source}/")
      // A round without the time keeps the pattern of the rounds so far, if any.
      val chosen =
        try step(current, examples, MaxNeutralDepth)
        catch case _: TimeoutException if round > 0 => None
      chosen match
        case Some(next) => loop(next, examples, round + 1)
        case None       => (current, round)

  /** Returns the best edit of the round, which may follow up to `neutral` edits keeping the score. */
  private def step(current: State, examples: ExampleSet, neutral: Int): Option[State] =
    // Edits in other orders make the same pattern.
    steps.getOrElseUpdate((current, neutral), newStep(current, examples, neutral))

  private def newStep(current: State, examples: ExampleSet, neutral: Int): Option[State] =
    var scoring = 0L
    var scored = 0

    def growth(next: Repair.Pattern): Int = next.source.length - current.pattern.source.length

    // The edits are scored only when they are necessary.
    val scoredEdits = LazyList
      .from(editsKeeping(current, examples).sortBy(e => (e.candidate.isFallback, growth(e.pattern))))
      .flatMap: edit =>
        val started = System.nanoTime()
        val score =
          try cache.editedScoreOf(edit.pattern, current.score)
          finally
            scoring += System.nanoTime() - started
            scored += 1
        ctx.log:
          val result = score.fold("unsupported")(_.complexity.toString)
          s"repair: score $result in ${millisFrom(started)} ms of /${edit.pattern.source}/"
        attacks ++= score.flatMap(_.attack).map(shorten)
        score.map(score => (State(edit.pattern, edit.indices, score), edit.candidate))

    // The edits to choose are few, so the many examples after a match are only for them.
    def isKeptAfterMatch(next: State): Boolean =
      examples.areKeptAfterMatch(cache.extractorOf(next.pattern), next.indices)

    val chosen = scoredEdits
      .find((next, _) => next.score.isSafe && isKeptAfterMatch(next))
      .orElse:
        scoredEdits
          .filter((next, _) => isBetter(next, current) && isKeptAfterMatch(next))
          .minByOption: (next, candidate) =>
            (
              next.score.degree,
              candidate.isFallback,
              next.score.count,
              next.score.complexity.isFuzz,
              growth(next.pattern)
            )
      .map(_._1)
    ctx.log(s"repair: $scored scored in ${scoring / 1000000} ms")

    // An edit keeping the score may make way for another, as the two together repair
    // `; (SAMSUNG-)([A-Za-z0-9\-]+).* Build/` though neither does alone.
    def afterNeutral: Option[State] =
      scoredEdits
        .map(_._1)
        .filter: next =>
          !(next.score > current.score) && !(current.score > next.score) && isKeptAfterMatch(next)
        .take(MaxNeutral)
        .flatMap: next =>
          ctx.log(s"repair: edits after /${next.pattern.source}/")
          step(next, examples, neutral - 1).filter(isBetter(_, current))
        .headOption

    chosen.orElse(if neutral == 0 then None else afterNeutral)

  /** Returns the edits of the pattern that keep the examples, in the order that breaks the ties of the scores. */
  private def editsKeeping(current: State, examples: ExampleSet): Seq[Edit] =
    val candidates = current.pattern.candidates(current.score.spots, current.indices.toSet)
    val started = System.nanoTime()

    def editOf(candidate: Candidate): Option[Edit] =
      for
        next <- current.pattern.edited(candidate.node)
        indices = indicesAfter(current, next, candidate.removedCaptures)
        if examples.areKept(cache.extractorOf(next), indices)
      yield Edit(next, indices, candidate)

    val edits = candidates.foldLeft(Vector.empty[Edit]): (edits, candidate) =>
      if candidate.insteadOf.exists(node => edits.exists(_.candidate.node == node)) then edits
      else edits ++ editOf(candidate)
    ctx.log:
      s"""|repair: ${edits.size} of ${candidates.size} candidates keep the examples,
          |  tested in ${millisFrom(started)} ms""".stripMargin
    edits

  /** Returns the indices of the captures in the edited pattern.
    *
    * The dialects number the groups in their own ways (e.g. `(?<5>a)` of .NET), but an edit keeps the order of the
    * groups. An index without a group (e.g. `0`) stays.
    */
  private def indicesAfter(current: State, next: Repair.Pattern, removed: Seq[SourceLocation]): Seq[Int] =
    val before = current.pattern.ir.captureGroups.filterNot(group => removed.contains(group.loc))
    val renumbered = before.map(_.index).zip(next.ir.captureGroups.map(_.index)).toMap
    current.indices.map(i => renumbered.getOrElse(i, i))

  /** Tests whether `next` is better by the scores, or else has fewer of the attacks, as the fuzz checker finds only one
    * of those of the same complexity.
    */
  private def isBetter(next: State, current: State): Boolean =
    val (a, b) = (next.score, current.score)
    a > b || (a.degree == b.degree && a.attack.nonEmpty && b.attack.nonEmpty &&
      isWeakened(next.pattern, current.pattern) && !isWeakened(current.pattern, next.pattern))

  /** Tests whether any of the attack strings takes far fewer steps on `a` than on `b`. */
  private def isWeakened(a: Repair.Pattern, b: Repair.Pattern): Boolean =
    attacks.exists(attack => cache.stepsOf(a, attack) * MinWeakening < cache.stepsOf(b, attack))

  /** Compares the matches of the repaired pattern with the ones of the original. */
  private def compare(fixed: State): Rx.ComparisonKind =
    try
      Equivalence
        .findCounterexample(
          original.ir,
          fixed.pattern.ir,
          captures.zip(fixed.indices),
          maxBackReferenceStrings = params.maxBackReferenceStrings,
          maxDFASize = params.maxDFASize,
          maxNFASize = params.maxNFASize
        )
        .fold(Rx.ComparisonKind.Same): input =>
          ctx.log("repair: matches on the counterexample")
          val options = Interpreter.Options(limit = Int.MaxValue, accelerationHitRatio = params.accelerationHitRatio)
          differenceOn(
            input,
            matchesOf(original.ir, captures, input, options),
            matchesOf(fixed.pattern.ir, fixed.indices, input, options)
          )
    catch case _: UnsupportedException => Rx.ComparisonKind.Unknown

private[repair] object RepairSearch:

  /** Result is a result of the search. */
  enum Result:

    /** Safe is the result for a pattern without vulnerabilities. */
    case Safe

    /** Repaired has a better pattern, the indices of the kept captures in it, its complexity, and how it compares with
      * the original.
      */
    case Repaired(
        pattern: Repair.Pattern,
        captures: Seq[Int],
        complexity: AttackComplexity,
        comparison: Rx.ComparisonKind
    )

    /** NotFound is the result when no edit makes the pattern better. */
    case NotFound

    def isSafe: Boolean = this match
      case Result.Safe                          => true
      case Result.Repaired(_, _, complexity, _) => complexity.isInstanceOf[AttackComplexity.Safe]
      case Result.NotFound                      => false

  /** State is a pattern of the search, with the indices of the kept captures in it and its score. */
  private final case class State(pattern: Repair.Pattern, indices: Seq[Int], score: Score)

  /** Edit is a pattern that a candidate makes, with the indices of the kept captures in it. */
  private final case class Edit(pattern: Repair.Pattern, indices: Seq[Int], candidate: Candidate)

  /** Returns the ranges of the captures of the indices in each match on the input, or in the first one without the
    * indices, which tells whether the pattern matches.
    *
    * It throws [[UnsupportedException]] when the steps reach the limit, which does not tell whether it matches.
    */
  def matchesOf(ir: IRPattern, indices: Seq[Int], input: UString, options: Interpreter.Options)(using
      ctx: Context
  ): Seq[Seq[Option[(Int, Int)]]] =
    val result = Interpreter.run(ProgramBuilder.build(ir, false), input, options.copy(needsMatchCaptures = true))
    if result.status == Interpreter.Status.Limit then throw new UnsupportedException("match with too many steps")
    val matches =
      result.matchCaptures.map(cs => indices.map(i => Option.when(cs(2 * i) >= 0)((cs(2 * i), cs(2 * i + 1)))))
    if indices.isEmpty then matches.take(1) else matches

  /** Returns the comparison by the first matches that differ on a counterexample, which the interpreter may not find.
    */
  def differenceOn(
      input: UString,
      original: Seq[Seq[Option[(Int, Int)]]],
      repaired: Seq[Seq[Option[(Int, Int)]]]
  ): Rx.ComparisonKind =
    original
      .map(Some(_))
      .zipAll(repaired.map(Some(_)), None, None)
      .find(_ != _)
      .fold(Rx.ComparisonKind.Unknown)((a, b) => Rx.ComparisonKind.Different(Rx.Counterexample(input, a, b)))

  /** The rounds of edits that a search tries at most. */
  val MaxRounds = 8

  /** The edits keeping the score that a round tries another edit after at most, without a better edit. */
  val MaxNeutral = 4

  /** The edits keeping the score that a round takes in turn at most before a better edit. */
  val MaxNeutralDepth = 2

  /** The size of the repeated parts of an attack string that compares two patterns. */
  val ShortAttackSize = 1000

  /** How many times fewer the steps on an attack string are at least where the attack is gone. */
  val MinWeakening = 4

  private def shorten(attack: AttackPattern): UString =
    attack.copy(n = (ShortAttackSize / attack.repeatSize.max(1)).max(1)).asUString

  private def millisFrom(started: Long): Long = (System.nanoTime() - started) / 1000000
