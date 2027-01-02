package codes.quine.labs.recheck.vm

import scala.annotation.tailrec
import scala.collection.mutable
import scala.compiletime.uninitialized
import scala.concurrent.duration.Duration
import scala.util.control.NoStackTrace
import scala.util.hashing.MurmurHash3

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.exception.TimeoutException
import codes.quine.labs.recheck.vm.Inst.AssertKind
import codes.quine.labs.recheck.vm.Inst.Barrier
import codes.quine.labs.recheck.vm.Inst.ReadKind
import codes.quine.labs.recheck.vm.Inst.VerbKind
import codes.quine.labs.recheck.vm.Interpreter.Acceleration
import codes.quine.labs.recheck.vm.Interpreter.CoverageItem
import codes.quine.labs.recheck.vm.Interpreter.CoverageLocation
import codes.quine.labs.recheck.vm.Interpreter.Diff
import codes.quine.labs.recheck.vm.Interpreter.FailedPoint
import codes.quine.labs.recheck.vm.Interpreter.Junction
import codes.quine.labs.recheck.vm.Interpreter.LimitException
import codes.quine.labs.recheck.vm.Interpreter.MatchState
import codes.quine.labs.recheck.vm.Interpreter.Options
import codes.quine.labs.recheck.vm.Interpreter.Result
import codes.quine.labs.recheck.vm.Interpreter.Status
import codes.quine.labs.recheck.vm.Interpreter.UCode
import codes.quine.labs.resyntax.ast.SourceLocation
import codes.quine.labs.resyntax.charset.CharSet
import codes.quine.labs.resyntax.charset.UChar
import codes.quine.labs.resyntax.charset.UString
import codes.quine.labs.resyntax.dialect.LineTerminatorSet
import codes.quine.labs.resyntax.ir.IRBackReferenceChoice
import codes.quine.labs.resyntax.ir.IRBackReferenceFolding
import codes.quine.labs.resyntax.ir.IRCaseEquivalence
import codes.quine.labs.resyntax.ir.IRLineBeginAtEnd
import codes.quine.labs.resyntax.ir.IRLookBehindStartRange
import codes.quine.labs.resyntax.ir.IRMatchLoop
import codes.quine.labs.resyntax.ir.IRWordMarkSet

/** Interpreter executes a program on an input. */
object Interpreter:

  /** UCode is a character of the input, or `-1` for none at the start or the end, which reads take without allocating
    * an option.
    */
  type UCode = Int

  /** The lookups of the memoization table between the tests of its hits, a power of two. */
  private val MemoProbeSize = 4096

  /** The iterations of the run loop between the tests for starting a delayed acceleration, a power of two. */
  private val DelayProbeSize = 4096

  /** The iterations of the run loop per step over which a delayed acceleration starts. */
  private val DelayedIterationsPerStep = 16

  /** LimitException stops a run whose steps reach the limit. */
  private object LimitException extends Exception with NoStackTrace

  /** Returns the sum of the counts, or the largest one on an overflow. */
  private def saturatingAdd(x: Int, y: Int): Int = (x.toLong + y).min(Int.MaxValue).toInt

  /** Runs a program on a given input.
    *
    * Note that we assume an input string is normalized here.
    */
  def run(program: Program, input: UString, options: Options)(using ctx: Context): Result =
    val interpreter = Interpreter(program, input, options)
    interpreter.run()

  /** Runs a program on a given input and a timeout. */
  def runWithTimeout(program: Program, input: UString, options: Options, /* Parameters: */ timeout: Duration)(using
      ctx: Context
  ): Result =
    timeout match
      case d if d < Duration.Zero =>
        Result(Status.Timeout, None, Set.empty, Seq.empty, Seq.empty, 0, 0, Seq.empty, Set.empty, Set.empty, Map.empty)
      case _: Duration.Infinite => run(program, input, options)
      case d                    =>
        if (ctx.deadline ne null) && ctx.deadline.timeLeft < d then run(program, input, options)
        else
          val newCtx = Context(d, Option(ctx.token))
          val interpreter = new Interpreter(program, input, options)(using newCtx)
          try interpreter.run()
          catch case _: TimeoutException => interpreter.result(Status.Timeout, None)

  /** Acceleration is when a run memoizes the failed states. */
  enum Acceleration:

    /** Off never memoizes them. */
    case Off

    /** Delayed memoizes them once the run repeats the states too much for its steps. */
    case Delayed

    /** On memoizes them from the start. */
    case On

  /** Options is the options for running an interpreter.
    *
    * With `acceleration`, the run stops memoizing when the hits of the memoization table are fewer than
    * `accelerationHitRatio` of its lookups.
    */
  final case class Options(
      acceleration: Acceleration = Acceleration.Off,
      needsLoopAnalysis: Boolean = false,
      needsFailedPoints: Boolean = false,
      needsCoverage: Boolean = false,
      needsHeatmap: Boolean = false,
      needsMatchCaptures: Boolean = false,
      // Parameters:
      limit: Int,
      accelerationHitRatio: Double
  )

  /** Result is a matching result, which is a success if a repeated search has a match. */
  final case class Result(
      status: Status,
      /** The captures of the last match. */
      captures: Option[Seq[Int]],
      /** The names of the marks that the last match goes through, if the program records them. */
      marks: Set[String],
      /** The begin and the end of each match. */
      matches: Seq[(Int, Int)],
      /** The captures of each match, if the options need them. */
      matchCaptures: Seq[Seq[Int]],
      steps: Int,
      /** The iterations of the run loop, which the memoization saves unlike the steps. */
      iterations: Int,
      loops: Seq[(Int, Int)],
      failedPoints: Set[FailedPoint],
      coverage: Set[CoverageItem],
      heatmap: Map[SourceLocation, Int]
  ):

    /** Whether the run stopped on the limit or the timeout. */
    def stops: Boolean = status == Status.Limit || status == Status.Timeout

  /** Status is a matching status. */
  sealed abstract class Status extends Product with Serializable

  object Status:

    /** Ok is the status of a succeeded matching. */
    case object Ok extends Status:

      override def toString: String = "ok"

    /** Fail is the status of a failed matching. */
    case object Fail extends Status:

      override def toString: String = "fail"

    /** Limit is the status of a matching whose steps reach the limit, whether it would succeed or not. */
    case object Limit extends Status:

      override def toString: String = "limit"

    case object Timeout extends Status:

      override def toString: String = "timeout"

  /** CoverageLocation is a location in coverage. */
  final case class CoverageLocation(instID: Int, counters: Vector[Int]):

    // The sets of the coverage hash each location many times.
    override val hashCode: Int = MurmurHash3.caseClassHash(this)

  /** CoverageItem is an item of matching coverage. */
  final case class CoverageItem(loc: CoverageLocation, ok: Boolean):

    override val hashCode: Int = MurmurHash3.caseClassHash(this)

  /** FailedPoint is a failed point on matching. */
  final case class FailedPoint(target: CoverageLocation, pos: Int, kind: ReadKind, capture: Option[UString])

  /** MatchState is a state of matching, which the memoization table looks up on each junction block.
    *
    * For example, a state of a program reading the captures has `values` like the following.
    * {{{
    * MatchState(
    *   4, 2,        // the block ID and the position
    *   1,           // the counters
    *   0, -1, 0, 1, // the begin and the end of each capture, or -1 (only when the program reads the captures)
    *   0, 1,        // the position where each capture opens, or -1 (likewise)
    *   1,           // the largest index of the closed captures (likewise)
    *   1, 0,        // 1 if the iteration of the canary register is empty, or 0
    *   0, 1         // the referenced captures in each canary register (only when python-regex refers to them)
    * )
    * }}}
    */
  private[vm] final class MatchState(private val values: Array[Int]):

    override val hashCode: Int = java.util.Arrays.hashCode(values)

    override def equals(that: Any): Boolean = that match
      case that: MatchState => java.util.Arrays.equals(values, that.values)
      case _                => false

    override def toString: String = values.mkString("MatchState(", ", ", ")")

  /** Junction is a state for a junction block, with the time reaching it. */
  private[vm] final case class Junction(
      state: MatchState,
      steps: Int,
      heats: Option[IArray[Int]],
      time: Long
  )

  /** Diff is a difference of state on matching, with the captures of the last failed matching, and the captures held in
    * it.
    */
  private[vm] final case class Diff(
      steps: Int,
      heats: Option[IArray[Int]],
      failedCaptures: Vector[Int],
      held: Map[Int, (Int, Int)]
  )

/** Interpreter is an interpreter of a program and an input. */
private[vm] class Interpreter(program: Program, input: UString, options: Options)(using ctx: Context):

  /** Frame is a stack frame. */
  private class Frame(
      var label: Label,
      var pos: Int,
      var captures: Vector[Int],
      /** The open registers: the position where each capture opens, which `cap_end` (or `cap_begin`) closes it from. */
      var opens: Vector[Int],
      var counters: Vector[Int],
      var canaries: Vector[Int],
      var canaryCaptures: Vector[Vector[Int]],
      var rollback: Option[Rollback],
      var fallback: Option[Frame],
      /** The junctions that the matching is in, from the latest. */
      var junctions: List[Junction]
  ):

    /** The size of `junctions`. */
    var junctionsSize: Int = 0

    /** The largest index of the closed captures, which Perl uses to unset the captures on backtracking. */
    var lastParen: Int = 0

    /** The names of the marks that the matching goes through, which do not change what it does after them. */
    var marks: Set[String] = Set.empty

    /** The barrier that this frame is as a fallback for the backtracking control verbs, or `null`. */
    var barrier: Barrier = uninitialized

    /** The label retrying the search, for a [[Barrier.Search]] frame. */
    var restart: Label = uninitialized

    /** The verb acting when backtracking reaches this frame, or `null` for a usual frame. */
    var verb: VerbKind = uninitialized

    /** The time this frame is made, which tells whether the captures were held after it. */
    var time: Long = 0

    /** Gets a previous character, or `-1` at the start. */
    def previousCode: UCode = if 0 < pos && pos <= input.length then input(pos - 1) else -1

    /** Gets a current character, or `-1` at the end. */
    def currentCode: UCode = if 0 <= pos && pos < input.length then input(pos) else -1

    /** Tests whether a previous character exists and satisfies `f`. */
    def previousCharExists(f: UChar => Boolean): Boolean =
      val c = previousCode
      c >= 0 && f(c)

    /** Tests whether a current character exists and satisfies `f`. */
    def currentCharExists(f: UChar => Boolean): Boolean =
      val c = currentCode
      c >= 0 && f(c)

    /** Sets the position where a capture opens to the open register. */
    def capOpen(open: Int, pos: Int): Unit =
      opens = opens.updated(open, pos)

    /** Closes a capture of the index, which spans from the current position to the one in the open register. */
    def capBegin(index: Int, open: Int): Unit =
      setCapture(index, pos, opens(open))

    /** Closes a capture of the index, which spans from the position in the open register to the current one. */
    def capEnd(index: Int, open: Int): Unit =
      setCapture(index, opens(open), pos)

    private def setCapture(index: Int, begin: Int, end: Int): Unit =
      captures = captures.updated(index * 2, begin).updated(index * 2 + 1, end)
      lastParen = Math.max(lastParen, index)

    /** Resets captures between `from` and `to`. */
    def capReset(from: Int, to: Int): Unit =
      for index <- from to to do
        captures = captures.updated(index * 2, -1)
        captures = captures.updated(index * 2 + 1, -1)

    /** Returns a capture string. */
    def capture(index: Int): Option[UString] =
      (captures(index * 2), captures(index * 2 + 1)) match
        case (b, e) if b == -1 || e == -1 => None
        case (b, e)                       => Some(input.slice(b, e))

    /** Returns the begin and the end of each referenced capture. */
    def referencedCaptureValues: Vector[Int] =
      referencedCaptures.iterator.flatMap(i => Iterator(captures(i * 2), captures(i * 2 + 1))).toVector

    /** Sets the position, and the referenced captures if they count, to the canary register. */
    def setCanary(index: Int, countsCaptures: Boolean): Unit =
      canaries = canaries.updated(index, pos)
      if referencedCaptures.nonEmpty then
        canaryCaptures = canaryCaptures.updated(index, if countsCaptures then referencedCaptureValues else Vector.empty)

    /** Checks whether the iteration since the canary register neither advanced nor changed the referenced captures if
      * they count.
      */
    def isEmptyIteration(index: Int): Boolean =
      canaries(index) == pos && (canaryCaptures(index).isEmpty || canaryCaptures(index) == referencedCaptureValues)

    /** Converts this frame into a corresponding state. */
    def toState: MatchState =
      val capturesSize = if program.meta.hasRef then captures.size + opens.size + 1 else 0
      val canaryCapturesSize = if referencedCaptures.isEmpty then 0 else canaryCaptures.iterator.map(_.size).sum
      val values = new Array[Int](2 + counters.size + capturesSize + canaries.size + canaryCapturesSize)
      var size = 0

      def add(n: Int): Unit =
        values(size) = n
        size += 1

      add(label.index)
      add(pos)
      counters.foreach(add)
      if program.meta.hasRef then
        captures.foreach(add)
        opens.foreach(add)
        add(lastParen)
      for i <- canaries.indices do add(if isEmptyIteration(i) then 1 else 0)
      if referencedCaptures.nonEmpty then canaryCaptures.foreach(_.foreach(add))
      MatchState(values)

    override def clone(): Frame =
      val frame =
        new Frame(label, pos, captures, opens, counters, canaries, canaryCaptures, rollback, fallback, junctions)
      frame.junctionsSize = junctionsSize
      frame.lastParen = lastParen
      frame.marks = marks
      frame.time = tick()
      frame

  /** Rollback holds an information for rollbacks. */
  private sealed abstract class Rollback extends Product with Serializable

  // @nowarn // Ignores 'The outer reference in this type test cannot be checked at run time.' error.
  private object Rollback:

    /** HasSuccessor is a pair of a label and a position for rollback when `rollback` instruction has rollback successor
      * label.
      */
    final case class HasSuccessor(
        next: Label,
        pos: Int,
        rollback: Option[Rollback],
        fallback: Option[Frame],
        junctions: Int
    ) extends Rollback

    /** Fallback is a fallback frame for rollback when `rollback` instruction has no rollback successor label. */
    final case class Fallback(fallback: Option[Frame], junctions: Int) extends Rollback

  /** A number of current execution step, which only `addSteps` changes. */
  private var steps: Int = 0

  /** Adds the steps, and stops the run if they reach the limit.
    *
    * The coverage and the heat of the steps must be recorded before it.
    */
  private def addSteps(n: Int): Unit =
    steps = Interpreter.saturatingAdd(steps, n)
    if options.limit <= steps then throw LimitException

  /** A memoization table. */
  private val memoTable: mutable.Map[MatchState, Diff] = mutable.Map.empty

  /** A loop map table from block ID to positions. */
  private val loops: mutable.Map[Int, mutable.ArrayBuffer[Int]] = mutable.Map.empty

  // TODO: Record the coverage items with counters by numbers too, as [[coveredInsts]] does the ones without counters.
  /** A coverage set, of the items that [[coveredInsts]] does not have. */
  private val coverage: mutable.Set[CoverageItem] = mutable.Set.empty

  /** Whether [[coveredInsts]] records the coverage, which it does for a program without counters. */
  private val coversByInsts: Boolean = options.needsCoverage && program.meta.countersSize == 0

  /** The coverage items without counters, by `2 * id + 1` for the instruction ID if it succeeds or else `2 * id`, which
    * spares hashing them on every read.
    */
  private val coveredInsts: mutable.BitSet = mutable.BitSet.empty

  /** Adds a coverage item of the instruction with the counters. */
  private def cover(inst: Inst, counters: Vector[Int], ok: Boolean): Unit =
    if coversByInsts then coveredInsts.addOne(inst.id * 2 + (if ok then 1 else 0))
    else coverage.add(CoverageItem(CoverageLocation(inst.id, counters), ok))

  /** A failed points set. */
  private val failedPoints: mutable.Set[FailedPoint] = mutable.Set.empty

  /** The heats of a heatmap on matching, by the indices of [[Program.heatLocations]]. */
  private val heats: Array[Int] = if options.needsHeatmap then new Array(program.heatLocations.size) else Array.empty

  /** Adds the heat of the instruction, if it has a location. */
  private def addHeat(inst: Inst.HeatSource, n: Int): Unit =
    if options.needsHeatmap && inst.heatIndex >= 0 then
      heats(inst.heatIndex) = Interpreter.saturatingAdd(heats(inst.heatIndex), n)

  /** The captures of the last failed matching, which `cap_keep` takes. */
  private var failedCaptures: Vector[Int] = Vector.empty

  /** A clock ordering the frames and the held captures. */
  private var clock: Long = 0

  /** The captures of the longest match at the current start position, the first one among the same length, in a
    * longest-match search.
    */
  private var longestCaptures: Option[Vector[Int]] = None

  /** The marks of the last match, or of the longest one at the current start position in a longest-match search. */
  private var marks: Set[String] = Set.empty

  /** The captures held by `cap_hold`, with the time holding them, by the index. */
  private val held: mutable.Map[Int, (Int, Int, Long)] = mutable.Map.empty

  /** The begin and the end of each match. */
  private val matches: mutable.Buffer[(Int, Int)] = mutable.Buffer.empty

  /** The captures of each match, if the options need them. */
  private val matchCaptures: mutable.Buffer[Seq[Int]] = mutable.Buffer.empty

  private def addMatch(captures: Vector[Int]): Unit =
    matches.addOne((captures(0), captures(1)))
    if options.needsMatchCaptures then matchCaptures.addOne(captures)

  /** The position that `\G` matches at. */
  private var searchBegin: Int = 0

  /** The position where the current match is tried, which `match_reset` takes. */
  private var attemptBegin: Int = 0

  /** The position where a match must not end, since a match ending there is empty after an empty match, or `-1`. */
  private var rejectedEnd: Int = -1

  /** The iterations of the run loop. */
  private var iterations: Int = 0

  private def tick(): Long =
    clock += 1
    clock

  /** Whether it memoizes the failed states, which it stops when the memoization table rarely hits. */
  private var memoizes: Boolean = options.acceleration == Acceleration.On

  /** Whether a delayed acceleration has not started yet. */
  private var delaysMemoizing: Boolean = options.acceleration == Acceleration.Delayed

  private val referencedCaptures: Seq[Int] = program.meta.referencedCaptures

  require(
    options.acceleration == Acceleration.Off || program.meta.allowsMemoization,
    "The program does not allow memoization"
  )

  /** Starts a delayed acceleration if the run loop iterates too much for the steps. */
  private def startMemoizingIfNeeded(): Unit =
    if (iterations & (Interpreter.DelayProbeSize - 1)) == 0 &&
      iterations > steps.toLong * Interpreter.DelayedIterationsPerStep
    then
      memoizes = true
      delaysMemoizing = false

  /** The lookups of the memoization table, and the hits of them. */
  private var memoLookups: Int = 0
  private var memoHits: Int = 0

  /** Counts a lookup of the memoization table, and stops memoizing if the hits are fewer than
    * `options.accelerationHitRatio` of the lookups.
    *
    * The steps stay the same without memoizing, which only saves the time of running the states memoized.
    */
  private def countMemoLookup(hits: Boolean): Unit =
    memoLookups += 1
    if hits then memoHits += 1
    if (memoLookups & (Interpreter.MemoProbeSize - 1)) == 0 && memoHits < memoLookups * options.accelerationHitRatio
    then memoizes = false

  /** Constructs a result of matching. */
  private[vm] def result(status: Status, captures: Option[Seq[Int]]): Result =
    val loops = this.loops.iterator
      .flatMap:
        case (_, seq) => (1 until seq.size).iterator.collect { case k if seq(k - 1) < seq(k) => (seq(k - 1), seq(k)) }
      .toSeq
    val heatmap =
      heats.indices.iterator.collect { case k if heats(k) > 0 => program.heatLocations(k) -> heats(k) }.toMap
    val coverage = this.coverage.toSet ++ coveredInsts.iterator.map(program.coverageItems(_))
    Result(
      status,
      captures,
      marks,
      matches.toSeq,
      matchCaptures.toSeq,
      steps,
      iterations,
      loops,
      failedPoints.toSet,
      coverage,
      heatmap.withDefaultValue(0)
    )

  /** Runs matching from the start of the input. */
  def run(): Result =
    val main = program.blocks.head._1
    try
      // The limit may be `0`.
      addSteps(0)
      program.meta.matchLoop match
        case Some(matchLoop) => runMatchLoop(matchLoop, main, 0, None)
        case None            =>
          val captures = search(main, 0)
          captures.foreach(addMatch)
          resultOf(captures)
    catch case LimitException => result(Status.Limit, None)

  /** Constructs a result of matching that ends with the captures of a match, if any. */
  private def resultOf(captures: Option[Vector[Int]]): Result =
    result(if captures.isDefined then Status.Ok else Status.Fail, captures)

  /** Repeats the search, whose next one starts from the label and the position, where `last` is the captures of the
    * last match.
    */
  @tailrec
  private def runMatchLoop(matchLoop: IRMatchLoop, label: Label, pos: Int, last: Option[Vector[Int]]): Result =
    val main = program.blocks.head._1
    if !program.meta.keepsMemoOnRepeat then memoTable.clear()
    search(label, pos) match
      case Some(captures) =>
        val end = captures(1)
        addMatch(captures)
        searchBegin = end
        rejectedEnd = -1
        // A match emptied by `\K` advances, and `Stop` goes on after it.
        val isEmpty = pos == end || captures(0) == end && matchLoop != IRMatchLoop.Stop
        if !isEmpty then runMatchLoop(matchLoop, main, end, Some(captures))
        else
          matchLoop match
            case IRMatchLoop.Stop  => resultOf(Some(captures))
            case IRMatchLoop.Retry =>
              rejectedEnd = end
              runMatchLoop(matchLoop, main, end, Some(captures))
            case IRMatchLoop.RetryAndAdvance =>
              rejectedEnd = end
              runMatchLoop(matchLoop, program.meta.attempt, end, Some(captures))
            case IRMatchLoop.Advance(_) if end == input.length => resultOf(Some(captures))
            case IRMatchLoop.Advance(movesSearchStart)         =>
              if movesSearchStart then searchBegin = end + 1
              runMatchLoop(matchLoop, main, end + 1, Some(captures))
      case None if matchLoop == IRMatchLoop.RetryAndAdvance && rejectedEnd == pos && pos < input.length =>
        searchBegin = pos + 1
        rejectedEnd = -1
        runMatchLoop(matchLoop, main, pos + 1, last)
      case None => resultOf(last)

  /** Runs a search from the label and the position, and returns the captures of its match, or `None` if it fails. */
  private def search(label: Label, pos: Int): Option[Vector[Int]] =
    failedCaptures = Vector.empty
    longestCaptures = None
    held.clear()
    val frame = Frame(
      label,
      pos,
      Vector.fill((program.meta.capturesSize + 1) * 2)(-1),
      Vector.fill(program.meta.opensSize)(-1),
      Vector.fill(program.meta.countersSize)(0),
      Vector.fill(program.meta.canariesSize)(0),
      Vector.fill(program.meta.canariesSize)(Vector.empty),
      None,
      None,
      Nil
    )
    runLoop(frame)

  /** Runs the body with checking interruption on some of the iterations of the run loop, whose iterations are too short
    * to read the clock in each.
    */
  private inline def interruptPeriodically[A](iterations: Int)(inline body: A): A =
    if (iterations & 0xff) == 0 then ctx.interrupt(())
    body

  /** Runs matching loop, and returns the captures of its match, or `None` if it fails. */
  private def runLoop(initialFrame: Frame): Option[Vector[Int]] =
    var frame = initialFrame

    // $COVERAGE-OFF$
    while true do
      iterations += 1
      interruptPeriodically(iterations):
        // $COVERAGE-ON$
        if delaysMemoizing then startMemoizingIfNeeded()

        // When acceleration mode is enabled and current block is junction,
        // it tries to retrieve a result from memoization table, or adds a junction information.
        var memoized = false
        var memoizedCaptures: Option[Vector[Int]] = None
        if memoizes && program.meta.isJunction(frame.label.index) then
          val state = frame.toState
          val diff = memoTable.get(state)
          countMemoLookup(diff.isDefined)
          diff match
            case Some(diff) =>
              memoized = true
              memoizedCaptures = Some(diff.failedCaptures)
              if diff.held.nonEmpty then for (index, (begin, end)) <- diff.held do held(index) = (begin, end, tick())
              if options.needsHeatmap then
                val diffHeats = diff.heats.get
                for k <- diffHeats.indices do heats(k) = Interpreter.saturatingAdd(heats(k), diffHeats(k))
              addSteps(diff.steps)
            case None =>
              val junction = Junction(state, steps, Option.when(options.needsHeatmap)(IArray.from(heats)), tick())
              frame.junctions = junction :: frame.junctions
              frame.junctionsSize += 1

        if options.needsLoopAnalysis && program.meta.isLoopHead(frame.label.index) then
          loops.getOrElseUpdate(frame.label.index, mutable.ArrayBuffer.empty).addOne(frame.pos)

        val failed = memoized || !block(frame, frame.label.block) ||
          (frame.label.block.terminator match
            case Inst.Ok if frame.pos == rejectedEnd => true
            case Inst.Ok                             =>
              // Ruby's `\K` in a look-ahead may set the start after the end, and Ruby reports the start as the end.
              val captures =
                if frame.captures(0) > frame.captures(1) then frame.captures.updated(0, frame.captures(1))
                else frame.captures
              if longestCaptures.forall(_(1) < captures(1)) then
                marks = frame.marks
                if !program.meta.longestMatch then return Some(captures)
                longestCaptures = Some(captures)
              true
            case Inst.Jmp(next) =>
              frame.label = next
              false
            case Inst.Try(next, fallback) =>
              val fallbackFrame = frame.clone()
              fallbackFrame.label = fallback
              frame.label = next
              frame.fallback = Some(fallbackFrame)
              false
            case Inst.TryBarrier(next, fallback, barrier) =>
              val fallbackFrame = frame.clone()
              fallbackFrame.label = fallback
              fallbackFrame.barrier = barrier
              fallbackFrame.restart = frame.label
              frame.label = next
              frame.fallback = Some(fallbackFrame)
              false
            case Inst.IfCap(indices, yes, no) =>
              val set = indices.exists(i => frame.captures(i * 2) >= 0 && frame.captures(i * 2 + 1) >= 0)
              frame.label = if set then yes else no
              false
            case Inst.Leave =>
              frame.rollback.get match
                case Rollback.HasSuccessor(next, pos, rollback, _, _) =>
                  frame.label = next
                  frame.pos = pos
                  frame.rollback = rollback
                  false
                // $COVERAGE-OFF$
                case Rollback.Fallback(_, _) => sys.error("unreachable")
              // $COVERAGE-ON$
            case inst: Inst.TryReadRepeat =>
              // Each character read leaves a backtracking point before it, as `try-la` in the loop of `x{0,max}` does.
              var n = 0
              while n < inst.max && read(frame.currentCode, inst.kind) do
                val fallbackFrame = frame.clone()
                fallbackFrame.label = inst.fallback
                frame.fallback = Some(fallbackFrame)
                frame.pos += 1
                n += 1
              countReads(frame, inst, inst.kind, n, n == inst.max)
              if n < inst.max then failedCaptures = frame.captures
              frame.label = inst.next
              false
            case Inst.TryLA(read, next, fallback) =>
              val oldPos = frame.pos
              if instRead(frame, read) then
                val fallbackFrame = frame.clone()
                fallbackFrame.pos = oldPos
                fallbackFrame.label = fallback
                frame.label = next
                frame.fallback = Some(fallbackFrame)
                false
              else
                failedCaptures = frame.captures
                frame.label = fallback
                false
            case Inst.TryLB(read, next, fallback) =>
              val oldPos = frame.pos
              if instReadBack(frame, read) then
                val fallbackFrame = frame.clone()
                fallbackFrame.pos = oldPos
                fallbackFrame.label = fallback
                frame.label = next
                frame.fallback = Some(fallbackFrame)
                false
              else
                failedCaptures = frame.captures
                frame.label = fallback
                false
            case Inst.StepBack(end, starts, next) =>
              frame.counters = frame.counters.updated(end.index, frame.pos)
              lookBehindStarts(frame.pos, starts) match
                case first +: rest =>
                  for pos <- rest.reverseIterator do
                    val fallbackFrame = frame.clone()
                    fallbackFrame.label = next
                    fallbackFrame.pos = pos
                    frame.fallback = Some(fallbackFrame)
                  frame.label = next
                  frame.pos = first
                  false
                case _ => true
            case Inst.CmpCanary(reg, empty, advanced) =>
              frame.label = if frame.isEmptyIteration(reg.index) then empty else advanced
              false
            case Inst.Cmp(reg, n, lt, ge) =>
              val r = frame.counters(reg.index)
              val next = if r < n then lt else ge
              frame.label = next
              false
            case Inst.Fail     => true
            case Inst.Rollback =>
              val failed = frame.rollback.get match
                case Rollback.HasSuccessor(next, pos, rollback, fallback, junctions) =>
                  frame.label = next
                  frame.pos = pos
                  frame.rollback = rollback
                  frame.fallback = fallback
                  dropJunctions(frame, junctions)
                  false
                case Rollback.Fallback(fallback, junctions) =>
                  frame.fallback = fallback
                  dropJunctions(frame, junctions)
                  true
              failed
            case Inst.Commit =>
              frame.rollback.get match
                case Rollback.HasSuccessor(next, _, rollback, fallback, junctions) =>
                  frame.label = next
                  frame.rollback = rollback
                  frame.fallback = fallback
                  dropJunctions(frame, junctions)
                  false
                // $COVERAGE-OFF$
                case Rollback.Fallback(_, _) => sys.error("unreachable")
              // $COVERAGE-ON$
            case Inst.Tx(next, rollback, fallback, barrier) =>
              val nextRollback = rollback match
                case Some(rollback) =>
                  Rollback.HasSuccessor(rollback, frame.pos, frame.rollback, frame.fallback, frame.junctionsSize)
                case None => Rollback.Fallback(frame.fallback, frame.junctionsSize)
              val nextFallback = fallback match
                case Some(fallback) =>
                  val fallbackFrame = frame.clone()
                  fallbackFrame.label = fallback
                  for b <- barrier do fallbackFrame.barrier = b
                  Some(fallbackFrame)
                case None => frame.fallback
              frame.label = next
              frame.rollback = Some(nextRollback)
              frame.fallback = nextFallback
              false)

        if failed then
          val captures = memoizedCaptures.getOrElse(frame.captures)
          failedCaptures = captures
          // A longest-match search ends at the start position once it has a match.
          val backtracked = backtrack(frame.fallback)
          val next: Option[Frame] =
            if longestCaptures.isDefined && backtracked.exists(_.barrier == Barrier.Search) then None else backtracked
          next match
            case Some(fallback) =>
              if memoizes && frame.junctionsSize > fallback.junctionsSize then
                var junctions = frame.junctions
                var d = frame.junctionsSize - fallback.junctionsSize
                while d > 0 do
                  val jx = junctions.head
                  val diffHeats = Option.when(options.needsHeatmap):
                    val jxHeats = jx.heats.get
                    IArray.tabulate(heats.length)(k => heats(k) - jxHeats(k))
                  val diffHeld =
                    if held.isEmpty then Map.empty
                    else held.iterator.collect { case (i, (b, e, t)) if t > jx.time => (i, (b, e)) }.toMap
                  memoTable(jx.state) = Diff(steps - jx.steps, diffHeats, captures, diffHeld)
                  junctions = junctions.tail
                  d -= 1
              // The failed frames would link to all the later ones otherwise, from the initial frame.
              frame.fallback = None
              frame = fallback
              if held.nonEmpty then restoreHeld(frame)
            case None => return longestCaptures

    // $COVERAGE-OFF$
    sys.error("unreachable")
    // $COVERAGE-ON$

  /** Sets the captures held after the frame is made, which backtracking to it does not restore. */
  private def restoreHeld(frame: Frame): Unit =
    for (index, (begin, end, time)) <- held.iterator if time > frame.time do
      frame.captures = frame.captures.updated(index * 2, begin).updated(index * 2 + 1, end)

  /** Drops the junctions reached in a transaction that ends, keeping the `size` ones before it. */
  private def dropJunctions(frame: Frame, size: Int): Unit =
    // The transaction drops the backtracking points in it, so a failure after it does not tell that they fail.
    if frame.junctionsSize > size then
      frame.junctions = frame.junctions.drop(frame.junctionsSize - size)
      frame.junctionsSize = size

  /** Returns the frame that backtracking resumes from the fallback, where the frames of the verbs act. */
  @tailrec
  private def backtrack(fallback: Option[Frame]): Option[Frame] =
    fallback match
      case Some(f) if f.verb ne null =>
        f.verb match
          case VerbKind.Commit           => cut(f.fallback, None).filter(_.barrier != Barrier.Search)
          case VerbKind.Prune            => cut(f.fallback, None)
          case VerbKind.Skip(None)       => cut(f.fallback, Some(f.pos))
          case VerbKind.Skip(Some(name)) =>
            // Without the mark of the name, `(*SKIP)` is ignored.
            findMark(f.fallback, name) match
              case Some(mark) => cut(f.fallback, Some(mark.pos))
              case None       => backtrack(f.fallback)
          case VerbKind.Then(Some(scope)) =>
            find(f.fallback)(b => b == Barrier.Then(scope) || b == Barrier.Assertion(Some(scope)))
          case VerbKind.Then(None) => cut(f.fallback, None)
          case VerbKind.Mark(_)    => backtrack(f.fallback)
      case fallback => fallback

  /** Returns the nearest frame whose barrier satisfies the predicate. */
  @tailrec
  private def find(fallback: Option[Frame])(p: Barrier => Boolean): Option[Frame] =
    fallback match
      case Some(f) if (f.barrier ne null) && p(f.barrier) => Some(f)
      case Some(f)                                        => find(f.fallback)(p)
      case None                                           => None

  /** Returns the nearest frame of the mark of the name. */
  @tailrec
  private def findMark(fallback: Option[Frame], name: String): Option[Frame] =
    fallback match
      case Some(f) if f.verb == VerbKind.Mark(name) => Some(f)
      case Some(f)                                  => findMark(f.fallback, name)
      case None                                     => None

  /** Returns the frame failing the match at the starting position: the barrier of an assertion, or the retry of the
    * search, from the position `skip` if it is after the starting position.
    */
  private def cut(fallback: Option[Frame], skip: Option[Int]): Option[Frame] =
    find(fallback)(b => b == Barrier.Search || b.isInstanceOf[Barrier.Assertion]).map: f =>
      skip.filter(f.barrier == Barrier.Search && _ > f.pos) match
        case Some(pos) =>
          val retry = f.clone()
          retry.label = f.restart
          retry.pos = pos
          retry
        case None => f

  /** Runs a given block. */
  private def block(frame: Frame, block: Block): Boolean =
    val insts = block.insts
    var i = 0
    while i < insts.length do
      if !inst(frame, insts(i)) then return false
      i += 1
    true

  /** Runs a given instruction. */
  private def inst(frame: Frame, inst: Inst.NonTerminator): Boolean =
    inst match
      case Inst.SetCanary(reg, countsCaptures) =>
        frame.setCanary(reg.index, countsCaptures)
        true
      case Inst.RejectEmptyIteration(reg) =>
        !frame.isEmptyIteration(reg.index)
      case Inst.Reset(reg) =>
        frame.counters = frame.counters.updated(reg.index, 0)
        true
      case Inst.Inc(reg) =>
        frame.counters = frame.counters.updated(reg.index, frame.counters(reg.index) + 1)
        true
      case Inst.Assert(kind) =>
        val ok = kind match
          case AssertKind.WordBoundary(word) =>
            frame.previousCharExists(word.contains) != frame.currentCharExists(word.contains)
          case AssertKind.WordBoundaryNot(word) =>
            frame.previousCharExists(word.contains) == frame.currentCharExists(word.contains)
          case AssertKind.MarkWordBoundary(word, marks) =>
            isMarkWordBefore(frame, word, marks) != isMarkWordAt(frame, word, marks)
          case AssertKind.MarkWordBoundaryNot(word, marks) =>
            isMarkWordBefore(frame, word, marks) == isMarkWordAt(frame, word, marks)
          case AssertKind.LineBegin(terminators, atEnd) =>
            if frame.pos == input.length then
              atEnd match
                case IRLineBeginAtEnd.AfterTerminator => frame.pos == 0 || afterTerminator(frame.pos, terminators)
                case IRLineBeginAtEnd.InputBegin      => frame.pos == 0
                case IRLineBeginAtEnd.Never           => false
            else frame.pos == 0 || afterTerminator(frame.pos, terminators)
          case AssertKind.LineEnd(terminators) =>
            frame.pos == input.length || beforeTerminator(frame.pos, terminators).isDefined
          case AssertKind.InputBegin =>
            frame.pos == 0
          case AssertKind.InputEnd =>
            frame.pos == input.length
          case AssertKind.SearchBegin =>
            frame.pos == searchBegin
          case AssertKind.ChompInputEnd(terminators) =>
            frame.pos == input.length || beforeTerminator(frame.pos, terminators).contains(input.length)
          case AssertKind.LookBehindEnd(end) =>
            frame.pos == frame.counters(end.index)
          case AssertKind.NotBetweenCRLF =>
            !(0 < frame.pos && frame.pos < input.length && input(frame.pos - 1) == 0x0d && input(frame.pos) == 0x0a)
        if options.needsCoverage then cover(inst, frame.counters, ok)
        ok
      case read: Inst.Read       => instRead(frame, read)
      case read: Inst.ReadBack   => instReadBack(frame, read)
      case read: Inst.ReadRepeat =>
        var n = 0
        while n < read.n && this.read(frame.currentCode, read.kind) do
          frame.pos += 1
          n += 1
        countReads(frame, read, read.kind, n, n == read.n)
        n == read.n
      case Inst.CapOpen(open) =>
        if open == 0 then attemptBegin = frame.pos
        frame.capOpen(open, frame.pos)
        true
      case Inst.MatchReset =>
        frame.capOpen(0, Math.max(frame.pos, attemptBegin))
        true
      case Inst.CapBegin(index, open) =>
        frame.capBegin(index, open)
        true
      case Inst.CapEnd(index, open) =>
        frame.capEnd(index, open)
        true
      case Inst.CapReset(from, to) =>
        frame.capReset(from, to)
        true
      case Inst.CapExpire(index) =>
        if frame.captures(index * 2 + 1) < frame.pos then frame.capReset(index, index)
        true
      case Inst.CapHold(from, to) =>
        val time = tick()
        for index <- from to to do held(index) = (frame.captures(index * 2), frame.captures(index * 2 + 1), time)
        true
      case Inst.Mark(name) =>
        frame.marks += name
        true
      case Inst.Verb(kind) =>
        val verbFrame = frame.clone()
        verbFrame.verb = kind
        frame.fallback = Some(verbFrame)
        true
      case Inst.RejectEmpty(atStart) =>
        frame.opens(0) != frame.pos || atStart && frame.pos != searchBegin
      case Inst.TxDrop =>
        frame.rollback = frame.rollback.get match
          case Rollback.HasSuccessor(_, _, rollback, _, _) => rollback
          // $COVERAGE-OFF$
          case Rollback.Fallback(_, _) => sys.error("unreachable")
        // $COVERAGE-ON$
        true
      case Inst.CapKeep =>
        val captures = if failedCaptures.isEmpty then frame.captures else failedCaptures
        // A capture above the last closed index is unset.
        frame.captures = Vector.tabulate(captures.size)(i => if i / 2 > frame.lastParen then -1 else captures(i))
        true

  /** Returns the starts of a look-behind at the position in the order that the engine tries them. */
  private def lookBehindStarts(pos: Int, starts: IRLookBehindStartRange): Seq[Int] =
    math.max(0, pos - starts.max) to pos - starts.min

  /** Tests whether the text before the position ends with a base and then any extenders of the marks. */
  private def hasBase(pos: Int, marks: IRWordMarkSet): Boolean =
    var p = pos
    while input.getBefore(p).exists(marks.extenders.contains) do p -= 1
    input.getBefore(p).exists(marks.bases.contains)

  /** Tests whether the character before the position is a word character, or an extender of the marks after a base. */
  private def isMarkWordBefore(frame: Frame, word: CharSet, marks: IRWordMarkSet): Boolean =
    frame.previousCharExists(c => word.contains(c) || marks.extenders.contains(c) && hasBase(frame.pos, marks))

  /** Tests whether the character at the position is a word character, or a mark after a base. */
  private def isMarkWordAt(frame: Frame, word: CharSet, marks: IRWordMarkSet): Boolean =
    frame.currentCharExists(c => word.contains(c) || marks.marks.contains(c) && hasBase(frame.pos, marks))

  /** Tests whether the position is after a line terminator. */
  private def afterTerminator(pos: Int, terminators: LineTerminatorSet): Boolean =
    val c = input.getBefore(pos)
    val single = c.exists(terminators.chars.contains)
    val crlf =
      terminators.crlf != LineTerminatorSet.CRLF.Ignored && c.contains(0x0a) && pos >= 2 && input(pos - 2) == 0x0d
    (single || crlf) && !betweenCRLF(pos, terminators)

  /** Returns the end position of a line terminator at the position, if any. */
  private def beforeTerminator(pos: Int, terminators: LineTerminatorSet): Option[Int] =
    if betweenCRLF(pos, terminators) then None
    else if terminators.crlf != LineTerminatorSet.CRLF.Ignored && pos + 1 < input.length &&
      input(pos) == 0x0d && input(pos + 1) == 0x0a
    then Some(pos + 2)
    else Option.when(input.getAt(pos).exists(terminators.chars.contains))(pos + 1)

  /** Tests whether the position is between `\r` and `\n`, where no line assertion matches with `CRLF.Atomic`. */
  private def betweenCRLF(pos: Int, terminators: LineTerminatorSet): Boolean =
    terminators.crlf == LineTerminatorSet.CRLF.Atomic && 0 < pos && pos < input.length &&
      input(pos - 1) == 0x0d && input(pos) == 0x0a

  /** Returns the captures that a back-reference compares in turn, where `None` matches the empty string. */
  private def refCandidates(frame: Frame, ref: ReadKind.Ref): Seq[Option[UString]] =
    val captures = ref.indices.flatMap(frame.capture)
    ref.semantics.choice match
      case IRBackReferenceChoice.FirstSet =>
        captures.headOption match
          case Some(s)                                 => Seq(Some(s))
          case None if ref.semantics.unsetMatchesEmpty => Seq(None)
          case None                                    => Seq.empty
      case IRBackReferenceChoice.LastMatching =>
        if captures.isEmpty && ref.semantics.unsetMatchesEmpty then Seq(None) else captures.reverse.map(Some(_))

  /** Compares the capture with the input from the position forward (or backward), and returns the compared count and
    * the matched width of the input if matched.
    */
  private def compare(s: UString, pos: Int, back: Boolean, ref: ReadKind.Ref): (Int, Option[Int]) =
    val equivalence = ref.equivalence
    ref.folding match
      case full: IRBackReferenceFolding.Full => compareFolded(s, pos, back, equivalence, full)
      case IRBackReferenceFolding.Simple     => compareChars(s, pos, back, equivalence)

  private def compareChars(s: UString, pos: Int, back: Boolean, equivalence: IRCaseEquivalence): (Int, Option[Int]) =
    val identity = equivalence == IRCaseEquivalence.Identity
    def equiv(c1: UChar, c2: UChar): Boolean = c1 == c2 || !identity && equivalence.equiv(c1, c2)

    var count = 0
    if back then
      while count < s.length && pos - count - 1 >= 0 && equiv(s(s.length - count - 1), input(pos - count - 1)) do
        count += 1
    else while count < s.length && pos + count < input.length && equiv(s(count), input(pos + count)) do count += 1
    (count, Option.when(count == s.length)(s.length))

  /** Compares the full case foldings of the capture and the input, where the input's characters must fold to the
    * capture's folding exactly, and returns the compared width of the input and the matched width if matched.
    */
  private def compareFolded(
      s: UString,
      pos: Int,
      back: Boolean,
      equivalence: IRCaseEquivalence,
      full: IRBackReferenceFolding.Full
  ): (Int, Option[Int]) =
    def folded(c: UChar): Seq[UChar] = full.fold(c).map(_.iterator.toSeq).getOrElse(Seq(c))

    val target =
      val units = s.iterator.flatMap(folded).toSeq
      if back then units.reverse else units
    var k = 0
    var j = 0
    var continues = true
    while continues && k < target.length do
      val c = if back then input.getBefore(pos - j) else input.getAt(pos + j)
      c match
        case Some(c) =>
          val units = if back then folded(c).reverse else folded(c)
          if k + units.length <= target.length &&
            units.indices.forall(n => target(k + n) == units(n) || equivalence.equiv(target(k + n), units(n)))
          then
            k += units.length
            j += 1
          else continues = false
        case None => continues = false
    (j, Option.when(k == target.length)(j))

  /** Runs a `read` (or `read_back`) instruction of a back-reference. */
  private def instReadRef(
      frame: Frame,
      inst: Inst.HeatSource,
      ref: ReadKind.Ref,
      back: Boolean
  ): Boolean =
    val candidates = refCandidates(frame, ref)
    var width: Option[Int] = None
    var compared = 0
    val it = candidates.iterator
    while width.isEmpty && it.hasNext do
      it.next() match
        case Some(s) =>
          val (count, w) = compare(s, frame.pos, back, ref)
          compared += count
          width = w
        case None => width = Some(0)
    val ok = width.isDefined

    if options.needsCoverage then cover(inst, frame.counters, ok)
    if ok then
      addHeat(inst, 1)
      frame.pos += (if back then -width.get else width.get)
    else if options.needsFailedPoints then
      val capture = candidates.headOption.flatten
      val point = FailedPoint(CoverageLocation(inst.id, frame.counters), frame.pos, ref, capture)
      failedPoints.add(point)
    addSteps(compared)
    ok

  /** Runs a given `read` instruction. */
  private def instRead(frame: Frame, inst: Inst.Read): Boolean = inst match
    case Inst.Read(ref: ReadKind.Ref, _) => instReadRef(frame, inst, ref, false)
    case Inst.Read(kind, _)              =>
      val c = frame.currentCode
      val ok = read(c, kind)
      if options.needsCoverage then cover(inst, frame.counters, ok)
      if ok then
        addHeat(inst, 1)
        addSteps(1)
        frame.pos += 1
        true
      else
        if options.needsFailedPoints then
          val point = FailedPoint(CoverageLocation(inst.id, frame.counters), frame.pos, kind, None)
          failedPoints.add(point)
        false

  /** Counts `n` characters that a repeated read reads, each of which is a step, and records whether it reads all of
    * them, or the failure on the next one.
    *
    * The coverage tells how many characters it reads, as the counter of the loop of a repetition did, so that a seeder
    * sees the progress of a string in it.
    */
  private def countReads(frame: Frame, inst: Inst.HeatSource, kind: ReadKind, n: Int, ok: Boolean): Unit =
    addHeat(inst, n)
    lazy val loc = CoverageLocation(inst.id, frame.counters :+ n)
    if options.needsCoverage then coverage.add(CoverageItem(loc, ok))
    if !ok && options.needsFailedPoints then failedPoints.add(FailedPoint(loc, frame.pos, kind, None))
    addSteps(n)

  /** Runs a given `read-back` instruction. */
  private def instReadBack(frame: Frame, inst: Inst.ReadBack): Boolean = inst match
    case Inst.ReadBack(ref: ReadKind.Ref, _) => instReadRef(frame, inst, ref, true)
    case Inst.ReadBack(kind, _)              =>
      val c = frame.previousCode
      val ok = read(c, kind)
      if options.needsCoverage then cover(inst, frame.counters, ok)
      if ok then
        addHeat(inst, 1)
        addSteps(1)
        frame.pos -= 1
        true
      else
        if options.needsFailedPoints then
          val point = FailedPoint(CoverageLocation(inst.id, frame.counters), frame.pos, kind, None)
          failedPoints.add(point)
        false

  /** Checks to match `read` instruction on the character. */
  private def read(c: UCode, kind: ReadKind): Boolean =
    c >= 0 && (kind match
        case ReadKind.Any         => true
        case ReadKind.Char(d)     => c == d
        case ReadKind.Class(s)    => s.contains(c)
        case ReadKind.ClassNot(s) => !s.contains(c)
        // `instRead` and `instReadBack` take a back-reference before this.
        // $COVERAGE-OFF$
        case _: ReadKind.Ref => sys.error("unreachable")
        // $COVERAGE-ON$
    )
