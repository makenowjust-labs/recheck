package codes.quine.labs.recheck.verification

import java.util.concurrent.CancellationException
import java.util.concurrent.ExecutionException
import java.util.concurrent.FutureTask
import java.util.concurrent.TimeUnit
import java.util.regex.Matcher
import java.util.regex.Pattern
import java.util.regex.PatternSyntaxException
import scala.concurrent.duration.Duration
import scala.concurrent.duration.FiniteDuration

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.diagnostics.RuntimeAttackResult
import codes.quine.labs.recheck.exception.UnexpectedException
import codes.quine.labs.resyntax.dialect.UsageKind

/** JavaRegex matches the attack strings on `java.util.regex` of the JVM running this library. */
private[verification] object JavaRegex:

  val isAvailable: Boolean = true

  /** The name and the version of the JVM. */
  def runtime: String = s"java ${Runtime.version()}"

  /** The interval to check the interruption of the context while waiting. */
  private val PollMillis = 50L

  /** Matches the pattern against the input in another thread as the usage tells, and returns the result within the
    * timeout.
    *
    * The thread has the default stack size, as the main thread of `java` has.
    */
  def run(pattern: String, flags: String, usage: UsageKind, input: String, timeout: Option[FiniteDuration])(using
      ctx: Context
  ): RuntimeAttackResult =
    if timeout.exists(_ <= Duration.Zero) then return RuntimeAttackResult.Timeout
    val text = new StoppableText(input)
    try
      val matcher = Pattern.compile(pattern, flagsOf(flags)).matcher(text)
      val task = new FutureTask[RuntimeAttackResult](() => execute(matcher, usage))
      val thread = new Thread(task, "recheck-runtime-attack")
      thread.setDaemon(true)
      val deadline = timeout.map(_.fromNow)
      thread.start()
      while !task.isDone && deadline.forall(_.hasTimeLeft()) do
        ctx.interrupt(())
        val wait = deadline.fold(PollMillis)(d => math.min(d.timeLeft.toMillis, PollMillis))
        thread.join(math.max(wait, 1L))
      if task.isDone then task.get() else RuntimeAttackResult.Timeout
    catch
      case ex: (PatternSyntaxException | ExecutionException) =>
        throw new UnexpectedException(s"cannot match on java.util.regex: ${ex.getMessage}")
    finally text.stop()

  /** Returns the flags of `Pattern.compile` for the flags of the dialect. */
  private def flagsOf(flags: String): Int = flags.iterator
    .map:
      case 'c' => Pattern.CANON_EQ
      case 'd' => Pattern.UNIX_LINES
      case 'i' => Pattern.CASE_INSENSITIVE
      case 'm' => Pattern.MULTILINE
      case 's' => Pattern.DOTALL
      case 'u' => Pattern.UNICODE_CASE
      case 'x' => Pattern.COMMENTS
      case 'U' => Pattern.UNICODE_CHARACTER_CLASS
      case _   => 0
    .foldLeft(0)(_ | _)

  /** Runs the matching as the usage tells. */
  private def execute(matcher: Matcher, usage: UsageKind): RuntimeAttackResult =
    val start = System.nanoTime()
    try
      usage match
        case UsageKind.Match               => matcher.find()
        case UsageKind.PrefixMatch         => matcher.lookingAt()
        case UsageKind.FullMatch           => matcher.matches()
        case UsageKind.MatchLoop           => while matcher.find() do ()
        case UsageKind.ContiguousMatchLoop =>
          matcher.useAnchoringBounds(false).useTransparentBounds(true)
          val end = matcher.regionEnd
          var pos = 0
          while matcher.region(pos, end).lookingAt() && matcher.end() > pos do pos = matcher.end()
      RuntimeAttackResult.Finish(FiniteDuration((System.nanoTime() - start) / 1000000, TimeUnit.MILLISECONDS))
    catch case ex: (StackOverflowError | OutOfMemoryError) => RuntimeAttackResult.EngineError(ex.getClass.getSimpleName)

  /** StoppableText is a string whose [[charAt]] throws an exception after [[stop]], since `java.util.regex` has no way
    * to stop a running matching.
    */
  final private[verification] class StoppableText(text: String) extends CharSequence:

    /** Whether the matching must stop.
      *
      * It is not volatile, since reading a volatile field for each character makes the matching much slower. The
      * matching thread may see the change late, but the result does not wait for the thread to stop.
      */
    private var stopped: Boolean = false

    def stop(): Unit = stopped = true

    def length: Int = text.length

    def charAt(index: Int): Char =
      if stopped then throw new CancellationException
      text.charAt(index)

    def subSequence(start: Int, end: Int): CharSequence = text.subSequence(start, end)

    override def toString: String = text
