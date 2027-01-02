package codes.quine.labs.recheck.verification

import java.util.concurrent.CancellationException
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

import codes.quine.labs.recheck.context.CancellationTokenSource
import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.diagnostics.RuntimeAttackResult
import codes.quine.labs.recheck.exception.CancelException
import codes.quine.labs.recheck.exception.UnexpectedException
import codes.quine.labs.resyntax.dialect.UsageKind

class JavaRegexSuite extends munit.FunSuite:

  override val munitTimeout: Duration = 60.seconds

  /** A default context. */
  given ctx: Context = Context()

  /** A pattern and an input on which the matching takes exponential time. */
  val (exponential, input) = ("^(a|a){0,100}$", "a" * 60 + "!")

  def run(pattern: String, flags: String, input: String, timeout: Option[FiniteDuration])(using
      Context
  ): RuntimeAttackResult = JavaRegex.run(pattern, flags, UsageKind.Match, input, timeout)

  /** Checks that the threads of the matching end soon. */
  def assertStopped()(using munit.Location): Unit =
    val threads = Thread.getAllStackTraces.keySet.asScala.filter(_.getName == "recheck-runtime-attack")
    threads.foreach(_.join(10000))
    assertEquals(threads.filter(_.isAlive).toSet, Set.empty[Thread])

  test("JavaRegex.run: the timeout"):
    assertEquals(run(exponential, "", input, Some(100.millis)), RuntimeAttackResult.Timeout)
    assertStopped()
    assertEquals(run("a", "", "a", Some(Duration.Zero)), RuntimeAttackResult.Timeout)
    assert(clue(run("a", "", "a", None)).isInstanceOf[RuntimeAttackResult.Finish])

  test("JavaRegex.run: the cancellation"):
    val cancellation = new CancellationTokenSource
    val canceller = new Thread(() => { Thread.sleep(100); cancellation.cancel() })
    canceller.start()
    intercept[CancelException](run(exponential, "", input, None)(using Context(token = Some(cancellation.token))))
    assertStopped()

  test("JavaRegex.run: the flags"):
    // The pattern takes exponential time only with the flag, which makes the group match the characters.
    for (flags, group, char) <- Seq(
        ("i", "A|A", "a"),
        ("iu", "É|É", "é"),
        ("s", ".|.", "\n"),
        ("d", ".|.", "\r"),
        ("x", "a | a", "a"),
        ("U", "\\w|\\w", "é"),
        ("c", "\u00e9|\u00e9", "e\u0301")
      )
    do
      val (pattern, input) = (s"^(?:$group){0,100}!", char * 40)
      def isFinish(flags: String): Boolean = run(pattern, flags, input, Some(500.millis)) match
        case RuntimeAttackResult.Finish(_) => true
        case _                             => false
      assert(isFinish(flags.dropRight(1)), flags)
      assert(!isFinish(flags), flags)
    assertEquals(run("^(?:a|a){0,100}!", "m", "\n" + "a" * 40, Some(500.millis)), RuntimeAttackResult.Timeout)

  test("JavaRegex.run: an unknown flag"):
    assert(clue(run("a", "g", "a", None)).isInstanceOf[RuntimeAttackResult.Finish])

  test("JavaRegex.run: a pattern that Java does not compile"):
    val ex = intercept[UnexpectedException](run("(", "", "", None))
    assert(clue(ex.getMessage).startsWith("cannot match on java.util.regex: Unclosed group"))

  test("JavaRegex.StoppableText"):
    val text = new JavaRegex.StoppableText("abcd")
    assertEquals(text.length, 4)
    assertEquals(text.charAt(1), 'b')
    assertEquals(text.subSequence(1, 3).toString, "bc")
    assertEquals(text.toString, "abcd")
    text.stop()
    intercept[CancellationException](text.charAt(1))
