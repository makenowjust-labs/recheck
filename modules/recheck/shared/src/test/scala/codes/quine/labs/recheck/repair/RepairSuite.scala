package codes.quine.labs.recheck
package repair

import scala.collection.mutable
import scala.concurrent.duration.*

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.exception.TimeoutException
import codes.quine.labs.recheck.parameters.Parameters
import codes.quine.labs.resyntax.ast.SourceLocation
import codes.quine.labs.resyntax.dialect.Dialect

class RepairSuite extends munit.FunSuite:

  given ctx: Context = Context()

  /** Returns the sources of the patterns that the candidates around every atom of the source make, which keep the range
    * of the match with `keepsMatch`.
    *
    * It checks that the edit of each pattern makes its source.
    */
  def edited(source: String, dialect: Dialect, flags: String = "", keepsMatch: Boolean = true): Seq[String] =
    val pattern = Repair.Pattern.parse(source, flags, dialect)
    pattern
      .candidates(Set(SourceLocation(0, source.length)), if keepsMatch then Set(0) else Set.empty)
      .flatMap(candidate => pattern.edited(candidate.node))
      .map: edited =>
        assertEquals(edited.edits.map(_(source)), Seq(edited.source))
        edited.source

  test("Repair.run: no search after a safe one"):
    val keeps = mutable.Buffer.empty[String]
    val logger: Context.Logger = message => if message.startsWith("repair: keep") then keeps += message
    // Only the search without the range of the match, which is tried before the one with only it, is safe.
    Repair.run("\\s+(#.*)", "", Parameters(), Keep.All)(using Context(logger = Some(logger))) match
      case rx: Rx.Repaired => assertEquals(rx.comparison.kept, Seq(1))
      case rx              => fail(s"not repaired: $rx")
    assertEquals(keeps.toSeq, Seq("repair: keep []", "repair: keep [1]"))

  test("Repair.run: split surrogate pair"):
    Repair.run("^😀*\\ude00*\\ude00*$", "", Parameters(), Keep.All) match
      case rx: Rx.Repaired =>
        assertEquals(rx.repaired, "^😀*(?!\\uDE00)\\ude00*\\ude00*$")
        assertEquals(rx.edits, Seq(Rx.Edit(Seq(Rx.Change(4, 4, "(?!\\uDE00)")))))
      case rx => fail(s"not repaired: $rx")

  test("Repair.run: escapes of lone surrogates after several edits"):
    val source = "^(a+)+\ude00(b+)+$"
    Repair.run(source, "", Parameters(), Keep.All) match
      case rx: Rx.Repaired =>
        assertEquals(rx.repaired, "^(a+)\\uDE00(b+)$")
        // The first edit has the source as it is, and only the last one escapes it.
        assertEquals(
          rx.edits,
          Seq(Rx.Edit(Seq(Rx.Change(11, 12, ""))), Rx.Edit(Seq(Rx.Change(5, 7, "\\uDE00"))))
        )
      case rx => fail(s"not repaired: $rx")

  test("Repair.run: timeout while keeping less without an earlier repair"):
    var ctx: Context = null
    val logger: Context.Logger =
      message => if message.startsWith("repair: keep") then while !ctx.isInterrupted() do ()
    ctx = Context(5.seconds, logger = Some(logger))
    val params = Parameters(dialect = Dialect.Ruby())
    intercept[TimeoutException](Repair.run("^\\D+\\[\\]$", "", params, Keep.All)(using ctx))

  test("Repair.run: timeout after a round keeping less without an earlier repair"):
    var ctx: Context = null
    val logger: Context.Logger =
      message => if message.startsWith("repair: round 1 ") then while !ctx.isInterrupted() do ()
    ctx = Context(5.seconds, logger = Some(logger))
    val params = Parameters(dialect = Dialect.Java())
    intercept[TimeoutException](Repair.run("^(\\w+\\s?)+\\d;(\\w+\\s?)+\\d$", "", params, Keep.All)(using ctx))

  test("Repair.Pattern#edited: quotes that stay"):
    for dialect <- Seq(Dialect.Java(), Dialect.PCRE(), Dialect.Perl()) do
      assertEquals(edited("\\Q.\\E(?:a|a)", dialect), Seq("\\Q.\\E(?:a)"), dialect)

  test("Repair.Pattern#edited: characters out of a quote"):
    for dialect <- Seq(Dialect.Java(), Dialect.PCRE(), Dialect.Perl(), Dialect.ICU(), Dialect.BoostRegex()) do
      // The look-ahead has the characters of the quote.
      assert(clue(edited("foo.*\\Q(b\\E", dialect)).contains("foo(?:(?!\\(b).)*\\(b"), dialect)
      assert(clue(edited("a.*\\Q.{2}\\E", dialect)).exists(_.contains("(?!\\.\\{2\\})")), dialect)
      // The quote is at the start of the pattern.
      assert(clue(edited("\\Q$b\\E.*c", dialect, keepsMatch = false)).exists(_.contains("(?!\\$b)")), dialect)

  test("Repair.Pattern#edited: blanks out of a quote"):
    val dialect = Dialect.Java()
    assert(clue(edited("a b.*\\Q( #\\E", dialect)).contains("a b(?:(?!\\( #).)*\\( #"))
    assert(clue(edited("a b.*\\Q( #\\E", dialect, "x")).contains("a b(?:(?!\\(\\x20\\x23).)*\\(\\x20\\x23"))

  test("Repair.Pattern#edited: characters that a case command changes"):
    assert(clue(edited("x.*\\Uab\\E", Dialect.Perl())).contains("x(?:(?!AB).)*AB"))
