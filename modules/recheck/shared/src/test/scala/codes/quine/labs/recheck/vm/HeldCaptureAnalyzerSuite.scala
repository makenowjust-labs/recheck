package codes.quine.labs.recheck
package vm

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.resyntax.dialect.Dialect
import codes.quine.labs.resyntax.dialect.Dialect.*

class HeldCaptureAnalyzerSuite extends munit.FunSuite:

  given ctx: Context = Context()

  def check(source: String, dialects: Dialect*)(expected: Int*)(using loc: munit.Location): Unit =
    for dialect <- dialects do
      assertEquals(
        HeldCaptureAnalyzer.analyze(ReDoS.parse(source, "", dialect).ir),
        expected.toSet,
        clue((source, dialect))
      )

  test("HeldCaptureAnalyzer.analyze: atomic matches"):
    for node <- Seq("(?=(a))", "(?!(a))", "(?<=(a))", "(?>(a))", "(a)?+") do
      check(s"^(?:$node(b)|c)", Java(), BoostRegex())(1)
      check(s"^(?:$node(b)|c)", PCRE(), ICU())()
      // Java holds them in the matching at the later positions.
      check(s"$node(b)", Java())(1)
      check(s"$node(b)", BoostRegex())()

  test("HeldCaptureAnalyzer.analyze: nothing to try after an atomic match"):
    for source <- Seq(
        "^(?>(a))b",
        "^(?:c|(?=(a))b)",
        "^(?:(?>(a))b){2}",
        "^(?=(?>(a)))b",
        "^a{2}((?>(b)))",
        "^(a|b)*+c"
      )
    do check(source, Java(), BoostRegex())()
    for source <- Seq("^c*(?>(a))", "^(?:(?=(a))b)*", "^(?:(?=(a))b*){2}", "^(?!(?>(a))b)", "^(?<=(?>(a)))b") do
      check(source, Java(), BoostRegex())(1)

  test("HeldCaptureAnalyzer.analyze: Java's iterations"):
    check("^(?:(a)b)*", BoostRegex(), PCRE())()
    // The capture of the repeated group itself is restored.
    check("^(?:(a)b)*", Java())(1)
    check("^(?:(a))*", Java())(1)
    check("^((a)b)*", Java())(2)
    check("^(a)*", Java())()
    check("^(?:(a)b)?", Java())()
    check("^(?:(a)b)*+", Java())()
    check("^(?:(a)b){2}", Java())()
    check("^c*(?:(a)b){2}", Java())(1)
    // Java restores the captures if it may backtrack in the iteration.
    for body <- Seq("(?:b|c)", "(?>b|c)", "b*", "b*+", "b{1,2}", "\\X") do check(s"^(?:(a)$body)*", Java())()
    for body <- Seq("b{2}", "(?=b|c)", "(?<=b|c)", "\\R") do check(s"^(?:(a)$body)*", Java())(1)
    // The first iteration of the outer repeat may set the capture last.
    check("^(?:(a)+|b)*", Java())(1)
    check("^(?:(a){1,2}|b)*", Java())(1)
    check("^(?:(a)+?|b)*", Java())()
    check("^(?:(a){2}|b)*", Java())()

  test("HeldCaptureAnalyzer.analyze: Perl's failures"):
    check("(?!(a))(b)", Perl())(1)
    check("(?<!(a))(b)", Perl())(1)
    check("(?(?!(a))b|(c))", Perl())(1, 2)
    check("(?=(a))(b)", Perl())()
    check("(?:(a)|b)(c)?", Perl())()
    check("(?:(a)|b)*", Perl())(1)
    check("(?:(a)?b){2}", Perl())(1)
    check("(?:(a){2}(b){1,2}(c){0,2}(d)*)+", Perl())(3, 4)

  test("HeldCaptureAnalyzer.analyze: Ruby's empty iterations"):
    check("(?:(a)|)*(b)", Ruby())(1)
    check("(?:(a)|b)*", Ruby())()
