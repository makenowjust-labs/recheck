package codes.quine.labs.resyntax.ir

import codes.quine.labs.resyntax.charset.CaseMapping
import codes.quine.labs.resyntax.charset.CharSet
import codes.quine.labs.resyntax.charset.UnitMode

class IRCaseEquivalenceSuite extends munit.FunSuite:

  test("IRCaseEquivalence#equiv"):
    val chars = "1kK\u212asS\u017f\u00df\u1e9eiI\u0130\u0131\u03c3\u03c2\u03a3".map(_.toInt)
    val equivalences = Seq(
      IRCaseEquivalence.Identity,
      IRCaseEquivalence.Keyed(CaseMapping.SimpleFold, UnitMode.UTF16),
      IRCaseEquivalence.JavaUnicode,
      IRCaseEquivalence.JavaASCII,
      IRCaseEquivalence.PythonRegex(UnitMode.CodePoint)
    )
    for equivalence <- equivalences; c <- chars do
      val closure = equivalence.closure(CharSet.single(c))
      assertEquals(chars.filter(equivalence.equiv(c, _)), chars.filter(closure.contains), s"$equivalence, $c")
