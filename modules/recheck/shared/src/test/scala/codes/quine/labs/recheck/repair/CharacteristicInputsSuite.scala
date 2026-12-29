package codes.quine.labs.recheck
package repair

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.resyntax.dialect.Dialect

class CharacteristicInputsSuite extends munit.FunSuite:

  given ctx: Context = Context()

  def inputsOf(
      source: String,
      dialect: Dialect = Dialect.Java(),
      maxDFASize: Int = Int.MaxValue,
      maxNFASize: Int = Int.MaxValue
  ): Option[Seq[String]] =
    val inputs = CharacteristicInputs.of(
      ReDoS.parse(source, "", dialect).ir,
      maxBackReferenceStrings = 0,
      maxDFASize = maxDFASize,
      maxNFASize = maxNFASize
    )
    inputs.map(_.map(_.iterator.map(_.toChar).mkString))

  test("CharacteristicInputs.of"):
    // The patterns have the same characters, from the fewest states of the minimal DFA.
    val patterns = Seq("^[ab]*$", "^a*$", "^b*$", "^a*b*$", "^(?:ab)*$", "^(?:aa|b)*$", "^a*ba*$", "^(?:aaa|b)*$")
    for (a, i) <- patterns.zipWithIndex; b <- patterns.take(i) do
      assert(inputsOf(a).get.exists(input => input.matches(a) != input.matches(b)), clue((a, b)))

  test("CharacteristicInputs.of: unsupported"):
    assertEquals(inputsOf("^(?:ab)*$", maxDFASize = 1), None)
    assertEquals(inputsOf("^(a*)\\1$", maxNFASize = 1), None)

  test("CharacteristicInputs.of: approximated back-references"):
    // A back-reference reads what the group may match (e.g. `ab`), or nothing in JavaScript if the group is not set.
    val sources = Seq("^(a*|b)\\1$", "^(?=(a|b))\\w\\1$", "^(?>(a|b))\\1$", "^(?<!(b))(a*)\\2$", "^(a|b\\1)+(a*)\\2$")
    for source <- sources; dialect <- Seq(Dialect.Java(), Dialect.Perl()) do
      assert(inputsOf(source, dialect = dialect).get.contains("aa"), clue((source, dialect)))
    assert(inputsOf("^(a*)\\1$", dialect = Dialect.JavaScript()).get.contains("a"))

  test("CharacteristicInputs.of: back-references in turn"):
    // Each group is a back-reference to the next one, so the approximation nests as many times.
    def chain(size: Int): String = "^" + (2 to size).map(i => s"(\\$i)").mkString + "(a)$"
    assert(clue(inputsOf(chain(3), dialect = Dialect.JavaScript())).exists(_.contains("aaa")))
    assertEquals(inputsOf(chain(3000), dialect = Dialect.JavaScript()), None)

  test("CharacteristicInputs.of: approximated conditionals"):
    def inputs(source: String, dialect: Dialect): Set[String] = inputsOf(source, dialect = dialect).get.toSet
    for dialect <- Seq(Dialect.PCRE(), Dialect.Perl()) do
      assert(Set("ab", "c").subsetOf(clue(inputs("^(a)?(?(1)b|c)$", dialect))), clue(dialect))
      // The conditionals stay in the approximation of the back-references if they can.
      assert(Set("abc", "bd").subsetOf(clue(inputs("^(a)?(b*)\\2(?(1)c|d)$", dialect))), clue(dialect))
      // The branches are alternatives if the group is in an atomic group.
      assert(Set("ab", "c").subsetOf(clue(inputs("^(?>(a)?)(?(1)b|c)$", dialect))), clue(dialect))
    // The bodies of the look-around conditions have back-references too.
    assert(inputs("^(a*)(?(?=\\1c)c|b)$", Dialect.PCRE()).contains("ac"))
    assert(inputs("^(a*)(?(?<=\\1)c|b)$", Dialect.DotNet()).contains("ac"))
