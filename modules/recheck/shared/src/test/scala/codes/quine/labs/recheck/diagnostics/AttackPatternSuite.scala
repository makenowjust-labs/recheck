package codes.quine.labs.recheck
package diagnostics

import codes.quine.labs.recheck.exception.UnexpectedException
import codes.quine.labs.resyntax.charset.CharSet
import codes.quine.labs.resyntax.charset.UString
import codes.quine.labs.resyntax.charset.UnitMode
import codes.quine.labs.resyntax.ir.IRRequiredLiterals

class AttackPatternSuite extends munit.FunSuite:

  test("AttackPattern#fixedSize"):
    val attack = AttackPattern(
      Seq((UnitMode.UTF16.decode("ab"), UnitMode.UTF16.decode("cd"), 2)),
      UnitMode.UTF16.decode("ef"),
      1
    )
    assertEquals(attack.fixedSize, 4)

  test("AttackPattern#repeatSize"):
    val attack = AttackPattern(
      Seq((UnitMode.UTF16.decode("ab"), UnitMode.UTF16.decode("cd"), 2)),
      UnitMode.UTF16.decode("ef"),
      1
    )
    assertEquals(attack.repeatSize, 2)

  test("AttackPattern#size"):
    val (ab, cd) = (UnitMode.UTF16.decode("ab"), UnitMode.UTF16.decode("cd"))
    for (n, m) <- Seq((3, 2), (3, -1), (1, -2)) do
      val attack = AttackPattern(Seq((ab, cd, m), (UString.empty, cd, 0)), ab, n)
      assertEquals(attack.size, attack.asUString.length.toLong)

  test("AttackPattern#adjust"):
    val attack = AttackPattern(
      Seq((UnitMode.UTF16.decode("ab"), UnitMode.UTF16.decode("cd"), 2)),
      UnitMode.UTF16.decode("ef"),
      1
    )
    assertEquals(attack.adjust(AttackComplexity.Polynomial(2, true), UnitMode.UTF16, 100, 1000).n, 10)
    assertEquals(attack.adjust(AttackComplexity.Exponential(true), UnitMode.UTF16, 100, 1000).n, 6)
    // The string is within the size with the bias.
    assertEquals(attack.adjust(AttackComplexity.Exponential(true), UnitMode.UTF16, 100, 12).size, 12L)
    // A pump is repeated no times on a count less than its bias.
    val (a, b) = (UnitMode.UTF16.decode("a"), UnitMode.UTF16.decode("b"))
    val biased = AttackPattern(Seq((UString.empty, a, 10), (UString.empty, b, 0)), UString.empty, 1)
    for size <- 0 to 14 do
      val adjusted = biased.adjust(AttackComplexity.Exponential(true), UnitMode.UTF16, 100, size)
      assertEquals(adjusted.size, if size > 10 then size - size % 2L else size.toLong)
    // The largest size does not limit the count.
    for bias <- Seq(-2, 0, 2) do
      val pumped = AttackPattern(Seq((UString.empty, a, bias)), UString.empty, 1)
      assertEquals(pumped.adjust(AttackComplexity.Exponential(true), UnitMode.UTF16, 100, Int.MaxValue).n, 7)
    // The fixed parts are not shortened.
    assertEquals(attack.adjust(AttackComplexity.Exponential(true), UnitMode.UTF16, 100, 3).size, 4L)
    val paired = AttackPattern(Seq((UString(0xd800), UString(0xdc00), 0)), UString.empty, 1)
    intercept[UnexpectedException](
      paired.adjust(AttackComplexity.Exponential(true), UnitMode.UTF16CodePoint, 100, 1000)
    )

  test("AttackPattern#admitsAnyRepeatCount"):
    val (high, low, a) = (UString(0xd800), UString(0xdc00), UString('a'))

    def attack(pumps: (UString, UString)*)(suffix: UString): AttackPattern =
      AttackPattern(pumps.map((s, t) => (s, t, 0)), suffix, 2)

    val paired = Seq(
      // In a part.
      attack()(high ++ low),
      attack((a, high ++ low))(UString.empty),
      // From a prefix to its pump.
      attack((high, low))(UString.empty),
      // From a pump to itself.
      attack((UString.empty, low ++ a ++ high))(UString.empty),
      // From a pump to the next part.
      attack((a, high), (low, a))(UString.empty),
      attack((a, high))(low),
      // From a prefix to the next part, when the pump repeats no times.
      attack((high, a), (low, a))(UString.empty),
      attack((high, a))(low),
      attack((high, a), (UString.empty, a))(low),
      attack((high, a), (UString.empty, low))(UString.empty)
    )
    for p <- paired do
      assert(!p.admitsAnyRepeatCount(UnitMode.UTF16CodePoint), p)
      for unitMode <- Seq(UnitMode.UTF16, UnitMode.CodePoint) do assert(p.admitsAnyRepeatCount(unitMode), p)
    // A low surrogate before a high surrogate, or one after another unit, is a lone surrogate.
    assert(attack((low, a ++ high))(a ++ low).admitsAnyRepeatCount(UnitMode.UTF16CodePoint))
    assert(attack((high ++ a, low))(high ++ a).admitsAnyRepeatCount(UnitMode.UTF16CodePoint))

  test("AttackPattern.build"):
    val pumps = Seq((UString(0xd800), UString('a'), 0))
    assertEquals(
      AttackPattern.build(pumps, UString(0xdc00), 1, UnitMode.CodePoint),
      AttackPattern(pumps, UString(0xdc00), 1)
    )
    interceptMessage[UnexpectedException](
      "The attack string has a high surrogate followed by a low surrogate in UTF16CodePoint mode"
    )(AttackPattern.build(pumps, UString(0xdc00), 1, UnitMode.UTF16CodePoint))

  test("AttackPattern#asUString"):
    val attack = AttackPattern(
      Seq((UnitMode.UTF16.decode("ab"), UnitMode.UTF16.decode("cd"), 2)),
      UnitMode.UTF16.decode("ef"),
      1
    )
    assertEquals(attack.asUString, UnitMode.UTF16.decode("abcdcdcdef"))

  test("AttackPattern#missingLiterals"):
    def literals(str: String): IRRequiredLiterals = IRRequiredLiterals.of(str.map(c => CharSet.single(c)))

    for (bias, n) <- Seq((0, 100), (-98, 100)) do
      val attack = AttackPattern(
        Seq((UnitMode.UTF16.decode("ab"), UnitMode.UTF16.decode("cd"), bias)),
        UnitMode.UTF16.decode("ef"),
        n
      )
      for str <- Seq("", "ab", "bcdc", "dcdef") do assert(attack.missingLiterals(literals(str)).isEmpty, str)
      for str <- Seq("x", "abe", "efa") do assertEquals(attack.missingLiterals(literals(str)), literals(str))
      assertEquals(attack.missingLiterals(literals("c") ++ literals("c") ++ literals("a")), literals("a"))
    // A pump that repeats no times is not in the string.
    val attack = AttackPattern(Seq((UString.empty, UString('a'), 0)), UString('b'), 0)
    assertEquals(attack.missingLiterals(literals("a")), literals("a"))

  test("AttackPattern#toString"):
    val attack1 = AttackPattern(
      Seq((UnitMode.UTF16.decode("ab"), UnitMode.UTF16.decode("cd"), 2)),
      UnitMode.UTF16.decode("ef"),
      1
    )
    assertEquals(attack1.toString(AttackPatternStyle.JavaScript(unicode = false)), "'ab' + 'cd'.repeat(3) + 'ef'")
    val attack2 =
      AttackPattern(Seq((UnitMode.UTF16.decode(""), UnitMode.UTF16.decode("cd"), 2)), UnitMode.UTF16.decode("ef"), 1)
    assertEquals(attack2.toString(AttackPatternStyle.JavaScript(unicode = false)), "'cd'.repeat(3) + 'ef'")
    val attack3 =
      AttackPattern(Seq((UnitMode.UTF16.decode("ab"), UnitMode.UTF16.decode("cd"), 2)), UnitMode.UTF16.decode(""), 1)
    assertEquals(attack3.toString(AttackPatternStyle.JavaScript(unicode = false)), "'ab' + 'cd'.repeat(3)")

    // The default style is `JavaScript`.
    assertEquals(attack1.toString, "'ab' + 'cd'.repeat(3) + 'ef'")
    assertEquals(AttackPattern(Seq.empty, UString.empty, 0).toString, "''")
