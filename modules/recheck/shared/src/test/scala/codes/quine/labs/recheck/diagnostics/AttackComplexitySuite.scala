package codes.quine.labs.recheck.diagnostics

class AttackComplexitySuite extends munit.FunSuite:

  test("AttackComplexity#rank"):
    val complexities = Seq(
      AttackComplexity.Exponential(true),
      AttackComplexity.Polynomial(3, false),
      AttackComplexity.Polynomial(2, true),
      AttackComplexity.Linear,
      AttackComplexity.Constant
    )
    assertEquals(complexities.map(_.rank), Seq(Int.MinValue, -3, -2, -1, 0))
    assertEquals(AttackComplexity.Safe(true).rank, 0)

  test("AttackComplexity#toString"):
    assertEquals(AttackComplexity.Safe(false).toString, "safe")
    assertEquals(AttackComplexity.Safe(true).toString, "safe (fuzz)")
    assertEquals(AttackComplexity.Constant.toString, "constant")
    assertEquals(AttackComplexity.Linear.toString, "linear")
    assertEquals(AttackComplexity.Polynomial(2, false).toString, "2nd degree polynomial")
    assertEquals(AttackComplexity.Polynomial(2, true).toString, "2nd degree polynomial (fuzz)")
    assertEquals(AttackComplexity.Exponential(false).toString, "exponential")
    assertEquals(AttackComplexity.Exponential(true).toString, "exponential (fuzz)")
