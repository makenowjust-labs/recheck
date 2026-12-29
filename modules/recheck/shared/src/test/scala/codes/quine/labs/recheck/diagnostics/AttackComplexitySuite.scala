package codes.quine.labs.recheck.diagnostics

class AttackComplexitySuite extends munit.FunSuite:

  test("AttackComplexity#degree"):
    assertEquals(AttackComplexity.Safe(false).degree, 1)
    assertEquals(AttackComplexity.Constant.degree, 0)
    assertEquals(AttackComplexity.Linear.degree, 1)
    assertEquals(AttackComplexity.Polynomial(2, false).degree, 2)
    assertEquals(AttackComplexity.Exponential(false).degree, Int.MaxValue)

  test("AttackComplexity#toString"):
    assertEquals(AttackComplexity.Safe(false).toString, "safe")
    assertEquals(AttackComplexity.Safe(true).toString, "safe (fuzz)")
    assertEquals(AttackComplexity.Constant.toString, "constant")
    assertEquals(AttackComplexity.Linear.toString, "linear")
    assertEquals(AttackComplexity.Polynomial(2, false).toString, "2nd degree polynomial")
    assertEquals(AttackComplexity.Polynomial(2, true).toString, "2nd degree polynomial (fuzz)")
    assertEquals(AttackComplexity.Exponential(false).toString, "exponential")
    assertEquals(AttackComplexity.Exponential(true).toString, "exponential (fuzz)")
