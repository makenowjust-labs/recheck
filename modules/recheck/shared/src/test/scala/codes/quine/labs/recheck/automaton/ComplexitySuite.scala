package codes.quine.labs.recheck
package automaton

import codes.quine.labs.recheck.automaton.Complexity.*
import codes.quine.labs.recheck.diagnostics.AttackComplexity

class ComplexitySuite extends munit.FunSuite {
  test("Complexity#toAttackComplexity") {
    assertEquals(Constant.toAttackComplexity, AttackComplexity.Constant)
    assertEquals(Linear.toAttackComplexity, AttackComplexity.Linear)
    assertEquals(
      Polynomial(2, Witness(Seq((Seq('a'.toInt), Seq('a'.toInt))), Seq('a'.toInt))).toAttackComplexity,
      AttackComplexity.Polynomial(2, false)
    )
    assertEquals(
      Exponential(Witness(Seq((Seq('a'.toInt), Seq('a'.toInt))), Seq('a'.toInt))).toAttackComplexity,
      AttackComplexity.Exponential(false)
    )
  }

  test("Complexity.Vulnerable#bestRepeatCount") {
    val w = Witness(Seq((Seq('a'.toInt), Seq('a'.toInt))), Seq('b'.toInt))
    assertEquals(Exponential(w).bestRepeatCount(100_000, 4_000), 17)
    assertEquals(Polynomial(2, w).bestRepeatCount(100_000, 4_000), 448)
    assertEquals(Polynomial(2, w).bestRepeatCount(100_000, 100), 98)
  }
}
