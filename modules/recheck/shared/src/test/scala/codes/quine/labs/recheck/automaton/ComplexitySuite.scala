package codes.quine.labs.recheck
package automaton

import codes.quine.labs.recheck.automaton.Complexity.*
import codes.quine.labs.recheck.diagnostics.AttackComplexity
import codes.quine.labs.recheck.diagnostics.Hotspot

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

  test("Complexity.Vulnerable#witness") {
    var count = 0
    def newWitness: Witness[Char] =
      count += 1
      Witness(Seq((Seq('a'), Seq('a'))), Seq('b'))
    for c <- Seq(Exponential(newWitness), Polynomial(2, newWitness)) do
      count = 0
      c.toAttackComplexity
      assertEquals(count, 0)
      assertEquals(c.witness, Witness(Seq((Seq('a'), Seq('a'))), Seq('b')))
      c.witness
      assertEquals(count, 1)
  }

  test("Complexity.Vulnerable#hotspot") {
    val w = Witness(Seq((Seq('a'), Seq('a'))), Seq('b'))
    val hotspot = Hotspot(Seq(Hotspot.Spot(0, 1, Hotspot.Hot)))
    assertEquals(Exponential(w, hotspot).hotspot, hotspot)
    assertEquals(Polynomial(2, w, hotspot).hotspot, hotspot)
    assertEquals(Exponential(w).hotspot, Hotspot.empty)
    assertEquals(Polynomial(2, w).hotspot, Hotspot.empty)
  }

  test("Complexity.Vulnerable#bestRepeatCount") {
    val w = Witness(Seq((Seq('a'.toInt), Seq('a'.toInt))), Seq('b'.toInt))
    assertEquals(Exponential(w).bestRepeatCount(100_000, 4_000), 17)
    assertEquals(Polynomial(2, w).bestRepeatCount(100_000, 4_000), 448)
    assertEquals(Polynomial(2, w).bestRepeatCount(100_000, 100), 98)
  }
}
