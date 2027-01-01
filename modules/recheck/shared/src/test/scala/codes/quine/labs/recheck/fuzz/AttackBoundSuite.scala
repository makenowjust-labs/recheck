package codes.quine.labs.recheck
package fuzz

import codes.quine.labs.recheck.automaton.Complexity
import codes.quine.labs.recheck.diagnostics.AttackComplexity

class AttackBoundSuite extends munit.FunSuite with FuzzHelper:

  /** The growth of a polynomial of the degree. */
  def polynomial(degree: Int): Growth = Growth.Polynomial(1, 1, Vector.fill(degree + 1)(BigInt(1)))

  test("AttackBound.of"):
    assertEquals(AttackBound.of(None, 4), AttackBound(true, 4))
    assertEquals(AttackBound.of(Some(Seq(Complexity.Exponential(witness))), 4), AttackBound(true, 4))
    assertEquals(
      AttackBound.of(Some(Seq(Complexity.Polynomial(3, witness), Complexity.Polynomial(2, witness))), 4),
      AttackBound(false, 3)
    )
    assertEquals(AttackBound.of(Some(Seq(Complexity.Polynomial(5, witness))), 4), AttackBound(false, 4))

  test("AttackBound#isSteepest"):
    assert(AttackBound(true, 4).isSteepest(Growth.Exponential))
    assert(!AttackBound(true, 4).isSteepest(polynomial(4)))
    assert(AttackBound(false, 3).isSteepest(Growth.Exponential))
    assert(AttackBound(false, 3).isSteepest(polynomial(3)))
    assert(!AttackBound(false, 3).isSteepest(polynomial(2)))

  test("AttackBound#complexityOf"):
    assertEquals(AttackBound(true, 4).complexityOf(Growth.Exponential), AttackComplexity.Exponential(true))
    assertEquals(AttackBound(true, 4).complexityOf(polynomial(2)), AttackComplexity.Polynomial(2, true))
    // A growth steeper than the bound is the one of the bound.
    assertEquals(AttackBound(true, 4).complexityOf(polynomial(5)), AttackComplexity.Polynomial(4, true))
    assertEquals(AttackBound(false, 3).complexityOf(Growth.Exponential), AttackComplexity.Polynomial(3, true))
