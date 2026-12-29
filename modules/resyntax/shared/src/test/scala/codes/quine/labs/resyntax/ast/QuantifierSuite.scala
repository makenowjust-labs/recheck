package codes.quine.labs.resyntax.ast

import codes.quine.labs.resyntax.ast.Quantifier.*

class QuantifierSuite extends munit.FunSuite:

  /** Returns the quantifiers of every kind with the strategy. */
  def quantifiers(s: BacktrackStrategy): Seq[Quantifier] =
    Seq(Star(s), Plus(s), Question(s), Exact(2, s), Bounded(2, 3, s), MaxBounded(3, s), Unbounded(2, s))

  test("Quantifier#minCount"):
    assertEquals(quantifiers(BacktrackStrategy.Greedy).map(_.minCount), Seq(0, 1, 0, 2, 2, 0, 2))

  test("Quantifier#maxCount"):
    assertEquals(
      quantifiers(BacktrackStrategy.Greedy).map(_.maxCount),
      Seq(None, None, Some(1), Some(2), Some(3), Some(3), None)
    )

  test("Quantifier#withStrategy"):
    assertEquals(
      quantifiers(BacktrackStrategy.Greedy).map(_.withStrategy(BacktrackStrategy.Lazy)),
      quantifiers(BacktrackStrategy.Lazy)
    )
