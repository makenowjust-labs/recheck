package codes.quine.labs.recheck.fuzz

import codes.quine.labs.recheck.automaton.Complexity
import codes.quine.labs.recheck.diagnostics.AttackComplexity
import codes.quine.labs.resyntax.charset.UChar

/** AttackBound is the steepest growth of the attacks to try, which the upper bound of the pattern may lower. */
private[fuzz] final case class AttackBound(
    /** Whether to try an exponential attack. */
    triesExponential: Boolean,
    /** The maximum degree of the polynomial attacks to try. */
    maxTriedDegree: Int
):

  /** Whether the growth is the steepest one of the attacks to try. */
  def isSteepest(growth: Growth): Boolean =
    if triesExponential then growth == Growth.Exponential else growth.degree >= maxTriedDegree

  /** Returns the complexity of the attack of the growth. */
  def complexityOf(growth: Growth): AttackComplexity.Vulnerable = growth match
    case Growth.Exponential if triesExponential => AttackComplexity.Exponential(true)
    case _                                      => AttackComplexity.Polynomial(growth.degree.min(maxTriedDegree), true)

private[fuzz] object AttackBound:

  /** Returns the bound of the attacks under the upper bound, if any. */
  def of(
      upperBound: Option[Seq[Complexity.Vulnerable[UChar]]],
      // Parameters:
      maxDegree: Int
  ): AttackBound = upperBound match
    case Some(vulnerable) if !vulnerable.exists(_.isInstanceOf[Complexity.Exponential[?]]) =>
      val degree = vulnerable.collect { case p: Complexity.Polynomial[?] => p.degree }.max
      AttackBound(false, degree.min(maxDegree))
    case _ => AttackBound(true, maxDegree)
