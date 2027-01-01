package codes.quine.labs.recheck
package fuzz

import codes.quine.labs.recheck.automaton.AutomatonChecker
import codes.quine.labs.recheck.automaton.Complexity
import codes.quine.labs.recheck.automaton.EpsNFABuilder
import codes.quine.labs.recheck.automaton.StepBound
import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.exception.UnsupportedException
import codes.quine.labs.recheck.parameters.AlphabetRepresentative
import codes.quine.labs.resyntax.charset.UChar
import codes.quine.labs.resyntax.ir.IRPattern

/** UpperBoundChecker checks the upper bound of the complexity of a pattern, which tells the patterns without attacks
  * and the witnesses to start the fuzzing from.
  */
private[fuzz] object UpperBoundChecker:

  /** Checks the upper bound of the complexity of the pattern by the automaton checker on its simplified automata (see
    * [[EpsNFABuilder.buildSimplified]] and [[IRPattern.approximateRepeats]]).
    *
    * It returns the vulnerable complexities of the bound from the worst, at most `maxInitialGenerationSize` but at
    * least one if any, which are empty if the bound is linear, or `None` if there is no bound.
    */
  def check(
      ir: IRPattern,
      // Parameters:
      alphabetRepresentative: AlphabetRepresentative,
      attackLimit: Int,
      exponentialAttackLimit: Int,
      maxGeneStringSize: Int,
      maxInitialGenerationSize: Int,
      maxNFASize: Int,
      maxRepeatCount: Int
  )(using ctx: Context): Option[Seq[Complexity.Vulnerable[UChar]]] =
    checkApproximated(
      ir,
      ir.dropUniversalTail.approximateRepeats(maxRepeatCount),
      maxInitialGenerationSize.max(1),
      alphabetRepresentative = alphabetRepresentative,
      attackLimit = attackLimit,
      exponentialAttackLimit = exponentialAttackLimit,
      maxGeneStringSize = maxGeneStringSize,
      maxNFASize = maxNFASize,
      maxRepeatCount = maxRepeatCount
    )

  /** Checks whether the steps of the pattern grow linearly on the strings longer than what its counts count, and cannot
    * reach `attackLimit` on the shorter ones, so that the pattern has no attack to find.
    */
  def isLinearBeyondCounts(
      ir: IRPattern,
      upperBound: Option[Seq[Complexity.Vulnerable[UChar]]],
      // Parameters:
      attackLimit: Int,
      boundedWidthRatio: Double,
      exponentialAttackLimit: Int,
      maxGeneStringSize: Int,
      maxNFASize: Int,
      maxRepeatCount: Int
  )(using ctx: Context): Boolean =
    val degree = upperBound
      .filter(_.forall(_.isInstanceOf[Complexity.Polynomial[?]]))
      .map(_.collect { case p: Complexity.Polynomial[?] => p.degree }.max)
    degree.exists: degree =>
      val width = boundedWidthRatio * Measurer.boundedWidthOf(ir.node)
      val reaches = ir.size * Math.pow(width, degree) >= attackLimit
      val tail = ir.dropUniversalTail
      val flattened = tail.flattenRepeats(maxRepeatCount)
      // Without a repetition to flatten, the bound beyond the counts is `upperBound`.
      // The characters of the witnesses do not matter to whether the bound is linear.
      !reaches && flattened != tail.approximateRepeats(maxRepeatCount) &&
      checkApproximated(
        ir,
        flattened,
        1,
        alphabetRepresentative = AlphabetRepresentative.Smallest,
        attackLimit = attackLimit,
        exponentialAttackLimit = exponentialAttackLimit,
        maxGeneStringSize = maxGeneStringSize,
        maxNFASize = maxNFASize,
        maxRepeatCount = maxRepeatCount
      ).exists(_.isEmpty)

  /** Checks the upper bound of the pattern on its approximated one, and returns the vulnerable complexities from the
    * worst, up to `complexityCount`.
    */
  private def checkApproximated(
      ir: IRPattern,
      approximated: IRPattern,
      complexityCount: Int,
      // Parameters:
      alphabetRepresentative: AlphabetRepresentative,
      attackLimit: Int,
      exponentialAttackLimit: Int,
      maxGeneStringSize: Int,
      maxNFASize: Int,
      maxRepeatCount: Int
  )(using ctx: Context): Option[Seq[Complexity.Vulnerable[UChar]]] =
    val bound =
      try
        val simplified = EpsNFABuilder.buildSimplified(approximated, false, maxNFASize)
        Option.when(simplified.isUpperBound):
          val orderedNFA = simplified.epsNFA.restrictInputs(simplified.orderedNFA)
          // The look-ahead DFA of the upper bound has the single state.
          // The complexities are taken here, since the search for them may throw `UnsupportedException` too.
          AutomatonChecker
            .check(
              orderedNFA.mapAlphabet(alphabetRepresentative.of),
              true,
              maxDFASize = Int.MaxValue,
              maxNFASize = maxNFASize
            )
            .collect { case v: Complexity.Vulnerable[UChar] => v }
            .take(complexityCount)
            .toVector
      catch
        case _: UnsupportedException => None
    // A linear bound may hide a large constant (e.g. the `2^50` paths of `(a?){50}`).
    def reaches: Boolean = StepBound.reaches(
      ir,
      attackLimit = attackLimit,
      exponentialAttackLimit = exponentialAttackLimit,
      maxGeneStringSize = maxGeneStringSize,
      maxNFASize = maxNFASize,
      maxRepeatCount = maxRepeatCount
    )
    if bound.exists(_.isEmpty) && reaches then
      ctx.log("fuzz: no upper bound for too many steps")
      None
    else bound
