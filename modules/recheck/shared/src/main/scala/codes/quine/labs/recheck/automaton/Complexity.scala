package codes.quine.labs.recheck
package automaton

import codes.quine.labs.recheck.diagnostics.AttackComplexity
import codes.quine.labs.recheck.diagnostics.Hotspot
import codes.quine.labs.recheck.diagnostics.RepeatCount

/** Complexity is a result of [[AutomatonChecker.check]] method. */
sealed abstract class Complexity[+A]:

  /** Converts this into the complexity of the diagnostics. */
  def toAttackComplexity: AttackComplexity

/** Complexity types. */
object Complexity:

  /** Safe is a common class for safe complexity. */
  sealed abstract class Safe extends Complexity[Nothing]:

    /** Converts this into the complexity of the diagnostics. */
    def toAttackComplexity: AttackComplexity.Safe

  /** Vulnerable is a common class for vulnerable complexity, which makes its witness and its hotspot when needed. */
  sealed abstract class Vulnerable[+A](newWitness: => Witness[A], newHotspot: => Hotspot) extends Complexity[A]:

    /** A witness for this complexity. */
    lazy val witness: Witness[A] = newWitness

    /** A hotspot for this. */
    lazy val hotspot: Hotspot = newHotspot

    /** The best repetition count of the pumps of the witness to take `limit` steps in at most `maxSize` characters. */
    def bestRepeatCount( /* Parameters: */ limit: Int, maxSize: Int): Int =
      RepeatCount.of(toAttackComplexity, witness.fixedSize, witness.repeatSize, limit, maxSize)

    /** Converts this into the complexity of the diagnostics. */
    def toAttackComplexity: AttackComplexity.Vulnerable

  /** Constant is the complexity of a RegExp that checks a match in constant time. */
  case object Constant extends Safe:

    def toAttackComplexity: AttackComplexity.Safe = AttackComplexity.Constant

  /** Linear is the complexity of a RegExp that checks a match in linear time. */
  case object Linear extends Safe:

    def toAttackComplexity: AttackComplexity.Safe = AttackComplexity.Linear

  /** Polynomial is the complexity of a RegExp that checks a match in polynomial time of the degree. */
  final class Polynomial[+A](val degree: Int, newWitness: => Witness[A], newHotspot: => Hotspot = Hotspot.empty)
      extends Vulnerable[A](newWitness, newHotspot):

    def toAttackComplexity: AttackComplexity.Vulnerable = AttackComplexity.Polynomial(degree, false)

  /** Exponential is the complexity of a RegExp that checks a match in exponential time. */
  final class Exponential[+A](newWitness: => Witness[A], newHotspot: => Hotspot = Hotspot.empty)
      extends Vulnerable[A](newWitness, newHotspot):

    def toAttackComplexity: AttackComplexity.Vulnerable = AttackComplexity.Exponential(false)
