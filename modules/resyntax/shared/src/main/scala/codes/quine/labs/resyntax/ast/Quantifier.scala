package codes.quine.labs.resyntax.ast

/** Quantifier is a repetition quantifier node.
  *
  * {{{
  * Quantifier ::=
  *   "*" BacktrackStrategy
  *   "+" BacktrackStrategy
  *   "?" BacktrackStrategy
  *   "{" Int "}" BacktrackStrategy
  *   "{" Int "," Int "}" BacktrackStrategy
  *   "{" Int ",}" BacktrackStrategy
  *   "{," Int "}" BacktrackStrategy
  * }}}
  */
sealed abstract class Quantifier extends Product with Serializable:

  def strategy: BacktrackStrategy

  /** The least number of the iterations. */
  def minCount: Int = this match
    case Quantifier.Star(_) | Quantifier.Question(_) | Quantifier.MaxBounded(_, _) => 0
    case Quantifier.Plus(_)                                                        => 1
    case Quantifier.Exact(n, _)                                                    => n
    case Quantifier.Bounded(min, _, _)                                             => min
    case Quantifier.Unbounded(min, _)                                              => min

  /** The largest number of the iterations, or `None` without a limit. */
  def maxCount: Option[Int] = this match
    case Quantifier.Star(_) | Quantifier.Plus(_) | Quantifier.Unbounded(_, _) => None
    case Quantifier.Question(_)                                               => Some(1)
    case Quantifier.Exact(n, _)                                               => Some(n)
    case Quantifier.Bounded(_, max, _)                                        => Some(max)
    case Quantifier.MaxBounded(max, _)                                        => Some(max)

  /** Returns the quantifier of the same numbers with the strategy. */
  def withStrategy(strategy: BacktrackStrategy): Quantifier = this match
    case Quantifier.Star(_)              => Quantifier.Star(strategy)
    case Quantifier.Plus(_)              => Quantifier.Plus(strategy)
    case Quantifier.Question(_)          => Quantifier.Question(strategy)
    case Quantifier.Exact(n, _)          => Quantifier.Exact(n, strategy)
    case Quantifier.Bounded(min, max, _) => Quantifier.Bounded(min, max, strategy)
    case Quantifier.MaxBounded(max, _)   => Quantifier.MaxBounded(max, strategy)
    case Quantifier.Unbounded(min, _)    => Quantifier.Unbounded(min, strategy)

object Quantifier:

  /** Star is a star quantifier (e.g. `*`). */
  final case class Star(strategy: BacktrackStrategy) extends Quantifier

  /** Plus is a plus quantifier (e.g. `+`). */
  final case class Plus(strategy: BacktrackStrategy) extends Quantifier

  /** Question is a question quantifier (e.g. `?`). */
  final case class Question(strategy: BacktrackStrategy) extends Quantifier

  /** Exact is an exact number bounded quantifier (e.g. `{2}`). */
  final case class Exact(n: Int, strategy: BacktrackStrategy) extends Quantifier

  /** Bounded is a bounded quantifier (e.g. `{2,3}`). */
  final case class Bounded(min: Int, max: Int, strategy: BacktrackStrategy) extends Quantifier

  /** MaxBounded is an alternative bounded quantifier (e.g. `{,3}`). */
  final case class MaxBounded(max: Int, strategy: BacktrackStrategy) extends Quantifier

  /** Unbounded is an unbounded quantifier (e.g. `{2,}`). */
  final case class Unbounded(min: Int, strategy: BacktrackStrategy) extends Quantifier
