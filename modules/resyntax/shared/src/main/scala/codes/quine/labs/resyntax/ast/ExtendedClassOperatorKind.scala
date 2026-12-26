package codes.quine.labs.resyntax.ast

/** ExtendedClassOperatorKind is a binary operator of Perl's extended bracketed character class, as written. */
sealed abstract class ExtendedClassOperatorKind extends Product with Serializable

object ExtendedClassOperatorKind:

  /** Ampersand is `&`, the intersection. */
  case object Ampersand extends ExtendedClassOperatorKind

  /** Plus is `+`, the union. */
  case object Plus extends ExtendedClassOperatorKind

  /** Bar is `|`, the union. */
  case object Bar extends ExtendedClassOperatorKind

  /** Minus is `-`, the difference. */
  case object Minus extends ExtendedClassOperatorKind

  /** Caret is `^`, the symmetric difference. */
  case object Caret extends ExtendedClassOperatorKind
