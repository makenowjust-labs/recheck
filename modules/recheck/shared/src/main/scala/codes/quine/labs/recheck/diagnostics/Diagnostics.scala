package codes.quine.labs.recheck
package diagnostics

import codes.quine.labs.resyntax.charset.UnitMode
import codes.quine.labs.resyntax.dialect.Dialect
import codes.quine.labs.resyntax.dialect.UsageKind

/** Diagnostics is what `ReDoS.check` reports: the evidence for judging the ReDoS risk of a RegExp, not a verdict. */
sealed abstract class Diagnostics extends Product with Serializable

/** Diagnostics types. */
object Diagnostics:

  /** Safe is the type of the diagnostics in which the checking found no attack string. */
  final case class Safe(
      source: String,
      flags: String,
      dialect: Dialect,
      unitMode: UnitMode,
      usage: UsageKind,
      complexity: AttackComplexity.Safe,
      refutedAttacks: Seq[RefutedAttack],
      checker: Checker,
      upperBound: Option[UpperBound] = None
  ) extends Diagnostics:

    override def toString: String =
      s"""|Input     : /$source/$flags
          |Dialect   : ${show(dialect)}
          |Usage     : ${usage.name}
          |Status    : safe
          |Complexity: $complexity
          |Checker   : $checker""".stripMargin + showUpperBound(source, flags, upperBound) +
        showRefutedAttacks(dialect, unitMode, refutedAttacks)

  /** Vulnerable is the type of the diagnostics with the attack string that the checking found. */
  final case class Vulnerable(
      source: String,
      flags: String,
      dialect: Dialect,
      unitMode: UnitMode,
      usage: UsageKind,
      complexity: AttackComplexity.Vulnerable,
      attack: AttackPattern,
      hotspot: Hotspot,
      runtimeAttack: Option[RuntimeAttack],
      refutedAttacks: Seq[RefutedAttack],
      checker: Checker,
      upperBound: Option[UpperBound] = None
  ) extends Diagnostics:

    override def toString: String =
      val lines = Seq(
        s"Input         : /$source/$flags",
        s"Dialect       : ${show(dialect)}",
        s"Usage         : ${usage.name}",
        "Status        : vulnerable",
        s"Complexity    : $complexity",
        s"Attack string : ${attack.toString(AttackPatternStyle.of(dialect, unitMode))}",
        s"Hotspot       : /${hotspot.highlight(source)}/$flags"
      ) ++ runtimeAttack.map(r => s"Runtime attack: $r") :+ s"Checker       : $checker"
      lines.mkString("\n") + showUpperBound(source, flags, upperBound) +
        showRefutedAttacks(dialect, unitMode, refutedAttacks)

  /** Unknown is the type of the diagnostics of a checking that could not finish because of an error. */
  final case class Unknown(
      source: String,
      flags: String,
      dialect: Dialect,
      /** The unit mode of the pattern, or `None` when the error happened on parsing the pattern. */
      unitMode: Option[UnitMode],
      /** The usage that the pattern is checked for, or `None` when the error happened on parsing the pattern. */
      usage: Option[UsageKind],
      error: ErrorKind,
      refutedAttacks: Seq[RefutedAttack],
      checker: Option[Checker],
      upperBound: Option[UpperBound] = None
  ) extends Diagnostics:

    require(refutedAttacks.isEmpty || unitMode.isDefined, "refuted attacks without the unit mode")

    override def toString: String =
      s"""|Input  : /$source/$flags
          |Dialect: ${show(dialect)}
          |Usage  : ${usage.map(_.name).getOrElse("(none)")}
          |Status : unknown
          |Error  : $error
          |Checker: ${checker.map(_.toString).getOrElse("(none)")}""".stripMargin +
        showUpperBound(source, flags, upperBound) + unitMode.fold("")(showRefutedAttacks(dialect, _, refutedAttacks))

  /** Returns the section of the upper bound after a blank line, or an empty string if there is none.
    *
    * {{{
    * Upper bound:
    * - Complexity: exponential
    *   Hotspot   : /^(a|aa)\1*$/
    * }}}
    */
  private def showUpperBound(source: String, flags: String, upperBound: Option[UpperBound]): String =
    upperBound.fold(""): b =>
      val hotspot = Option.when(b.hotspot.spots.nonEmpty)(s"\n  Hotspot   : /${b.hotspot.highlight(source)}/$flags")
      s"\n\nUpper bound:\n- Complexity: ${b.complexity}${hotspot.getOrElse("")}"

  /** Returns the section listing the refuted attacks after a blank line, or an empty string if there is none. */
  private def showRefutedAttacks(dialect: Dialect, unitMode: UnitMode, refutedAttacks: Seq[RefutedAttack]): String =
    if refutedAttacks.isEmpty then ""
    else
      val style = AttackPatternStyle.of(dialect, unitMode)
      val items = refutedAttacks.map: r =>
        s"""|- Complexity    : ${r.complexity}
            |  Attack string : ${r.attack.toString(style)}
            |  Runtime attack: ${r.runtimeAttack}""".stripMargin
      items.mkString("\n\nRefuted attacks:\n", "\n", "")

  /** Returns the dialect with its settings other than `usage` on one line (e.g. `python (type: str)`). */
  private def show(dialect: Dialect): String =
    val settings = dialect match
      case Dialect.Python(tpe, _)        => Seq(s"type: ${tpe.name}")
      case Dialect.PythonRegex(tpe, _)   => Seq(s"type: ${tpe.name}")
      case Dialect.Ruby(encoding, _)     => Seq(s"encoding: ${encoding.name}")
      case Dialect.Perl(utf8, source, _) => Seq(s"utf8: $utf8", s"source: ${source.name}")
      case Dialect.BoostRegex(tpe, _)    => Seq(s"type: ${tpe.name}")
      case _: Dialect.JavaScript | _: Dialect.Java | _: Dialect.DotNet | _: Dialect.PCRE | _: Dialect.ICU => Seq.empty
    if settings.isEmpty then dialect.name else settings.mkString(s"${dialect.name} (", ", ", ")")

  /** Checker is the checker that gives the diagnostics. */
  enum Checker:

    /** An automaton theory based checker. */
    case Automaton

    /** A fuzzing based checker. */
    case Fuzz

    override def toString: String = this match
      case Automaton => "automaton"
      case Fuzz      => "fuzz"

  /** ErrorKind is the reason for unknown diagnostics. */
  sealed abstract class ErrorKind extends Serializable with Product

  /** ErrorKind types. */
  object ErrorKind:

    /** Timeout is a timeout on RegExp analyzing. */
    case object Timeout extends ErrorKind:

      override def toString: String = "timeout"

    /** Cancel is a cancel on RegExp analyzing. */
    case object Cancel extends ErrorKind:

      override def toString: String = "cancel"

    /** Unsupported is an error that the RegExp pattern is not supported yet. */
    final case class Unsupported(message: String) extends ErrorKind:

      override def toString: String = s"unsupported ($message)"

    /** InvalidRegExp is an error that the RegExp pattern is invalid on parsing or semantics. */
    final case class InvalidRegExp(message: String) extends ErrorKind:

      override def toString: String = s"invalid RegExp ($message)"

    /** RuntimeAttacksRefuted is an error that the runtime refutes as many attacks as `maxRefutedAttacks`. */
    case object RuntimeAttacksRefuted extends ErrorKind:

      override def toString: String = "runtime attacks refuted"

    /** Unexpected is an unexpected error. */
    final case class Unexpected(message: String) extends ErrorKind:

      override def toString: String = s"unexpected ($message)"
