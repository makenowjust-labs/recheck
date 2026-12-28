package codes.quine.labs.recheck
package diagnostics

import codes.quine.labs.resyntax.charset.UnitMode
import codes.quine.labs.resyntax.dialect.Dialect as DialectParameter
import codes.quine.labs.resyntax.dialect.PerlSource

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
      usage: Usage,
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
      usage: Usage,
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
      usage: Option[Usage],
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

  /** Returns the dialect with its settings on one line (e.g. `python (type: str)`). */
  private def show(dialect: Dialect): String =
    val settings = dialect match
      case Dialect.Python(tpe)        => Seq(s"type: ${tpe.name}")
      case Dialect.PythonRegex(tpe)   => Seq(s"type: ${tpe.name}")
      case Dialect.Ruby(encoding)     => Seq(s"encoding: ${encoding.name}")
      case Dialect.Perl(utf8, source) => Seq(s"utf8: $utf8", s"source: ${source.name}")
      case Dialect.BoostRegex(tpe)    => Seq(s"type: ${tpe.name}")
      case Dialect.JavaScript | Dialect.Java | Dialect.DotNet | Dialect.PCRE | Dialect.ICU => Seq.empty
    if settings.isEmpty then dialect.name else settings.mkString(s"${dialect.name} (", ", ", ")")

  /** Dialect is the dialect of the pattern, with the settings of the `dialect` parameter other than `usage`. */
  enum Dialect:

    case JavaScript

    case Java

    case DotNet

    case PCRE

    case Python(`type`: DialectParameter.Python.Type)

    case PythonRegex(`type`: DialectParameter.Python.Type)

    case Ruby(encoding: DialectParameter.Ruby.Encoding)

    case Perl(utf8: Boolean, source: PerlSource)

    case ICU

    case BoostRegex(`type`: DialectParameter.BoostRegex.Type)

    def name: String = this match
      case JavaScript     => "javascript"
      case Java           => "java"
      case DotNet         => "dotnet"
      case PCRE           => "pcre"
      case _: Python      => "python"
      case _: PythonRegex => "python-regex"
      case _: Ruby        => "ruby"
      case _: Perl        => "perl"
      case ICU            => "icu"
      case _: BoostRegex  => "boost-regex"

  object Dialect:

    /** Returns the dialect of the `dialect` parameter. */
    def from(dialect: DialectParameter): Dialect = dialect match
      case _: DialectParameter.JavaScript         => JavaScript
      case _: DialectParameter.Java               => Java
      case _: DialectParameter.DotNet             => DotNet
      case _: DialectParameter.PCRE               => PCRE
      case DialectParameter.Python(tpe, _)        => Python(tpe)
      case DialectParameter.PythonRegex(tpe, _)   => PythonRegex(tpe)
      case DialectParameter.Ruby(encoding, _)     => Ruby(encoding)
      case DialectParameter.Perl(utf8, source, _) => Perl(utf8, source)
      case _: DialectParameter.ICU                => ICU
      case DialectParameter.BoostRegex(tpe, _)    => BoostRegex(tpe)

  /** Usage is the usage that the pattern is checked for, which is the one that `auto` stands for if it is given. */
  enum Usage:

    /** Match is the first match from each position of the input. */
    case Match

    /** PrefixMatch is a match only at the start of the input. */
    case PrefixMatch

    /** FullMatch is a match of the whole input. */
    case FullMatch

    /** MatchLoop is a loop of the search from the end of the last match. */
    case MatchLoop

    /** ContiguousMatchLoop is a loop of a match only at the end of the last match. */
    case ContiguousMatchLoop

    def name: String = this match
      case Match               => "match"
      case PrefixMatch         => "prefix-match"
      case FullMatch           => "full-match"
      case MatchLoop           => "match-loop"
      case ContiguousMatchLoop => "contiguous-match-loop"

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
