package codes.quine.labs.recheck
package diagnostics

import codes.quine.labs.recheck.exception.CancelException
import codes.quine.labs.recheck.exception.InvalidKeepException
import codes.quine.labs.recheck.exception.InvalidRegExpException
import codes.quine.labs.recheck.exception.ReDoSException
import codes.quine.labs.recheck.exception.RuntimeAttacksRefutedException
import codes.quine.labs.recheck.exception.TimeoutException
import codes.quine.labs.recheck.exception.UnexpectedException
import codes.quine.labs.recheck.exception.UnsupportedException
import codes.quine.labs.resyntax.charset.UnitMode
import codes.quine.labs.resyntax.dialect.Dialect as DialectParameter
import codes.quine.labs.resyntax.dialect.PerlSource
import codes.quine.labs.resyntax.dialect.UsageKind

/** Diagnostics is what `ReDoS.check` reports: the evidence for judging the ReDoS risk of a RegExp, not a verdict. */
sealed abstract class Diagnostics extends Product with Serializable:

  /** Returns the text of the diagnostics, which highlights the hotspots by escape sequences if `color` is `true`, and
    * lists their spots otherwise.
    */
  final def format(color: Boolean): String = LoneSurrogate.escape(show(color))

  /** Returns the text of [[format]], whose source may have lone surrogates. */
  protected def show(color: Boolean): String

  final override def toString: String = format(color = true)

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
      upperBound: Option[UpperBound] = None,
      warnings: Seq[Warning] = Seq.empty
  ) extends Diagnostics:

    protected def show(color: Boolean): String =
      val lines = Seq(
        s"Input     : /$source/$flags",
        s"Dialect   : ${showDialect(dialect)}",
        s"Usage     : ${usage.name}",
        "Status    : safe",
        s"Complexity: $complexity",
        s"Checker   : $checker"
      )
      lines.mkString("\n") + showUpperBound(source, flags, upperBound, color) +
        showRefutedAttacks(dialect, unitMode, refutedAttacks) + showWarnings(warnings)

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
      upperBound: Option[UpperBound] = None,
      warnings: Seq[Warning] = Seq.empty
  ) extends Diagnostics:

    protected def show(color: Boolean): String =
      val lines = Seq(
        s"Input         : /$source/$flags",
        s"Dialect       : ${showDialect(dialect)}",
        s"Usage         : ${usage.name}",
        "Status        : vulnerable",
        s"Complexity    : $complexity",
        s"Attack string : ${attack.toString(AttackPatternStyle.of(dialect, unitMode))}",
        s"Hotspot       :${showHotspot(source, flags, hotspot, color, indent = "  ")}"
      ) ++ runtimeAttack.map(r => s"Runtime attack: $r") :+ s"Checker       : $checker"
      lines.mkString("\n") + showUpperBound(source, flags, upperBound, color) +
        showRefutedAttacks(dialect, unitMode, refutedAttacks) + showWarnings(warnings)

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
      upperBound: Option[UpperBound] = None,
      warnings: Seq[Warning] = Seq.empty
  ) extends Diagnostics:

    require(refutedAttacks.isEmpty || unitMode.isDefined, "refuted attacks without the unit mode")

    protected def show(color: Boolean): String =
      val lines = Seq(
        s"Input  : /$source/$flags",
        s"Dialect: ${showDialect(dialect)}",
        s"Usage  : ${usage.map(_.name).getOrElse("(none)")}",
        "Status : unknown",
        s"Error  : $error",
        s"Checker: ${checker.map(_.toString).getOrElse("(none)")}"
      )
      lines.mkString("\n") + showUpperBound(source, flags, upperBound, color) +
        unitMode.fold("")(showRefutedAttacks(dialect, _, refutedAttacks)) + showWarnings(warnings)

  /** Returns the text after the colon of a hotspot, which is the list of its spots with the indent without the color.
    */
  private def showHotspot(source: String, flags: String, hotspot: Hotspot, color: Boolean, indent: String): String =
    if color then s" /${hotspot.highlight(source)}/$flags"
    else if hotspot.spots.isEmpty then " (none)"
    else hotspot.describe(source).map(line => s"\n$indent$line").mkString

  /** Returns the section of the upper bound after a blank line, or an empty string if there is none.
    *
    * {{{
    * Upper bound:
    * - Complexity: exponential
    *   Hotspot   : /^(a|aa)\1*$/
    * }}}
    */
  private def showUpperBound(source: String, flags: String, upperBound: Option[UpperBound], color: Boolean): String =
    upperBound.fold(""): b =>
      val hotspot = Option.when(b.hotspot.spots.nonEmpty):
        s"\n  Hotspot   :${showHotspot(source, flags, b.hotspot, color, indent = "    ")}"
      s"\n\nUpper bound:\n- Complexity: ${b.complexity}${hotspot.getOrElse("")}"

  /** Returns the section listing the refuted attacks after a blank line, or an empty string if there is none. */
  private def showRefutedAttacks(dialect: Dialect, unitMode: UnitMode, refutedAttacks: Seq[RefutedAttack]): String =
    if refutedAttacks.isEmpty then ""
    else
      val style = AttackPatternStyle.of(dialect, unitMode)
      val lines = refutedAttacks.flatMap: r =>
        Seq(
          s"- Complexity    : ${r.complexity}",
          s"  Attack string : ${r.attack.toString(style)}",
          s"  Runtime attack: ${r.runtimeAttack}"
        )
      lines.mkString("\n\nRefuted attacks:\n", "\n", "")

  /** Returns the section listing the warnings after a blank line, or an empty string if there is none. */
  private def showWarnings(warnings: Seq[Warning]): String =
    if warnings.isEmpty then "" else warnings.map(w => s"- $w").mkString("\n\nWarnings:\n", "\n", "")

  /** Returns the dialect with its settings on one line (e.g. `python (type: str)`). */
  private def showDialect(dialect: Dialect): String =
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

    /** Returns the kind of the exception. */
    def from(ex: ReDoSException): ErrorKind = ex match
      case _: TimeoutException               => Timeout
      case _: CancelException                => Cancel
      case ex: UnsupportedException          => Unsupported(ex.getMessage)
      case ex: InvalidRegExpException        => InvalidRegExp(ex.getMessage)
      case ex: InvalidKeepException          => InvalidKeep(ex.getMessage)
      case _: RuntimeAttacksRefutedException => RuntimeAttacksRefuted
      case ex: UnexpectedException           => Unexpected(ex.getMessage)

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

    /** InvalidKeep is an error that what a repair keeps refers to no capture of the RegExp. */
    final case class InvalidKeep(message: String) extends ErrorKind:

      override def toString: String = s"invalid keep ($message)"

    /** RuntimeAttacksRefuted is an error that the runtime refutes as many attacks as `maxRefutedAttacks`. */
    case object RuntimeAttacksRefuted extends ErrorKind:

      override def toString: String = "runtime attacks refuted"

    /** Unexpected is an unexpected error. */
    final case class Unexpected(message: String) extends ErrorKind:

      override def toString: String = s"unexpected ($message)"
