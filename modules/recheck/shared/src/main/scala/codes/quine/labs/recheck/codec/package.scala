package codes.quine.labs.recheck
package codec

import scala.concurrent.duration.Duration
import scala.concurrent.duration.FiniteDuration
import scala.concurrent.duration.MILLISECONDS

import io.circe.Decoder
import io.circe.DecodingFailure
import io.circe.Encoder
import io.circe.HCursor
import io.circe.Json
import io.circe.syntax.*

import codes.quine.labs.recheck.diagnostics.AttackComplexity
import codes.quine.labs.recheck.diagnostics.AttackPattern
import codes.quine.labs.recheck.diagnostics.AttackPatternStyle
import codes.quine.labs.recheck.diagnostics.Diagnostics
import codes.quine.labs.recheck.diagnostics.Diagnostics.ErrorKind
import codes.quine.labs.recheck.diagnostics.Hotspot
import codes.quine.labs.recheck.diagnostics.RefutedAttack
import codes.quine.labs.recheck.diagnostics.RuntimeAttack
import codes.quine.labs.recheck.diagnostics.RuntimeAttackResult
import codes.quine.labs.recheck.diagnostics.UpperBound
import codes.quine.labs.recheck.diagnostics.Warning
import codes.quine.labs.recheck.repair.Keep
import codes.quine.labs.recheck.repair.Rx
import codes.quine.labs.resyntax.charset.UString
import codes.quine.labs.resyntax.charset.UTF16Encoding
import codes.quine.labs.resyntax.charset.UnitMode
import codes.quine.labs.resyntax.dialect.Dialect
import codes.quine.labs.resyntax.dialect.PerlSource
import codes.quine.labs.resyntax.dialect.UsageKind

/** Package `codec` provides recheck types `Decoder`/`Encoder` of circe. */
package object codec

/** An `Encoder` for `Diagnostics`. */
given encodeDiagnostics: Encoder[Diagnostics] with
  def apply(d: Diagnostics): Json = d match
    case Diagnostics.Safe(
          source,
          flags,
          dialect,
          unitMode,
          usage,
          complexity,
          refutedAttacks,
          checker,
          upperBound,
          warnings
        ) =>
      Json.obj(
        "source" -> encodeString(source),
        "flags" -> encodeString(flags),
        "dialect" := dialect,
        "unitMode" := unitMode,
        "usage" := usage,
        "status" := "safe",
        "complexity" := complexity.asInstanceOf[AttackComplexity],
        "upperBound" := upperBound,
        "refutedAttacks" := refutedAttacks.map(encodeRefutedAttack(dialect, unitMode)(_)),
        "warnings" := warnings,
        "checker" := checker
      )
    case Diagnostics.Vulnerable(
          source,
          flags,
          dialect,
          unitMode,
          usage,
          complexity,
          attack,
          hotspot,
          runtimeAttack,
          refutedAttacks,
          checker,
          upperBound,
          warnings
        ) =>
      Json.obj(
        "source" -> encodeString(source),
        "flags" -> encodeString(flags),
        "dialect" := dialect,
        "unitMode" := unitMode,
        "usage" := usage,
        "status" := "vulnerable",
        "complexity" := complexity.asInstanceOf[AttackComplexity],
        "attack" -> encodeAttackPattern(dialect, unitMode)(attack),
        "hotspot" := hotspot,
        "runtimeAttack" := runtimeAttack,
        "upperBound" := upperBound,
        "refutedAttacks" := refutedAttacks.map(encodeRefutedAttack(dialect, unitMode)(_)),
        "warnings" := warnings,
        "checker" := checker
      )
    case Diagnostics.Unknown(
          source,
          flags,
          dialect,
          unitMode,
          usage,
          error,
          refutedAttacks,
          checker,
          upperBound,
          warnings
        ) =>
      Json.obj(
        "source" -> encodeString(source),
        "flags" -> encodeString(flags),
        "dialect" := dialect,
        "unitMode" := unitMode,
        "usage" := usage,
        "status" := "unknown",
        "error" := error,
        "upperBound" := upperBound,
        "refutedAttacks" := refutedAttacks.map(encodeRefutedAttack(dialect, unitMode.get)(_)),
        "warnings" := warnings,
        "checker" := checker
      )

/** A `Decoder` for `Diagnostics`, which is the inverse of [[encodeDiagnostics]]. */
given decodeDiagnostics: Decoder[Diagnostics] with
  def apply(c: HCursor): Decoder.Result[Diagnostics] =
    def refutedAttacks(source: String, unitMode: UnitMode): Decoder.Result[Seq[RefutedAttack]] =
      c.get("refutedAttacks")(using Decoder.decodeSeq(using decodeRefutedAttack(source, unitMode)))

    def upperBound(source: String): Decoder.Result[Option[UpperBound]] =
      c.get("upperBound")(using Decoder.decodeOption(using decodeUpperBound(source)))

    c.get[String]("status")
      .flatMap:
        case "safe" =>
          for
            source <- c.get("source")(using decodeString)
            flags <- c.get("flags")(using decodeString)
            dialect <- c.get[Diagnostics.Dialect]("dialect")
            unitMode <- c.get[UnitMode]("unitMode")
            usage <- c.get[UsageKind]("usage")
            complexity <- c.get[AttackComplexity.Safe]("complexity")
            refutedAttacks <- refutedAttacks(source, unitMode)
            checker <- c.get[Diagnostics.Checker]("checker")
            upperBound <- upperBound(source)
            warnings <- c.get[Seq[Warning]]("warnings")
          yield Diagnostics
            .Safe(source, flags, dialect, unitMode, usage, complexity, refutedAttacks, checker, upperBound, warnings)
        case "vulnerable" =>
          for
            source <- c.get("source")(using decodeString)
            flags <- c.get("flags")(using decodeString)
            dialect <- c.get[Diagnostics.Dialect]("dialect")
            unitMode <- c.get[UnitMode]("unitMode")
            usage <- c.get[UsageKind]("usage")
            complexity <- c.get[AttackComplexity.Vulnerable]("complexity")
            attack <- c.get("attack")(using decodeAttackPattern(unitMode))
            hotspot <- c.get("hotspot")(using decodeHotspot(source))
            runtimeAttack <- c.get[Option[RuntimeAttack]]("runtimeAttack")
            refutedAttacks <- refutedAttacks(source, unitMode)
            checker <- c.get[Diagnostics.Checker]("checker")
            upperBound <- upperBound(source)
            warnings <- c.get[Seq[Warning]]("warnings")
          yield Diagnostics.Vulnerable(
            source,
            flags,
            dialect,
            unitMode,
            usage,
            complexity,
            attack,
            hotspot,
            runtimeAttack,
            refutedAttacks,
            checker,
            upperBound,
            warnings
          )
        case "unknown" =>
          for
            source <- c.get("source")(using decodeString)
            flags <- c.get("flags")(using decodeString)
            dialect <- c.get[Diagnostics.Dialect]("dialect")
            unitMode <- c.get[Option[UnitMode]]("unitMode")
            usage <- c.get[Option[UsageKind]]("usage")
            error <- c.get[ErrorKind]("error")
            // There are no refuted attacks without the unit mode.
            refutedAttacks <- unitMode match
              case Some(unitMode) => refutedAttacks(source, unitMode)
              case None           => Right(Seq.empty)
            checker <- c.get[Option[Diagnostics.Checker]]("checker")
            upperBound <- upperBound(source)
            warnings <- c.get[Seq[Warning]]("warnings")
          yield Diagnostics
            .Unknown(source, flags, dialect, unitMode, usage, error, refutedAttacks, checker, upperBound, warnings)
        case status => Left(DecodingFailure(s"Unknown status: $status", c.history))

/** An `Encoder` for `Warning`. */
given encodeWarning: Encoder[Warning] with
  def apply(w: Warning): Json = w match
    case Warning.RuntimeAttackUnsupported(message) =>
      Json.obj("kind" := "runtime-attack-unsupported", "message" := message)
    case Warning.AttackStringTooLong(message) =>
      Json.obj("kind" := "attack-string-too-long", "message" := message)

/** A `Decoder` for `Warning`, which is the inverse of [[encodeWarning]]. */
given decodeWarning: Decoder[Warning] = (c: HCursor) =>
  c.get[String]("kind")
    .flatMap:
      case "runtime-attack-unsupported" => c.get[String]("message").map(Warning.RuntimeAttackUnsupported(_))
      case "attack-string-too-long"     => c.get[String]("message").map(Warning.AttackStringTooLong(_))
      case kind                         => Left(DecodingFailure(s"Unknown warning: $kind", c.history))

/** An `Encoder` for `Diagnostics.Dialect`, an object of the name and the settings. */
given encodeDialect: Encoder[Diagnostics.Dialect] with
  def apply(d: Diagnostics.Dialect): Json =
    import Diagnostics.Dialect.*
    val settings = d match
      case Python(tpe)                             => Seq("type" := tpe.name)
      case PythonRegex(tpe)                        => Seq("type" := tpe.name)
      case Ruby(encoding)                          => Seq("encoding" := encoding.name)
      case Perl(utf8, source)                      => Seq("utf8" := utf8, "source" := source.name)
      case BoostRegex(tpe)                         => Seq("type" := tpe.name)
      case JavaScript | Java | DotNet | PCRE | ICU => Seq.empty
    Json.obj(("name" := d.name) +: settings*)

/** A `Decoder` for `Diagnostics.Dialect`, which is the inverse of [[encodeDialect]]. */
given decodeDiagnosticsDialect: Decoder[Diagnostics.Dialect] = decodeDialect.map(Diagnostics.Dialect.from)

/** An `Encoder` for `UsageKind`. */
given encodeUsageKind: Encoder[UsageKind] with
  def apply(usage: UsageKind): Json = usage.name.asJson

/** A `Decoder` for `UsageKind`, which is the inverse of [[encodeUsageKind]]. */
given decodeUsageKind: Decoder[UsageKind] = Decoder[String].emap: name =>
  UsageKind.values.find(_.name == name).toRight(s"Unknown usage: $name")

/** A `Decoder` for `Dialect`, which is the name of the language, or an object of the name and the settings.
  *
  * An omitted or `null` setting takes the default.
  */
given decodeDialect: Decoder[Dialect] with
  def apply(c: HCursor): Decoder.Result[Dialect] =
    def fail(message: String): Decoder.Result[Dialect] = Left(DecodingFailure(message, c.history))

    def setting[A](dialect: Dialect, key: String, default: A)(of: String => Option[A]): Decoder.Result[A] =
      c.get[Option[String]](key)
        .flatMap:
          case None       => Right(default)
          case Some(name) => of(name).toRight(DecodingFailure(s"Unknown $key of ${dialect.name}: $name", c.history))

    c.value.asString match
      case Some(name) => Dialect.of(name).fold(fail(s"Unknown dialect: $name"))(Right(_))
      case None       =>
        c.get[String]("name")
          .flatMap: name =>
            Dialect.of(name) match
              case None          => fail(s"Unknown dialect: $name")
              case Some(dialect) =>
                val keys = c.keys.toSeq.flatten.filter(_ != "name")
                val allowed = dialect match
                  case _: Dialect.JavaScript | _: Dialect.Java | _: Dialect.DotNet | _: Dialect.PCRE | _: Dialect.ICU =>
                    Seq("usage")
                  case _: Dialect.Python | _: Dialect.PythonRegex | _: Dialect.BoostRegex => Seq("type", "usage")
                  case _: Dialect.Ruby                                                    => Seq("encoding", "usage")
                  case _: Dialect.Perl => Seq("utf8", "source", "usage")
                keys.find(!allowed.contains(_)) match
                  case Some(key) => fail(s"Unknown setting of $name: $key")
                  case None      =>
                    dialect match
                      case javascript: Dialect.JavaScript =>
                        setting(javascript, "usage", javascript.usage)(Dialect.JavaScript.Usage.of)
                          .map(Dialect.JavaScript(_))
                      case java: Dialect.Java =>
                        setting(java, "usage", java.usage)(Dialect.Java.Usage.of).map(Dialect.Java(_))
                      case dotnet: Dialect.DotNet =>
                        setting(dotnet, "usage", dotnet.usage)(Dialect.DotNet.Usage.of).map(Dialect.DotNet(_))
                      case pcre: Dialect.PCRE =>
                        setting(pcre, "usage", pcre.usage)(Dialect.PCRE.Usage.of).map(Dialect.PCRE(_))
                      case python: Dialect.Python =>
                        for
                          tpe <- setting(python, "type", python.`type`)(Dialect.Python.Type.of)
                          usage <- setting(python, "usage", python.usage)(Dialect.Python.Usage.of)
                        yield Dialect.Python(tpe, usage)
                      case python: Dialect.PythonRegex =>
                        for
                          tpe <- setting(python, "type", python.`type`)(Dialect.Python.Type.of)
                          usage <- setting(python, "usage", python.usage)(Dialect.Python.Usage.of)
                        yield Dialect.PythonRegex(tpe, usage)
                      case ruby: Dialect.Ruby =>
                        for
                          encoding <- setting(ruby, "encoding", ruby.encoding)(Dialect.Ruby.Encoding.of)
                          usage <- setting(ruby, "usage", ruby.usage)(Dialect.Ruby.Usage.of)
                        yield Dialect.Ruby(encoding, usage)
                      case icu: Dialect.ICU =>
                        setting(icu, "usage", icu.usage)(Dialect.ICU.Usage.of).map(Dialect.ICU(_))
                      case boost: Dialect.BoostRegex =>
                        for
                          tpe <- setting(boost, "type", boost.`type`)(Dialect.BoostRegex.Type.of)
                          usage <- setting(boost, "usage", boost.usage)(Dialect.BoostRegex.Usage.of)
                        yield Dialect.BoostRegex(tpe, usage)
                      case perl: Dialect.Perl =>
                        for
                          utf8 <- c.get[Option[Boolean]]("utf8")
                          source <- setting(perl, "source", perl.source)(PerlSource.of)
                          usage <- setting(perl, "usage", perl.usage)(Dialect.Perl.Usage.of)
                        yield Dialect.Perl(utf8.getOrElse(perl.utf8), source, usage)

/** An `Encoder` for `UnitMode`. */
given encodeUnitMode: Encoder[UnitMode] with
  def apply(m: UnitMode): Json = m match
    case UnitMode.UTF16          => "utf16".asJson
    case UnitMode.UTF16CodePoint => "utf16-code-point".asJson
    case UnitMode.CodePoint      => "code-point".asJson
    case UnitMode.ScalarValue    => "scalar-value".asJson
    case UnitMode.Byte           => "byte".asJson

/** A `Decoder` for `UnitMode`, which is the inverse of [[encodeUnitMode]]. */
given decodeUnitMode: Decoder[UnitMode] = Decoder[String].emap:
  case "utf16"            => Right(UnitMode.UTF16)
  case "utf16-code-point" => Right(UnitMode.UTF16CodePoint)
  case "code-point"       => Right(UnitMode.CodePoint)
  case "scalar-value"     => Right(UnitMode.ScalarValue)
  case "byte"             => Right(UnitMode.Byte)
  case name               => Left(s"Unknown unit mode: $name")

/** An `Encoder` for `Diagnostics.Checker`. */
given encodeChecker: Encoder[Diagnostics.Checker] with
  def apply(c: Diagnostics.Checker): Json = c match
    case Diagnostics.Checker.Automaton => "automaton".asJson
    case Diagnostics.Checker.Fuzz      => "fuzz".asJson

/** A `Decoder` for `Diagnostics.Checker`, which is the inverse of [[encodeChecker]]. */
given decodeDiagnosticsChecker: Decoder[Diagnostics.Checker] = Decoder[String].emap: name =>
  Diagnostics.Checker.values.find(_.toString == name).toRight(s"Unknown checker: $name")

/** An `Encoder` for `AttackComplexity`. */
given encodeAttackComplexity: Encoder[AttackComplexity] with
  def apply(c: AttackComplexity): Json = c match
    case c @ AttackComplexity.Constant =>
      Json.obj("type" := "constant", "summary" := c.toString, "isFuzz" := false)
    case c @ AttackComplexity.Linear =>
      Json.obj("type" := "linear", "summary" := c.toString, "isFuzz" := false)
    case c: AttackComplexity.Safe =>
      Json.obj("type" := "safe", "summary" := c.toString, "isFuzz" := c.isFuzz)
    case c: AttackComplexity.Polynomial =>
      Json.obj("type" := "polynomial", "degree" := c.degree, "summary" := c.toString, "isFuzz" := c.isFuzz)
    case c: AttackComplexity.Exponential =>
      Json.obj("type" := "exponential", "summary" := c.toString, "isFuzz" := c.isFuzz)

/** A `Decoder` for `AttackComplexity`, which is the inverse of [[encodeAttackComplexity]]. */
given decodeAttackComplexity: Decoder[AttackComplexity] with
  def apply(c: HCursor): Decoder.Result[AttackComplexity] =
    c.get[String]("type")
      .flatMap:
        case "constant"   => Right(AttackComplexity.Constant)
        case "linear"     => Right(AttackComplexity.Linear)
        case "safe"       => c.get[Boolean]("isFuzz").map(AttackComplexity.Safe(_))
        case "polynomial" =>
          for
            degree <- c.get[Int]("degree")
            isFuzz <- c.get[Boolean]("isFuzz")
          yield AttackComplexity.Polynomial(degree, isFuzz)
        case "exponential" => c.get[Boolean]("isFuzz").map(AttackComplexity.Exponential(_))
        case tpe           => Left(DecodingFailure(s"Unknown complexity: $tpe", c.history))

/** A `Decoder` for `AttackComplexity.Safe`. */
given decodeSafeComplexity: Decoder[AttackComplexity.Safe] = decodeAttackComplexity.emap:
  case complexity: AttackComplexity.Safe => Right(complexity)
  case complexity                        => Left(s"Not a safe complexity: $complexity")

/** A `Decoder` for `AttackComplexity.Vulnerable`. */
given decodeVulnerableComplexity: Decoder[AttackComplexity.Vulnerable] = decodeAttackComplexity.emap:
  case complexity: AttackComplexity.Vulnerable => Right(complexity)
  case complexity                              => Left(s"Not a vulnerable complexity: $complexity")

/** Returns an `Encoder` for `AttackPattern` of the unit mode, whose `pattern` is in the style of the dialect. */
def encodeAttackPattern(dialect: Diagnostics.Dialect, unitMode: UnitMode): Encoder[AttackPattern] =
  given Encoder[UString] = encodeUString(unitMode)
  val style = AttackPatternStyle.of(dialect, unitMode)
  (p: AttackPattern) =>
    val pumps = p.pumps.map:
      case (p, s, n) => Json.obj("prefix" := p, "pump" := s, "bias" := n)
    Json.obj(
      "pumps" := Json.arr(pumps*),
      "suffix" := p.suffix,
      "base" := p.n,
      "string" := p.asUString,
      "pattern" := p.toString(style)
    )

/** Returns an `Encoder` for `RefutedAttack` of the unit mode, whose `attack` is in the style of the dialect. */
def encodeRefutedAttack(dialect: Diagnostics.Dialect, unitMode: UnitMode): Encoder[RefutedAttack] =
  given Encoder[AttackPattern] = encodeAttackPattern(dialect, unitMode)
  (r: RefutedAttack) =>
    Json.obj(
      "complexity" := r.complexity.asInstanceOf[AttackComplexity],
      "attack" := r.attack,
      "hotspot" := r.hotspot,
      "runtimeAttack" := r.runtimeAttack
    )

/** Returns a `Decoder` for `RefutedAttack` on the source of the unit mode, which is the inverse of
  * [[encodeRefutedAttack]].
  */
def decodeRefutedAttack(source: String, unitMode: UnitMode): Decoder[RefutedAttack] = (c: HCursor) =>
  for
    complexity <- c.get[AttackComplexity.Vulnerable]("complexity")
    attack <- c.get("attack")(using decodeAttackPattern(unitMode))
    hotspot <- c.get("hotspot")(using decodeHotspot(source))
    runtimeAttack <- c.get[RuntimeAttack]("runtimeAttack")
  yield RefutedAttack(complexity, attack, hotspot, runtimeAttack)

/** An `Encoder` for `UpperBound`. */
given encodeUpperBound: Encoder[UpperBound] with
  def apply(b: UpperBound): Json = Json.obj("complexity" := b.complexity, "hotspot" := b.hotspot)

/** Returns a `Decoder` for `UpperBound` on the source, which is the inverse of [[encodeUpperBound]]. */
def decodeUpperBound(source: String): Decoder[UpperBound] = (c: HCursor) =>
  for
    complexity <- c.get[AttackComplexity]("complexity")
    hotspot <- c.get("hotspot")(using decodeHotspot(source))
  yield UpperBound(complexity, hotspot)

/** An `Encoder` for `Hotspot`. */
given encodeHotspot: Encoder[Hotspot] with
  def apply(h: Hotspot): Json =
    val spots = h.spots.map:
      case Hotspot.Spot(s, e, t) => Json.obj("start" := s, "end" := e, "temperature" := t.toString)
    Json.arr(spots*)

/** Returns a `Decoder` for `Hotspot` on the source, which is the inverse of [[encodeHotspot]].
  *
  * It rejects a spot out of the source, and overlapping spots.
  */
def decodeHotspot(source: String): Decoder[Hotspot] =
  given Decoder[Hotspot.Temperature] = Decoder[String].emap: name =>
    Seq(Hotspot.Hot, Hotspot.Warm, Hotspot.Cold).find(_.toString == name).toRight(s"Unknown temperature: $name")
  val decodeSpot: Decoder[Hotspot.Spot] = (c: HCursor) =>
    for
      start <- c.get[Int]("start")
      end <- c.get[Int]("end")
      temperature <- c.get[Hotspot.Temperature]("temperature")
    yield Hotspot.Spot(start, end, temperature)
  val decodeValidSpot = decodeSpot.emap: spot =>
    val isValid = 0 <= spot.start && spot.start <= spot.end && spot.end <= source.length
    Either.cond(isValid, spot, s"Hotspot out of the source: ${spot.start}-${spot.end}")
  Decoder
    .decodeSeq(using decodeValidSpot)
    .map(Hotspot(_))
    .ensure(h => h.spots.zip(h.spots.drop(1)).forall((s1, s2) => s1.end <= s2.start), "Overlapping hotspots")

/** An `Encoder` for `RuntimeAttack`. */
given encodeRuntimeAttack: Encoder[RuntimeAttack] with
  def apply(r: RuntimeAttack): Json =
    val timeout = r.timeout match
      case d: FiniteDuration => d.toMillis.asJson
      case _                 => Json.Null
    Json.obj(
      "runtime" := r.runtime,
      "timeout" := timeout,
      "result" := r.result,
      "isConfirmed" := r.isConfirmed
    )

/** A `Decoder` for `RuntimeAttack`, which is the inverse of [[encodeRuntimeAttack]]. */
given decodeRuntimeAttack: Decoder[RuntimeAttack] with
  def apply(c: HCursor): Decoder.Result[RuntimeAttack] =
    for
      runtime <- c.get[String]("runtime")
      timeout <- c.get[Duration]("timeout")
      result <- c.get[RuntimeAttackResult]("result")
    yield RuntimeAttack(runtime, timeout, result)

/** An `Encoder` for `RuntimeAttackResult`. */
given encodeRuntimeAttackResult: Encoder[RuntimeAttackResult] with
  def apply(r: RuntimeAttackResult): Json = r match
    case RuntimeAttackResult.Finish(time)         => Json.obj("kind" := "finish", "time" := time.toMillis)
    case RuntimeAttackResult.Timeout              => Json.obj("kind" := "timeout")
    case RuntimeAttackResult.EngineLimit(message) => Json.obj("kind" := "engine-limit", "message" := message)
    case RuntimeAttackResult.EngineError(message) => Json.obj("kind" := "engine-error", "message" := message)

/** A `Decoder` for `RuntimeAttackResult`, which is the inverse of [[encodeRuntimeAttackResult]]. */
given decodeRuntimeAttackResult: Decoder[RuntimeAttackResult] = (c: HCursor) =>
  c.get[String]("kind")
    .flatMap:
      case "finish"       => c.get[Long]("time").map(t => RuntimeAttackResult.Finish(Duration(t, MILLISECONDS)))
      case "timeout"      => Right(RuntimeAttackResult.Timeout)
      case "engine-limit" => c.get[String]("message").map(RuntimeAttackResult.EngineLimit(_))
      case "engine-error" => c.get[String]("message").map(RuntimeAttackResult.EngineError(_))
      case kind           => Left(DecodingFailure(s"Unknown result of a runtime attack: $kind", c.history))

/** An `Encoder` for `Rx`. */
given encodeRx: Encoder[Rx] with
  def apply(rx: Rx): Json = rx match
    case Rx.Safe(source, flags, dialect) =>
      Json.obj(
        "source" -> encodeString(source),
        "flags" -> encodeString(flags),
        "dialect" := dialect,
        "status" := "safe"
      )
    case Rx.Repaired(
          source,
          flags,
          dialect,
          unitMode,
          usage,
          repaired,
          edits,
          complexity,
          comparison,
          isTimeout
        ) =>
      Json.obj(
        "source" -> encodeString(source),
        "flags" -> encodeString(flags),
        "dialect" := dialect,
        "unitMode" := unitMode,
        "usage" := usage,
        "status" := "repaired",
        "repaired" -> encodeString(repaired),
        "edits" := edits,
        "complexity" := complexity,
        "comparison" -> encodeComparison(unitMode)(comparison),
        "isTimeout" := isTimeout
      )
    case Rx.Unknown(source, flags, dialect, error) =>
      Json.obj(
        "source" -> encodeString(source),
        "flags" -> encodeString(flags),
        "dialect" := dialect,
        "status" := "unknown",
        "error" := error
      )

/** A `Decoder` for `Rx`, which is the inverse of [[encodeRx]]. */
given decodeRx: Decoder[Rx] with
  def apply(c: HCursor): Decoder.Result[Rx] =
    c.get[String]("status")
      .flatMap:
        case "safe" =>
          for
            source <- c.get("source")(using decodeString)
            flags <- c.get("flags")(using decodeString)
            dialect <- c.get[Diagnostics.Dialect]("dialect")
          yield Rx.Safe(source, flags, dialect)
        case "repaired" =>
          for
            source <- c.get("source")(using decodeString)
            flags <- c.get("flags")(using decodeString)
            dialect <- c.get[Diagnostics.Dialect]("dialect")
            unitMode <- c.get[UnitMode]("unitMode")
            usage <- c.get[UsageKind]("usage")
            repaired <- c.get("repaired")(using decodeString)
            edits <- c.get("edits")(using decodeEdits(source, repaired))
            complexity <- c.get[AttackComplexity]("complexity")
            comparison <- c.get("comparison")(using decodeComparison(unitMode))
            isTimeout <- c.get[Boolean]("isTimeout")
          yield Rx.Repaired(
            source,
            flags,
            dialect,
            unitMode,
            usage,
            repaired,
            edits,
            complexity,
            comparison,
            isTimeout
          )
        case "unknown" =>
          for
            source <- c.get("source")(using decodeString)
            flags <- c.get("flags")(using decodeString)
            dialect <- c.get[Diagnostics.Dialect]("dialect")
            error <- c.get[Option[ErrorKind]]("error")
          yield Rx.Unknown(source, flags, dialect, error)
        case status => Left(DecodingFailure(s"Unknown status: $status", c.history))

/** An `Encoder` for `Rx.Edit`. */
given encodeEdit: Encoder[Rx.Edit] with
  def apply(edit: Rx.Edit): Json =
    val changes = edit.changes.map:
      case Rx.Change(start, end, text) => Json.obj("start" := start, "end" := end, "text" -> encodeString(text))
    Json.obj("changes" := changes)

/** Returns a `Decoder` for the edits that make the repaired source from the original one in turn, which is the inverse
  * of [[encodeEdit]] for each of them.
  *
  * It rejects a change out of the source before its edit, changes not in the order, and edits that make another source.
  */
def decodeEdits(source: String, repaired: String): Decoder[Seq[Rx.Edit]] =
  given Decoder[Rx.Change] = (c: HCursor) =>
    for
      start <- c.get[Int]("start")
      end <- c.get[Int]("end")
      text <- c.get("text")(using decodeString)
    yield Rx.Change(start, end, text)
  given Decoder[Rx.Edit] = (c: HCursor) => c.get[Seq[Rx.Change]]("changes").map(Rx.Edit(_))

  def applied(source: String, edit: Rx.Edit): Either[String, String] =
    val positions = 0 +: edit.changes.flatMap(change => Seq(change.start, change.end)) :+ source.length
    val isValid = positions.zip(positions.drop(1)).forall(_ <= _)
    Either.cond(isValid, edit(source), "Changes out of the source or not in the order")

  Decoder[Seq[Rx.Edit]].emap: edits =>
    edits
      .foldLeft[Either[String, String]](Right(source))((s, edit) => s.flatMap(applied(_, edit)))
      .flatMap(s => Either.cond(s == repaired, edits, "Edits that do not make the repaired source"))

/** Returns an `Encoder` for `Rx.Comparison` of the unit mode, where a match is the pairs of the begin and the end of
  * the kept captures, or `null` for an unset one, or `null` for no match.
  */
def encodeComparison(unitMode: UnitMode): Encoder[Rx.Comparison] =
  given Encoder[UString] = encodeUString(unitMode)
  given Encoder[(Int, Int)] = (span: (Int, Int)) => Seq(span._1, span._2).asJson
  (c: Rx.Comparison) =>
    val (kind, fields) = c.kind match
      case Rx.ComparisonKind.Same                                                    => ("same", Seq.empty)
      case Rx.ComparisonKind.Different(Rx.Counterexample(input, original, repaired)) =>
        ("different", Seq("input" := input, "original" := original, "repaired" := repaired))
      case Rx.ComparisonKind.Unknown => ("unknown", Seq.empty)
    Json.obj(Seq("kind" := kind, "requested" := c.requested, "kept" := c.kept) ++ fields*)

/** Returns a `Decoder` for `Rx.Comparison` of the unit mode, which is the inverse of [[encodeComparison]].
  *
  * It rejects a capture out of the input, and a match whose captures are not as many as the kept ones.
  */
def decodeComparison(unitMode: UnitMode): Decoder[Rx.Comparison] = (c: HCursor) =>
  def decodeMatch(input: UString, keptSize: Int): Decoder[Option[Seq[Option[(Int, Int)]]]] =
    given Decoder[(Int, Int)] = Decoder
      .decodeTuple2[Int, Int]
      .emap: (start, end) =>
        val isValid = 0 <= start && start <= end && end <= input.length
        Either.cond(isValid, (start, end), s"Capture out of the input: $start-$end")
    Decoder[Option[Seq[Option[(Int, Int)]]]].emap: captures =>
      val size = captures.fold(keptSize)(_.size)
      Either.cond(size == keptSize, captures, s"Captures other than the kept ones: $size for $keptSize")

  def decodeKind(keptSize: Int): Decoder.Result[Rx.ComparisonKind] =
    c.get[String]("kind")
      .flatMap:
        case "same"      => Right(Rx.ComparisonKind.Same)
        case "different" =>
          for
            input <- c.get("input")(using decodeUString(unitMode))
            original <- c.get("original")(using decodeMatch(input, keptSize))
            repaired <- c.get("repaired")(using decodeMatch(input, keptSize))
          yield Rx.ComparisonKind.Different(Rx.Counterexample(input, original, repaired))
        case "unknown" => Right(Rx.ComparisonKind.Unknown)
        case kind      => Left(DecodingFailure(s"Unknown comparison: $kind", c.history))

  for
    requested <- c.get[Seq[Int]]("requested")
    kept <- c.get[Seq[Int]]("kept")
    kind <- decodeKind(kept.size)
  yield Rx.Comparison(kind, requested, kept)

/** A `Decoder` for `Keep`, which reads `"all"`, `"named"`, `"match-range"`, `"match"`, or an array of capture numbers
  * and names.
  */
given decodeKeep: Decoder[Keep] = (c: HCursor) =>
  c.value.asString match
    case Some(s) => Keep.fromName(s).toRight(DecodingFailure(s"Unknown keep: $s", c.history))
    case None    =>
      c.value.asArray match
        case Some(refs) =>
          // A number other than `Int` refers to no capture, as an unknown name does.
          val decoded = refs.map(j => j.asNumber.map(n => n.toInt.getOrElse(n.toString)).orElse(j.asString))
          if decoded.forall(_.isDefined) then Right(Keep.Captures(decoded.flatten))
          else Left(DecodingFailure("Keep must be capture numbers and names", c.history))
        case None => Left(DecodingFailure("Keep must be a string or an array", c.history))

/** An `Encoder` for `ErrorKind`. */
given encodeErrorKind: Encoder[ErrorKind] with
  def apply(e: ErrorKind): Json = e match
    case ErrorKind.Timeout =>
      Json.obj("kind" := "timeout")
    case ErrorKind.Cancel =>
      Json.obj("kind" := "cancel")
    case ErrorKind.Unsupported(message) =>
      Json.obj("kind" := "unsupported", "message" -> encodeString(message))
    case ErrorKind.InvalidRegExp(message) =>
      Json.obj("kind" := "invalid", "message" -> encodeString(message))
    case ErrorKind.InvalidKeep(message) =>
      Json.obj("kind" := "invalid-keep", "message" -> encodeString(message))
    case ErrorKind.RuntimeAttacksRefuted =>
      Json.obj("kind" := "runtime-attacks-refuted")
    case ErrorKind.Unexpected(message) =>
      Json.obj("kind" := "unexpected", "message" -> encodeString(message))

/** A `Decoder` for `ErrorKind`, which is the inverse of [[encodeErrorKind]]. */
given decodeErrorKind: Decoder[ErrorKind] = (c: HCursor) =>
  def message: Decoder.Result[String] = c.get("message")(using decodeString)

  c.get[String]("kind")
    .flatMap:
      case "timeout"                 => Right(ErrorKind.Timeout)
      case "cancel"                  => Right(ErrorKind.Cancel)
      case "unsupported"             => message.map(ErrorKind.Unsupported(_))
      case "invalid"                 => message.map(ErrorKind.InvalidRegExp(_))
      case "invalid-keep"            => message.map(ErrorKind.InvalidKeep(_))
      case "runtime-attacks-refuted" => Right(ErrorKind.RuntimeAttacksRefuted)
      case "unexpected"              => message.map(ErrorKind.Unexpected(_))
      case kind                      => Left(DecodingFailure(s"Unknown error: $kind", c.history))

/** An `Encoder` for `String`, which gives the array of the UTF-16 code units when they have a lone surrogate. */
val encodeString: Encoder[String] = encodeUString(UnitMode.UTF16).contramap(UnitMode.UTF16.decode)

/** Returns an `Encoder` for `UString` of the unit mode, which gives the string of the mode, or the array of the units
  * when they have a surrogate code point in the code point modes, a lone surrogate in `UTF16` mode, or a byte above
  * `0x7F` in `Byte` mode.
  */
def encodeUString(unitMode: UnitMode): Encoder[UString] = (s: UString) =>
  val isArray = unitMode match
    // In UTF-16, a surrogate code point is a lone surrogate, or reads back as a part of another code point.
    case UnitMode.UTF16CodePoint | UnitMode.CodePoint | UnitMode.ScalarValue =>
      s.iterator.exists(UTF16Encoding.isSurrogate)
    // UTF-8 cannot write a lone surrogate.
    case UnitMode.UTF16 => hasLoneSurrogate(s)
    // A character above `0x7F` does not read as the same byte in every language.
    case UnitMode.Byte => s.iterator.exists(_ > 0x7f)
  if isArray then s.iterator.toSeq.asJson else unitMode.encode(s).asJson

/** Returns a `Decoder` for `UString` of the unit mode, which reads a string or an array of units.
  *
  * It rejects a high surrogate followed by a low surrogate in `UTF16CodePoint` mode, where they are one code point.
  */
def decodeUString(unitMode: UnitMode): Decoder[UString] =
  val fromString = Decoder[String].emap: s =>
    try Right(unitMode.decode(s))
    catch case ex: IllegalArgumentException => Left(ex.getMessage)
  val fromUnits = Decoder[Seq[Int]].emap: us =>
    us.find(!unitMode.contains(_)) match
      case Some(u) => Left(f"Invalid unit in $unitMode mode: $u%X")
      case None if unitMode == UnitMode.UTF16CodePoint && hasSurrogatePair(us) =>
        Left(s"Invalid units in $unitMode mode: a high surrogate followed by a low surrogate")
      case None => Right(UString.from(us))
  (c: HCursor) => if c.value.isArray then fromUnits(c) else fromString(c)

/** A `Decoder` for `String`, which reads a string or an array of UTF-16 code units. */
val decodeString: Decoder[String] = decodeUString(UnitMode.UTF16).map(UnitMode.UTF16.encode)

/** Tests whether the units have a high surrogate followed by a low surrogate. */
private def hasSurrogatePair(us: Seq[Int]): Boolean =
  us.zip(us.drop(1)).exists((u1, u2) => UTF16Encoding.isHighSurrogate(u1) && UTF16Encoding.isLowSurrogate(u2))

/** Tests whether the UTF-16 code units have a surrogate that is not a part of a surrogate pair. */
private def hasLoneSurrogate(s: UString): Boolean =
  var i = 0
  while i < s.length do
    if UTF16Encoding.isHighSurrogate(s(i)) && i + 1 < s.length && UTF16Encoding.isLowSurrogate(s(i + 1)) then i += 2
    else if UTF16Encoding.isSurrogate(s(i)) then return true
    else i += 1
  false

/** Returns a `Decoder` for `AttackPattern` of the unit mode.
  *
  * It reads the fields of [[encodeAttackPattern]] except `string` and `pattern`, which are derived from the others. It
  * fails on an attack pattern that is not one of the mode for some repeat count (see
  * `AttackPattern.admitsAnyRepeatCount`).
  */
def decodeAttackPattern(unitMode: UnitMode): Decoder[AttackPattern] =
  given Decoder[UString] = decodeUString(unitMode)
  given Decoder[(UString, UString, Int)] = (c: HCursor) =>
    for
      prefix <- c.get[UString]("prefix")
      pump <- c.get[UString]("pump")
      bias <- c.get[Int]("bias")
    yield (prefix, pump, bias)
  (c: HCursor) =>
    for
      pumps <- c.get[Seq[(UString, UString, Int)]]("pumps")
      suffix <- c.get[UString]("suffix")
      n <- c.get[Int]("base")
      attack = AttackPattern(pumps, suffix, n)
      _ <- Either.cond(
        attack.admitsAnyRepeatCount(unitMode),
        (),
        DecodingFailure(
          s"Invalid attack pattern in $unitMode mode: a high surrogate followed by a low surrogate",
          c.history
        )
      )
    yield attack

/** A `Decoder` for `Duration`. */
given decodeDuration: Decoder[Duration] = (c: HCursor) =>
  if c.value.isNull then Right(Duration.Inf)
  else
    Decoder[Int].tryDecode(c).map(t => Duration(t, MILLISECONDS)).orElse(Left(DecodingFailure("Duration", c.history)))
