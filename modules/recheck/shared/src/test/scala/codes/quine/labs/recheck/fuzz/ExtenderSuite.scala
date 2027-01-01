package codes.quine.labs.recheck
package fuzz

import scala.concurrent.duration.Duration

import codes.quine.labs.recheck.fuzz.Measurer.Measurement
import codes.quine.labs.recheck.parameters.AccelerationMode
import codes.quine.labs.recheck.parameters.Parameters

class ExtenderSuite extends munit.FunSuite with FuzzHelper:

  /** Builds an extender of the pattern with the default parameters, except the given ones. */
  def extenderOf(
      source: String,
      accelerationMode: AccelerationMode = Parameters.DefaultAccelerationMode,
      maxAttackStringSize: Int = Parameters.DefaultMaxAttackStringSize,
      maxBoostRounds: Int = Parameters.DefaultMaxBoostRounds,
      maxExtensionVMIteration: Int = Parameters.DefaultMaxExtensionVMIteration,
      maxRuntimeAttackStringSize: Int = Parameters.DefaultMaxRuntimeAttackStringSize
  ): Extender =
    import Parameters.*
    val ir = parse(source)
    new Extender(
      ir,
      runnerOf(ir, accelerationMode),
      alphabetRepresentative = DefaultAlphabetRepresentative,
      attackTimeout = Duration.Inf,
      exponentialAttackLimit = DefaultExponentialAttackLimit,
      maxAttackStringSize = maxAttackStringSize,
      maxBoostRounds = maxBoostRounds,
      maxExtensionVMIteration = maxExtensionVMIteration,
      maxGeneStringSize = DefaultMaxGeneStringSize,
      maxRuntimeAttackStringSize = maxRuntimeAttackStringSize
    )

  /** The candidate of the character, whose run stopped on the repetition of 11 times. */
  def candidateOf(c: Char): Candidate = Candidate(repeatOf(c, 1), Measurement(Growth.Exponential, 1, 10, true))

  /** Extends the candidate of `a` by the extender, and returns the characters of the string. */
  def extend(extender: Extender): Option[String] =
    extender.extend(candidateOf('a')).map(_.str.toUString.iterator.map(_.toChar).mkString)

  test("Extender#extend"):
    // The steps are `2^22 - 2` on `a`, and `2^21` on each `b`.
    assertEquals(extend(extenderOf("^(?:a|a){21}b{25}$")), Some("a" * 21 + "b" * 22))
    assertEquals(extend(extenderOf("^(?:a|a){21}(?:bc){12}$")), Some("a" * 21 + "bc" * 11))
    assertEquals(extend(extenderOf("^(?:a|a){21}(?=b{25}$)")), Some("a" * 21 + "b" * 22))
    // The steps cannot reach the limit.
    assertEquals(extend(extenderOf("^(?:a|a){20}b{20}$")), None)
    assertEquals(extend(extenderOf("^(?:a|a){21}b{25}$", maxBoostRounds = 0)), None)
    assertEquals(extend(extenderOf("^(?:a|a){21}b{25}$", accelerationMode = AccelerationMode.Off)), None)

  test("Extender#extend: the size of the string"):
    val source = "^(?:a|a){21}b{25}$"
    assertEquals(extend(extenderOf(source, maxAttackStringSize = 43)), Some("a" * 21 + "b" * 22))
    assertEquals(extend(extenderOf(source, maxAttackStringSize = 42)), None)
    assertEquals(extend(extenderOf(source, maxRuntimeAttackStringSize = 43)), Some("a" * 21 + "b" * 22))
    assertEquals(extend(extenderOf(source, maxRuntimeAttackStringSize = 42)), None)

  test("Extender#extend: the runs take too many iterations"):
    val source = "^(?:(?:a|a){21}b{25}|(?:c|c){21}d{25})$"
    assertEquals(extend(extenderOf(source, maxExtensionVMIteration = 1000)), None)
    // The iterations are of each extension, so the one of `c` needs as many as the one of `a`.
    def extendBoth(maxExtensionVMIteration: Int): Seq[Boolean] =
      val extender = extenderOf(source, maxExtensionVMIteration = maxExtensionVMIteration)
      Seq('a', 'c').map(c => extender.extend(candidateOf(c)).nonEmpty)
    val least = Iterator.from(1).map(_ * 10000).find(extendBoth(_).head).get
    assertEquals(extendBoth(least + least / 10), Seq(true, true))

  test("Extender#extend: a string is extended once"):
    val extender = extenderOf("^(?:a|a){21}b{25}$")
    val extended = extender.extend(candidateOf('a')).get
    assertEquals(extended.measurement, Measurement.ofConstant(1))
    assertEquals(extender.extend(candidateOf('a')), None)
    // The same string without a repetition is reduced to the same one.
    val constant = Candidate(FString(repeatOf('a', 11).toUString), Measurement.ofConstant(1))
    assertEquals(extender.extend(constant), None)

  test("Extender#extend: a string growing polynomially is not extended"):
    val quadratic = Measurement(Growth.Polynomial(1, 1, Vector(1, 3, 2)), 1, 10, false)
    assertEquals(extenderOf("^(?:a|a){21}b{25}$").extend(Candidate(repeatOf('a', 1), quadratic)), None)

  test("Extender#extend: the match succeeds without the last character"):
    // The match succeeds on an odd number of `b`, unless another character follows.
    assertEquals(extend(extenderOf("^(?:a|a){21}b(?:bb){0,15}$")), Some("a" * 21 + "b" * 22 + "!"))
