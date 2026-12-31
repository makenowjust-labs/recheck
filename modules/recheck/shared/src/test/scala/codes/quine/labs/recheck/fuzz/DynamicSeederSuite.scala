package codes.quine.labs.recheck
package fuzz

import scala.concurrent.duration.*
import scala.language.implicitConversions
import scala.util.Try

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.fuzz.DynamicSeeder.*
import codes.quine.labs.recheck.parameters.Parameters
import codes.quine.labs.resyntax.charset.UnitMode
import codes.quine.labs.resyntax.dialect.Dialect

class DynamicSeederSuite extends munit.FunSuite:

  /** A default context. */
  given ctx: Context = Context()

  test("DynamicSeeder.seed"):
    def seed(source: String, flags: String): Set[String] =
      val result = for
        ir <- Try(ReDoS.parse(source, flags, Dialect.JavaScript()).ir)
        fuzz = FuzzProgram.from(ir)
      yield DynamicSeeder.seed(
        fuzz,
        limit = Parameters.DefaultDynamicSeedingLimit,
        timeout = Duration.Inf,
        accelerationHitRatio = Parameters.DefaultAccelerationHitRatio,
        accelerationMode = Parameters.DefaultAccelerationMode,
        alphabetRepresentative = Parameters.DefaultAlphabetRepresentative,
        maxInitialGenerationSize = Parameters.DefaultMaxInitialGenerationSize
      )
      result.get.map(_.toString)

    assertEquals(seed("^(a|b)$", ""), Set("''", "'a'", "'b'"))
    assertEquals(seed("^(a|b)$", "i"), Set("''", "'A'", "'B'"))
    assertEquals(seed("^(A|B)$", "iu"), Set("''", "'A'", "'B'"))
    assertEquals(seed("^[ab]$", ""), Set("''", "'a'"))
    assertEquals(seed("^[^ab]$", ""), Set("''", "'あ'"))
    assertEquals(seed("^(a)\\1$", ""), Set("''", "'a'", "'aa'"))
    assertEquals(seed("^a*$", ""), Set("''", "'あ'", "'a'"))
    // A counted repetition of a read has no loop, so it makes no repeated part.
    assertEquals(seed("^a{2}$", ""), Set("''", "'a'", "'aa'"))
    assertEquals(seed("^(a?){50}a{50}$", ""), Set("''", "'a'", "'aa'", "'a'.repeat(2)"))
    // A high surrogate followed by a low surrogate is one code point with `u`, so the patch inserting it is discarded.
    assertEquals(seed("^[\\uD800-\\uDBFF][\\uDC00-\\uDFFF]$", "u"), Set("''", "'\\uD800'"))

  test("DynamicSeeder.Patch.InsertChar#apply"):
    assertEquals(
      Patch.InsertChar(1, Set('x'.toInt)).apply(UnitMode.UTF16.decode("012")),
      Seq(UnitMode.UTF16.decode("0x12"), UnitMode.UTF16.decode("0x2"))
    )

  test("DynamicSeeder.Patch.InsertString#apply"):
    assertEquals(
      Patch.InsertString(1, UnitMode.UTF16.decode("xyz")).apply(UnitMode.UTF16.decode("012")),
      Seq(UnitMode.UTF16.decode("0xyz12"))
    )
