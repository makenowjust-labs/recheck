package codes.quine.labs.recheck
package fuzz

import scala.concurrent.duration.*
import scala.language.implicitConversions

import codes.quine.labs.recheck.fuzz.DynamicSeeder.*
import codes.quine.labs.recheck.parameters.Parameters
import codes.quine.labs.resyntax.charset.UnitMode

class DynamicSeederSuite extends munit.FunSuite with FuzzHelper:

  test("DynamicSeeder.seed"):
    def seed(source: String, flags: String): Seq[String] =
      val seeds = DynamicSeeder.seed(
        runnerOf(parse(source, flags)),
        limit = Parameters.DefaultDynamicSeedingLimit,
        timeout = Duration.Inf,
        alphabetRepresentative = Parameters.DefaultAlphabetRepresentative,
        maxInitialGenerationSize = Parameters.DefaultMaxInitialGenerationSize
      )
      seeds.map(_.toString)

    // The seeds are in the order of their runs.
    assertEquals(seed("^(a|b)$", ""), Seq("''", "'a'", "'b'"))
    assertEquals(seed("^(a|b)$", "i"), Seq("''", "'A'", "'B'"))
    assertEquals(seed("^(A|B)$", "iu"), Seq("''", "'A'", "'B'"))
    assertEquals(seed("^[ab]$", ""), Seq("''", "'a'"))
    assertEquals(seed("^[^ab]$", ""), Seq("''", "'あ'"))
    assertEquals(seed("^(a)\\1$", ""), Seq("''", "'a'", "'aa'"))
    // The string comes before the one with the repeated part of its loops.
    assertEquals(seed("^a*$", ""), Seq("''", "'a'", "'a'", "'あ'"))
    // A counted repetition of a read has no loop, so it makes no repeated part.
    assertEquals(seed("^a{2}$", ""), Seq("''", "'a'", "'aa'"))
    assertEquals(seed("^(a?){50}a{50}$", ""), Seq("''", "'a'", "'a'", "'aa'", "'a'.repeat(2)"))
    // A high surrogate followed by a low surrogate is one code point with `u`, so the patch inserting it is discarded.
    assertEquals(seed("^[\\uD800-\\uDBFF][\\uDC00-\\uDFFF]$", "u"), Seq("''", "'\\uD800'"))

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
