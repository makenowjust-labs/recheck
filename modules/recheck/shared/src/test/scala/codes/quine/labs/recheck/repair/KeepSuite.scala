package codes.quine.labs.recheck
package repair

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.exception.InvalidKeepException
import codes.quine.labs.resyntax.dialect.Dialect

class KeepSuite extends munit.FunSuite:

  given ctx: Context = Context()

  test("Keep.fromName"):
    assertEquals(
      Seq("all", "named", "match-range", "match", "1").map(Keep.fromName),
      Seq(Some(Keep.All), Some(Keep.Named), Some(Keep.MatchRange), Some(Keep.Match), None)
    )

  test("Keep#captureIndices"):
    val ir = ReDoS.parse("(a)(?<x>b)(c)\\3", "", Dialect.JavaScript()).ir
    // The back-reference refers to the third capture, so every keep has it.
    assertEquals(Keep.All.captureIndices(ir), Seq(0, 1, 2, 3))
    assertEquals(Keep.Named.captureIndices(ir), Seq(0, 2, 3))
    assertEquals(Keep.MatchRange.captureIndices(ir), Seq(0, 3))
    assertEquals(Keep.Captures(Seq(1, "x")).captureIndices(ir), Seq(0, 1, 2, 3))
    assertEquals(Keep.Match.captureIndices(ir), Seq(3))
    assertEquals(Keep.Match.captureIndices(ReDoS.parse("(a)?(?(1)b|c)", "", Dialect.PCRE()).ir), Seq(1))
    // The IR has an atomic group in the place of the reference.
    assertEquals(Keep.Match.captureIndices(ReDoS.parse("(a)(?=(b))\\2", "", Dialect.PCRE()).ir), Seq(2))
    interceptMessage[InvalidKeepException]("no capture of 4")(Keep.Captures(Seq(4)).captureIndices(ir))
    interceptMessage[InvalidKeepException]("no capture of -1")(Keep.Captures(Seq(-1)).captureIndices(ir))
    interceptMessage[InvalidKeepException]("no capture of y")(Keep.Captures(Seq("y")).captureIndices(ir))
    // The numbers of .NET may not be in a row.
    val sparse = ReDoS.parse("(?<5>a)", "", Dialect.DotNet()).ir
    assertEquals(Keep.Captures(Seq(0, 5)).captureIndices(sparse), Seq(0, 5))
    interceptMessage[InvalidKeepException]("no capture of 2")(Keep.Captures(Seq(2)).captureIndices(sparse))
    // PCRE never runs the groups of `DEFINE` here, which have the numbers and the names.
    val defined = ReDoS.parse("(?(DEFINE)(a)(?<x>b))(c)", "", Dialect.PCRE()).ir
    assertEquals(Keep.All.captureIndices(defined), Seq(0, 1, 2, 3))
    assertEquals(Keep.Named.captureIndices(defined), Seq(0, 2))
    assertEquals(Keep.Captures(Seq(1, "x")).captureIndices(defined), Seq(0, 1, 2))
