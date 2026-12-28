package codes.quine.labs.resyntax.dialect

class UsageKindSuite extends munit.FunSuite:

  test("UsageKind#name"):
    assertEquals(
      UsageKind.values.toSeq.map(_.name),
      Seq("match", "prefix-match", "full-match", "match-loop", "contiguous-match-loop")
    )
