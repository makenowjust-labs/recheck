package codes.quine.labs.recheck.cli

class PlatformSuite extends munit.FunSuite:
  test("Platform.arguments"):
    assertEquals(Platform.arguments(Array("--json", "/あ/")).toSeq, Seq("--json", "/あ/"))
