package codes.quine.labs.resyntax.ast

class BackslashKindSuite extends munit.FunSuite:

  test("BackslashKind.ControlBytes#value"):
    assertEquals(BackslashKind.ControlBytes(0xe9, Vector(0xe3, 0xa9)).value, 0xe3)
