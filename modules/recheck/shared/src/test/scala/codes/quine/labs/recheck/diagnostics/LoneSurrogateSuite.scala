package codes.quine.labs.recheck
package diagnostics

class LoneSurrogateSuite extends munit.FunSuite:

  test("LoneSurrogate.escape: surrogate pair"):
    assertEquals(LoneSurrogate.escape("^😀*$"), "^😀*$")

  test("LoneSurrogate.escape: lone surrogates"):
    assertEquals(LoneSurrogate.escape("\ude00\ud83d-\ud83d"), "\\uDE00\\uD83D-\\uD83D")

  test("LoneSurrogate.escape: after a backslash"):
    assertEquals(LoneSurrogate.escape("\\\ud83d"), "\\uD83D")
    assertEquals(LoneSurrogate.escape("\\\\\ud83d"), "\\\\\\uD83D")
