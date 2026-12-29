package codes.quine.labs.recheck
package diagnostics

class LoneSurrogatesSuite extends munit.FunSuite:

  test("LoneSurrogates.escape: surrogate pair"):
    assertEquals(LoneSurrogates.escape("^😀*$"), "^😀*$")

  test("LoneSurrogates.escape: lone surrogates"):
    assertEquals(LoneSurrogates.escape("\ude00\ud83d-\ud83d"), "\\uDE00\\uD83D-\\uD83D")

  test("LoneSurrogates.escape: after a backslash"):
    assertEquals(LoneSurrogates.escape("\\\ud83d"), "\\uD83D")
    assertEquals(LoneSurrogates.escape("\\\\\ud83d"), "\\\\\\uD83D")
