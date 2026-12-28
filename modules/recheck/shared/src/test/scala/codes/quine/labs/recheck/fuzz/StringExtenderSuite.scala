package codes.quine.labs.recheck
package fuzz

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.fuzz.FString.FChar
import codes.quine.labs.recheck.fuzz.FString.Wrap

class StringExtenderSuite extends munit.FunSuite:

  given ctx: Context = Context()

  def charsOf(str: String): IndexedSeq[FChar] = str.map(c => Wrap(c.toInt))

  /** Returns an extender with `a`, `b` and `!`, whose limit is the steps of `(?:a|a){3}b{4}` on `aaabbbb`. */
  def extenderOf(maxIteration: Int = 10)(stepsOf: String => Long): StringExtender =
    val chars = charsOf("ab!")
    val names = chars.zip("ab!").toMap
    new StringExtender(chars, seq => stepsOf(seq.map(names).mkString), limit = 40, maxIteration = maxIteration)

  /** Returns the steps growing twice on each `a` up to 3 times, and by the same steps on each `b` up to 4 times. */
  def stepsOf(str: String): Long =
    val (as, rest) = str.span(_ == 'a')
    (1L << as.length.min(3)) * (1 + rest.takeWhile(_ == 'b').length.min(4))

  test("StringExtender#extend"):
    val extender = extenderOf()(stepsOf)
    assertEquals(extender.extend(charsOf("aaaaa!")), Some(charsOf("aaabbbb")))
    // It starts from a reduced string once.
    assertEquals(extender.extend(charsOf("aaa!!")), None)
    // The steps do not reach the limit.
    assertEquals(extenderOf()(str => stepsOf(str).min(39)).extend(charsOf("aaaaa!")), None)
    assertEquals(extenderOf(maxIteration = 0)(stepsOf).extend(charsOf("aaaaa!")), None)

  test("StringExtender#extend: the match succeeds without the last character"):
    val extender = extenderOf(): str =>
      if str.count(_ == 'b') % 2 == 1 && !str.endsWith("!") then 1 else stepsOf(str)
    assertEquals(extender.extend(charsOf("aaaaa!")), Some(charsOf("aaabbbb!")))
