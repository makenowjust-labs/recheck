package codes.quine.labs.recheck.fuzz

import codes.quine.labs.recheck.ReDoS
import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.parameters.AccelerationMode
import codes.quine.labs.recheck.parameters.AlphabetRepresentative
import codes.quine.labs.recheck.vm.Interpreter.Acceleration
import codes.quine.labs.resyntax.charset.UChar
import codes.quine.labs.resyntax.dialect.Dialect

class FuzzProgramSuite extends munit.FunSuite:

  /** A default context. */
  given ctx: Context = Context()

  def from(source: String, flags: String, dialect: Dialect = Dialect.JavaScript()): FuzzProgram =
    FuzzProgram.from(ReDoS.parse(source, flags, dialect).ir)

  test("FuzzProgram#accelerationOf"):
    val fuzz1 = from("foo", "")
    val fuzz2 = from("(foo)\\1", "")
    assertEquals(fuzz1.accelerationOf(AccelerationMode.Auto), Acceleration.On)
    assertEquals(fuzz2.accelerationOf(AccelerationMode.Auto), Acceleration.Delayed)
    assertEquals(fuzz1.accelerationOf(AccelerationMode.On), Acceleration.On)
    assertEquals(fuzz2.accelerationOf(AccelerationMode.On), Acceleration.On)
    assertEquals(fuzz1.accelerationOf(AccelerationMode.Off), Acceleration.Off)
    assertEquals(fuzz2.accelerationOf(AccelerationMode.Off), Acceleration.Off)
    // The verbs and the non-atomic look-arounds do not allow memoization.
    for source <- Seq("a(*PRUNE)b", "(a)(*PRUNE)\\1", "(*napla:a)a"); mode <- AccelerationMode.values do
      assertEquals(from(source, "", Dialect.PCRE()).accelerationOf(mode), Acceleration.Off, s"$source in $mode")

  test("FuzzProgram#charsOf"):
    val chars = from("^[ab]*c$", "").charsOf(AlphabetRepresentative.Smallest)
    assertEquals(Seq[UChar]('a', 'b', 'c').filter(chars.contains), Seq[UChar]('a', 'c'))
    assertEquals(chars.distinct, chars)

  test("FuzzProgram#accelerationOnAttackOf"):
    val fuzz = from("(foo)\\1", "")
    // A back-reference does not delay it.
    assertEquals(fuzz.accelerationOnAttackOf(AccelerationMode.Auto), Acceleration.On)
    assertEquals(fuzz.accelerationOnAttackOf(AccelerationMode.On), Acceleration.On)
    assertEquals(fuzz.accelerationOnAttackOf(AccelerationMode.Off), Acceleration.Off)
    for source <- Seq("a(*PRUNE)b", "(*napla:a)a"); mode <- AccelerationMode.values do
      assertEquals(from(source, "", Dialect.PCRE()).accelerationOnAttackOf(mode), Acceleration.Off, s"$source in $mode")
