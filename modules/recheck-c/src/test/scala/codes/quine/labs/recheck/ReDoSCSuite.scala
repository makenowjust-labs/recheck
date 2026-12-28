package codes.quine.labs.recheck

import scala.scalanative.unsafe.*

import io.circe.HCursor
import io.circe.parser.parse

class ReDoSCSuite extends munit.FunSuite:

  def check(request: String, token: Long = 0): HCursor =
    val response = Zone(ReDoSC.check(toCString(request), token))
    try parse(fromCString(response)).fold(throw _, _.hcursor)
    finally ReDoSC.free(response)

  test("ReDoSC.version"):
    assertEquals(fromCString(ReDoSC.version()), Version.value)

  test("ReDoSC.check"):
    val vulnerable =
      check("""{"source": "^(a|a)*$", "flags": "", "params": {"logger": null}}""").downField("result")
    assertEquals(vulnerable.get[String]("status"), Right("vulnerable"))
    assertEquals(vulnerable.downField("complexity").get[String]("type"), Right("exponential"))
    val safe = check("""{"source": "^あ$", "flags": "", "params": {}}""").downField("result")
    assertEquals(safe.get[String]("status"), Right("safe"))
    assertEquals(safe.get[String]("source"), Right("^あ$"))

  test("ReDoSC.check: a lone surrogate"):
    for source <- Seq("\"\\ud800\"", "[55296]") do
      val result = check(s"""{"source": $source, "flags": "", "params": {}}""").downField("result")
      assertEquals(result.get[Seq[Int]]("source"), Right(Seq(0xd800)))

  test("ReDoSC.check: an invalid request"):
    for request <- Seq("", "{", "{}", """{"source": "a", "flags": "", "params": {"checker": "foo"}}""") do
      assert(clue(check(request).downField("error").get[String]("message")).isRight)

  test("ReDoSC.check: a token"):
    val request = """{"source": "^(a|a)*$", "flags": "", "params": {}}"""

    def errorKind(token: Long): Option[String] =
      check(request, token).downField("result").downField("error").get[String]("kind").toOption

    val token = ReDoSC.newToken()
    assertEquals(errorKind(token), None)
    ReDoSC.cancelToken(token)
    assertEquals(errorKind(token), Some("cancel"))
    assertEquals(errorKind(ReDoSC.newToken()), None)
    ReDoSC.freeToken(token)
    ReDoSC.cancelToken(token)
    assert(check(request, token).downField("error").succeeded)
