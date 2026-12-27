package codes.quine.labs.recheck

import scala.scalanative.unsafe.*

import io.circe.Json
import io.circe.parser.parse

class ReDoSCSuite extends munit.FunSuite:

  def check(request: String): Json =
    val response = Zone(ReDoSC.check(toCString(request)))
    try parse(fromCString(response)).fold(throw _, identity)
    finally ReDoSC.free(response)

  test("ReDoSC.check"):
    val result =
      check("""{"source": "^(a|a)*$", "flags": "", "params": {"logger": null}}""").hcursor.downField("result")
    assertEquals(result.get[String]("status"), Right("vulnerable"))
    assertEquals(result.downField("complexity").get[String]("type"), Right("exponential"))
    val safe = check("""{"source": "^あ$", "flags": "", "params": {}}""").hcursor.downField("result")
    assertEquals(safe.get[String]("status"), Right("safe"))
    assertEquals(safe.get[String]("source"), Right("^あ$"))

  test("ReDoSC.check: an invalid request"):
    for request <- Seq("", "{", "{}", """{"source": "a", "flags": "", "params": {"checker": "foo"}}""") do
      assert(clue(check(request)).hcursor.downField("error").get[String]("message").isRight)
