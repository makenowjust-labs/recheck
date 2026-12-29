package codes.quine.labs.recheck

import java.nio.charset.StandardCharsets
import scala.scalanative.unsafe.*

import io.circe.HCursor
import io.circe.Json
import io.circe.parser.parse

class ReDoSCSuite extends munit.FunSuite:

  def check(request: String, token: Long = 0, logger: CVoidPtr = null, data: CVoidPtr = null): HCursor =
    read(Zone(ReDoSC.check(toCString(request), token, logger, data)))

  def format(diagnostics: String, color: Boolean): HCursor =
    read(Zone(ReDoSC.format(toCString(diagnostics), if color then 1 else 0)))

  private def read(response: CString): HCursor =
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

  test("ReDoSC.check: flags with a lone surrogate"):
    for flags <- Seq("\"\\ud800\"", "[55296]") do
      val result = check(s"""{"source": "a", "flags": $flags, "params": {}}""").downField("result")
      assertEquals(result.get[Seq[Int]]("flags"), Right(Seq(0xd800)))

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

  test("ReDoSC.check: a logger"):
    // The logger cannot capture a variable, so it counts the messages with the source in the data.
    val logger = CFuncPtr3.fromScalaFunction[CString, CSize, CVoidPtr, Unit]: (message, length, data) =>
      val bytes = Array.tabulate(length.toInt)(message(_))
      val count = data.asInstanceOf[Ptr[CInt]]
      if new String(bytes, StandardCharsets.UTF_8).contains("/^あ\u0000$/") then !count = !count + 1
    val count = stackalloc[CInt]()
    val request = """{"source": "^あ\u0000$", "flags": "", "params": {}}"""
    val result = check(request, logger = CFuncPtr.toPtr(logger), data = count).downField("result")
    assertEquals(result.get[String]("status"), Right("safe"))
    assertEquals(!count, 1)

  test("ReDoSC.check: a logger with a lone surrogate"):
    val logger = CFuncPtr3.fromScalaFunction[CString, CSize, CVoidPtr, Unit]: (message, _, data) =>
      val count = data.asInstanceOf[Ptr[CInt]]
      if fromCString(message).contains("/^\\uD800$/") then !count = !count + 1
    val count = stackalloc[CInt]()
    check("""{"source": "^\ud800$", "flags": "", "params": {}}""", logger = CFuncPtr.toPtr(logger), data = count)
    assertEquals(!count, 1)

  test("ReDoSC.format"):
    val json =
      check("""{"source": "^(a|a)*$", "flags": "", "params": {}}""").get[Json]("result").fold(throw _, identity)
    val diagnostics = ReDoS.check("^(a|a)*$", "")
    for color <- Seq(false, true) do
      assertEquals(format(json.noSpaces, color).get[String]("result"), Right(diagnostics.format(color)))
    assert(clue(format("{}", false).downField("error").get[String]("message")).isRight)
