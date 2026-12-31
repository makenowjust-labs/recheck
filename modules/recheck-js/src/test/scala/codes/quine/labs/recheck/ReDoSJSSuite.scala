package codes.quine.labs.recheck

import scala.scalajs.js

import io.circe.DecodingFailure

import codes.quine.labs.recheck.exec.Runner

class ReDoSJSSuite extends munit.FunSuite:
  test("ReDoSJS.check"):
    assertEquals(
      ReDoSJS.check("^foo$", "", ()).asInstanceOf[js.Dictionary[String]]("status"),
      "safe"
    )
    assertEquals(
      ReDoSJS.check("^foo$", "", js.Dynamic.literal(checker = "fuzz")).asInstanceOf[js.Dictionary[String]]("status"),
      "safe"
    )
    interceptMessage[DecodingFailure]("DecodingFailure at .checker: Unknown checker: invalid") {
      ReDoSJS.check("^foo$", "", js.Dynamic.literal(checker = "invalid"))
    }

    val seq = Seq.newBuilder[String]
    val logger: js.Function1[String, Unit] = (message: String) => seq.addOne(message)
    assertEquals(
      ReDoSJS.check("^foo$", "", js.Dynamic.literal(logger = logger)).asInstanceOf[js.Dictionary[String]]("status"),
      "safe"
    )
    assertEquals(seq.result().nonEmpty, true)

  test("ReDoSJS.repair"):
    def repair(params: js.Any): js.Dictionary[js.Any] =
      ReDoSJS.repair("^(a+)+$", "", params).asInstanceOf[js.Dictionary[js.Any]]
    assertEquals(repair(())("repaired").asInstanceOf[String], "^(a+)$")
    assertEquals(js.JSON.stringify(repair(())("kept")), "[0,1]")
    assertEquals(js.JSON.stringify(repair(js.Dynamic.literal(keep = "match-range"))("kept")), "[0]")
    assertEquals(js.JSON.stringify(repair(js.Dynamic.literal(keep = "match"))("kept")), "[]")
    assertEquals(js.JSON.stringify(repair(js.Dynamic.literal(keep = js.Array(1)))("kept")), "[0,1]")
    assertEquals(js.JSON.stringify(repair(js.Dynamic.literal(keep = js.undefined))("kept")), "[0,1]")
    intercept[DecodingFailure](repair(js.Dynamic.literal(keep = "foo")))

  test("ReDoSJS.check: dialect"):
    def dialect(params: js.Any): String =
      js.JSON.stringify(ReDoSJS.check("a", "", params).asInstanceOf[js.Dictionary[js.Any]]("dialect"))

    assertEquals(dialect(()), """{"name":"javascript"}""")
    assertEquals(dialect(js.Dynamic.literal(dialect = "python")), """{"name":"python","type":"str"}""")
    assertEquals(
      dialect(js.Dynamic.literal(dialect = js.Dynamic.literal(name = "perl", source = "string"))),
      """{"name":"perl","utf8":true,"source":"string"}"""
    )
    interceptMessage[DecodingFailure]("DecodingFailure at .dialect: Unknown encoding of ruby: str") {
      ReDoSJS.check("a", "", js.Dynamic.literal(dialect = js.Dynamic.literal(name = "ruby", encoding = "str")))
    }

  test("ReDoSJS.check: runner"):
    final class TimeoutRunner extends Runner:

      def isAvailable(command: String, replacement: js.UndefOr[String]): Boolean = command == "browser"

      def load(command: String, replacement: js.UndefOr[String], timeout: js.UndefOr[Double]): String | Null = null

      def run(
          command: String,
          args: js.Array[String],
          replacement: js.UndefOr[String],
          input: String,
          marker: String,
          limit: js.UndefOr[Double],
          timeout: js.UndefOr[Double]
      ): Runner.Result =
        new Runner.Result:
          val code: Int | Null = null
          val out: String = "recheck:runtime chrome 142\nrecheck:start\n"
          val err: String = ""

    def field(name: String, params: js.Any, runner: js.UndefOr[Runner], source: String = "^(a|a)*$"): String =
      val diagnostics = ReDoSJS.check(source, "", params, runner).asInstanceOf[js.Dictionary[js.Any]]
      js.JSON.stringify(diagnostics(name))

    val params = js.Dynamic.literal(runtimeAttack = true)
    assertEquals(
      field("runtimeAttack", params, new TimeoutRunner),
      """{"runtime":"chrome 142","timeout":1000,"result":{"kind":"timeout"},"isConfirmed":true}"""
    )
    assertEquals(field("runtimeAttack", (), new TimeoutRunner), "null")
    // A runtime attack that cannot run is an error, though a pattern without an attack needs none.
    assertEquals(
      field("error", params, js.undefined),
      """{"kind":"unexpected","message":"The runtime attack of the javascript dialect cannot run here"}"""
    )
    assertEquals(field("status", params, js.undefined, "^a*$"), "\"safe\"")
    assertEquals(
      field("error", js.Dynamic.literal(runtimeAttack = true, dialect = "ruby"), new TimeoutRunner),
      """{"kind":"unexpected","message":"The runtime attack of the ruby dialect cannot run here"}"""
    )
