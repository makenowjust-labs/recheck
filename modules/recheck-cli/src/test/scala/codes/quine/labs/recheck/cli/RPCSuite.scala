package codes.quine.labs.recheck.cli
import java.io.ByteArrayInputStream
import java.io.ByteArrayOutputStream
import java.io.InputStreamReader
import java.nio.charset.StandardCharsets

import io.circe.DecodingFailure
import io.circe.Json
import io.circe.parser.parse
import io.circe.syntax.*

class RPCSuite extends munit.FunSuite:
  private def numberID(value: Int): RPC.NumberID = RPC.NumberID(value.asJson.asNumber.get)

  test("RPC.ID.encode"):
    assertEquals(RPC.ID.encode(numberID(42)), 42.asJson)
    assertEquals(RPC.ID.encode(RPC.StringID("foo")), "foo".asJson)
    assertEquals(RPC.ID.encode(RPC.NullID), Json.Null)

  test("RPC.ID.decode"):
    assertEquals(RPC.ID.decode.decodeJson(42.asJson), Right(numberID(42)))
    assertEquals(RPC.ID.decode.decodeJson("foo".asJson), Right(RPC.StringID("foo")))
    assertEquals(RPC.ID.decode.decodeJson(Json.Null), Right(RPC.NullID))
    assert(clue(RPC.ID.decode.decodeJson(false.asJson)).isLeft)

  test("RPC.ID: any number is written as it is read"):
    for number <- Seq("2147483648", "123456789012345678901234567890", "1.5", "-1") do
      assertEquals(parse(number).flatMap(_.as[RPC.ID]).map(_.asJson.noSpaces), Right(number))

  test("RPC.NullID.encode"):
    assertEquals(RPC.NullID.encode(RPC.NullID), Json.Null)

  test("RPC.NullID.decode"):
    assertEquals(RPC.NullID.decode.decodeJson(Json.Null), Right(RPC.NullID))
    assertEquals(RPC.NullID.decode.decodeJson(Json.obj()), Left(DecodingFailure("null is expected", List.empty)))

  test("RPC.Request.decode"):
    assertEquals(
      RPC.Request.decode
        .decodeJson(Json.obj("jsonrpc" := RPC.JsonRPCVersion, "method" := "foo", "params" := Json.obj())),
      Right(RPC.Request(RPC.JsonRPCVersion, None, "foo", Json.obj()))
    )
    assertEquals(
      RPC.Request.decode
        .decodeJson(Json.obj("jsonrpc" := RPC.JsonRPCVersion, "id" := 1, "method" := "foo", "params" := Json.obj())),
      Right(RPC.Request(RPC.JsonRPCVersion, Some(numberID(1)), "foo", Json.obj()))
    )
    assertEquals(
      RPC.Request.decode
        .decodeJson(
          Json.obj("jsonrpc" := RPC.JsonRPCVersion, "id" := Json.Null, "method" := "foo", "params" := Json.obj())
        ),
      Right(RPC.Request(RPC.JsonRPCVersion, Some(RPC.NullID), "foo", Json.obj()))
    )
    assertEquals(
      RPC.Request.decode.decodeJson(Json.obj("jsonrpc" := RPC.JsonRPCVersion, "id" := 1, "method" := "foo")),
      Right(RPC.Request(RPC.JsonRPCVersion, Some(numberID(1)), "foo", Json.obj()))
    )
    assertEquals(
      RPC.Request.decode
        .decodeJson(Json.obj("jsonrpc" := RPC.JsonRPCVersion, "method" := "foo", "params" := Json.arr(1.asJson))),
      Right(RPC.Request(RPC.JsonRPCVersion, None, "foo", Json.arr(1.asJson)))
    )
    for params <- Seq(Json.Null, 1.asJson, "bar".asJson) do
      assertEquals(
        RPC.Request.decode
          .decodeJson(Json.obj("jsonrpc" := RPC.JsonRPCVersion, "method" := "foo", "params" := params))
          .left
          .map(_.getMessage),
        Left("DecodingFailure at .params: object or array is expected")
      )
    assert(clue(RPC.Request.decode.decodeJson(Json.obj())).isLeft)

  test("RPC.Error.encode"):
    assertEquals(RPC.Error.encode(RPC.Error(1, "foo")), Json.obj("code" := 1, "message" := "foo"))
    assertEquals(RPC.Error.encode(RPC.Error(1, "\ud800")), Json.obj("code" := 1, "message" := "\ud800"))

  test("RPC.IO.stdio"):
    val newIn = new ByteArrayInputStream("hello\nworld".getBytes(StandardCharsets.UTF_8))
    val newOut = new ByteArrayOutputStream()

    Console.withIn(newIn):
      Console.withOut(newOut):
        val io = RPC.IO.stdio
        assertEquals(io.read().toSeq, Seq("hello", "world"))
        io.write("hello")
        io.write("world")
        io.write(42)

    newOut.close()
    assertEquals(newOut.toString(StandardCharsets.UTF_8), "hello\nworld\n42\n")

  test("RPC.IO.stdio: non-ASCII characters are always UTF-8"):
    // See #1910.
    val pattern = "“[^”]*”"
    val newIn = new ByteArrayInputStream(s"$pattern\n".getBytes(StandardCharsets.UTF_8))
    val newOut = new ByteArrayOutputStream()

    Console.withIn(new InputStreamReader(newIn, StandardCharsets.UTF_8)):
      Console.withOut(newOut):
        val io = RPC.IO.stdio
        assertEquals(io.read().toSeq, Seq(pattern))
        io.write(pattern)
        io.write(pattern)

    newOut.close()
    assertEquals(newOut.toByteArray.toSeq, s"$pattern\n$pattern\n".getBytes(StandardCharsets.UTF_8).toSeq)

  test("RPC.run"):
    val in = Seq(
      """{""",
      """{}""",
      """{"jsonrpc": "1.0", "id": 1, "method": "foo", "params": {}}""",
      s"""{"jsonrpc": "${RPC.JsonRPCVersion}", "id": 1, "method": "foo", "params": {}}""",
      s"""{"jsonrpc": "${RPC.JsonRPCVersion}", "method": "bar", "params": {}}"""
    )
    val out = Seq.newBuilder[String]
    val io = new RPC.IO:
      def read(): Iterator[String] = in.iterator

      def write(line: String): Unit = out.addOne(line)

    var fooNotify: RPC.Notify = null
    var fooSend: RPC.Send[Unit] = null
    RPC.run(io)(
      "foo" -> RPC.RequestHandler((_, _: Unit, notify: RPC.Notify, send: RPC.Send[Unit]) => {
        fooNotify = notify
        fooSend = send
        notify("baz", Json.obj("x" := 1))
        send(Right(()))
      }),
      "bar" -> RPC.NotificationHandler((_: Unit) => ())
    )
    assertEquals(
      out.result(),
      Seq(
        s"""{"jsonrpc":"${RPC.JsonRPCVersion}","id":null,"error":{"code":-32700,"message":"exhausted input"}}""",
        s"""{"jsonrpc":"${RPC.JsonRPCVersion}","id":null,"error":{"code":-32600,"message":"DecodingFailure at .jsonrpc: Missing required field"}}""",
        s"""{"jsonrpc":"${RPC.JsonRPCVersion}","id":1,"error":{"code":-32600,"message":"invalid JSON-RPC version"}}""",
        s"""{"jsonrpc":"${RPC.JsonRPCVersion}","method":"baz","params":{"x":1}}""",
        s"""{"jsonrpc":"${RPC.JsonRPCVersion}","id":1,"result":{}}"""
      )
    )
    assertEquals(fooNotify ne null, true)
    assertEquals(fooSend ne null, true)
    fooNotify("baz", Json.obj("x" := 1))
    fooSend(Right(()))
    assertEquals(out.result().size, 5) // `notify` and `send` do not work after result is sent.

  test("RPC.read"):
    assertEquals(
      RPC.read(s"""{"jsonrpc": "${RPC.JsonRPCVersion}", "method": "foo", "params": {}}"""),
      RPC.Result.ok((None, "foo", Json.obj()))
    )
    assertEquals(
      RPC.read("""{"jsonrpc": "1.0", "method": "foo", "params": {}}"""),
      RPC.Result.fail
    )
    assertEquals(
      RPC.read("""{"jsonrpc": "1.0", "id": 1, "method": "foo", "params": {}}"""),
      RPC.Result.raise(RPC.ErrorResponse.InvalidRequest(numberID(1), "invalid JSON-RPC version"))
    )
    assertEquals(RPC.read("""{"""), RPC.Result.raise(RPC.ErrorResponse.ParseError("exhausted input")))
    assertEquals(
      RPC.read("""{}"""),
      RPC.Result.raise(
        RPC.ErrorResponse.InvalidRequest(RPC.NullID, "DecodingFailure at .jsonrpc: Missing required field")
      )
    )
    assertEquals(
      RPC.read(s"""{"jsonrpc": "${RPC.JsonRPCVersion}", "id": 1}"""),
      RPC.Result.raise(
        RPC.ErrorResponse.InvalidRequest(numberID(1), "DecodingFailure at .method: Missing required field")
      )
    )

  test("RPC.find"):
    val handler = RPC.RequestHandler((_, _: Unit, _: RPC.Notify, send: RPC.Send[Unit]) => send(Right(())))
    val handlerMap = Map("foo" -> handler)
    assertEquals(RPC.find(handlerMap, Some(numberID(1)), "foo"), RPC.Result.ok(handler))
    assertEquals(
      RPC.find(handlerMap, Some(numberID(1)), "bar"),
      RPC.Result.raise(RPC.ErrorResponse.MethodNotFound(numberID(1), "method 'bar' is not found"))
    )
    assertEquals(RPC.find(handlerMap, None, "bar"), RPC.Result.fail)

  test("RPC.RequestHandler#handle"):
    val handler = RPC.RequestHandler { (_, x: Boolean, _: RPC.Notify, send: RPC.Send[Unit]) =>
      send(if x then Right(()) else Left(RPC.Error(RPC.Error.InvalidParamsCode, "foo")))
    }
    def cheat(f: (RPC.Notify, RPC.ResponseSend) => Unit): Either[RPC.ErrorResponse, RPC.ResultResponse] = {
      var result: Either[RPC.ErrorResponse, RPC.ResultResponse] = null
      f((_, _) => ???, r => result = r)
      result
    }

    assertEquals(
      cheat(handler.handle(Some(numberID(1)), true.asJson, _, _)),
      Right(RPC.ResultResponse(RPC.JsonRPCVersion, numberID(1), Json.obj()))
    )
    assertEquals(
      cheat(handler.handle(Some(numberID(1)), false.asJson, _, _)),
      Left(RPC.ErrorResponse(RPC.JsonRPCVersion, Some(numberID(1)), RPC.Error(RPC.Error.InvalidParamsCode, "foo")))
    )
    // Other exception cases are covered by the below tests.

  test("RPC.RequestHandler#validateID"):
    val handler = RPC.RequestHandler((_, _: Unit, _: RPC.Notify, send: RPC.Send[Unit]) => send(Right(())))
    assertEquals(handler.validateID(Some(numberID(1))), RPC.Result.ok(numberID(1)))
    assertEquals(handler.validateID(None), RPC.Result.fail)

  test("RPC.RequestHandler#doDecodeParams"):
    val handler = RPC.RequestHandler((_, _: Unit, _: RPC.Notify, send: RPC.Send[Unit]) => send(Right(())))
    assertEquals(handler.doDecodeParams(numberID(1), Json.obj()).asInstanceOf[RPC.Result[Any]], RPC.Result.ok(()))
    assertEquals(
      handler.doDecodeParams(numberID(1), 1.asJson).asInstanceOf[RPC.Result[Any]],
      RPC.Result.raise(
        RPC.ErrorResponse.InvalidParams(
          numberID(1),
          "DecodingFailure at : Got value '1' with wrong type, expecting 'null' or '[]' or '{}'"
        )
      )
    )

  test("RPC.NotificationHandler#handle"):
    val handler = RPC.NotificationHandler((_: Unit) => ())
    assertEquals(handler.handle(None, Json.obj(), (_, _) => ???, _ => ???), RPC.Result.ok(()))
    // Exception cases are covered by the below tests.

  test("RPC.NotificationHandler#validateID"):
    val handler = RPC.NotificationHandler((_: Unit) => ())
    assertEquals(handler.validateID(None), RPC.Result.ok(()))
    assertEquals(
      handler.validateID(Some(numberID(1))),
      RPC.Result.raise(RPC.ErrorResponse.InvalidRequest(numberID(1), "notification should not have 'id'"))
    )

  test("RPC.NotificationHandler#doDecodeParams"):
    val handler = RPC.NotificationHandler((_: Unit) => ())
    assertEquals(handler.doDecodeParams(Json.obj()).asInstanceOf[RPC.Result[Any]], RPC.Result.ok(()))
    assertEquals(handler.doDecodeParams(1.asJson).asInstanceOf[RPC.Result[Any]], RPC.Result.fail)
