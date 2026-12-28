package codes.quine.labs.recheck.cli
import java.nio.charset.StandardCharsets
import java.util.concurrent.atomic.AtomicBoolean

import cats.syntax.functor.*
import io.circe.Decoder
import io.circe.DecodingFailure
import io.circe.Encoder
import io.circe.HCursor
import io.circe.Json
import io.circe.JsonNumber
import io.circe.generic.semiauto.*
import io.circe.parser.parse
import io.circe.syntax.*

/** A lightweight JSON-RPC implementation via stdio.
  *
  * This implements [[https://www.jsonrpc.org/specification JSON-RPC 2.0 specification]] except for batch requests. Each
  * line is a JSON object.
  */
object RPC:

  // `final val` constant is inlined.
  // $COVERAGE-OFF$
  /** The supported JSON-RPC version string. */
  final val JsonRPCVersion = "2.0"
  // $COVERAGE-ON$

  /** ID is an ID of JSON-RPC requests. */
  sealed abstract class ID extends Product with Serializable

  object ID:
    given encode: Encoder[ID] with
      def apply(id: ID): Json = id match
        case id: StringID => id.asJson
        case id: NumberID => id.asJson
        case NullID       => Json.Null

    given decode: Decoder[ID] with
      def apply(c: HCursor): Decoder.Result[ID] =
        List[Decoder[ID]](NullID.decode.widen, StringID.decode.widen, NumberID.decode.widen).reduceLeft(_ or _).apply(c)

  /** StringID is an ID of a string value. */
  final case class StringID(value: String) extends ID

  object StringID:
    given encode: Encoder[StringID] = _.value.asJson
    given decode: Decoder[StringID] = _.as[String].map(StringID(_))

  /** NumberID is an ID of a number value. */
  final case class NumberID(value: JsonNumber) extends ID

  object NumberID:
    given encode: Encoder[NumberID] = _.value.asJson
    given decode: Decoder[NumberID] = _.as[JsonNumber].map(NumberID(_))

  /** NullID is a `null` id. */
  case object NullID extends ID:
    given encode: Encoder[NullID.type] = _ => Json.Null
    given decode: Decoder[NullID.type] =
      (c: HCursor) => if c.value.isNull then Right(NullID) else Left(DecodingFailure("null is expected", c.history))

  /** Request is JSON-RPC request object. */
  final case class Request(jsonrpc: String, id: Option[ID], method: String, params: Json)

  object Request:
    given decode: Decoder[Request] = (c: HCursor) =>
      for
        jsonrpc <- c.get[String]("jsonrpc")
        // If the field `id` exists, it must be a valid ID. In other case, ID is missing.
        id <- if c.downField("id").succeeded then c.get[ID]("id").map(Some(_)) else Right(None)
        method <- c.get[String]("method")
        paramsCursor = c.downField("params")
        params <- if paramsCursor.succeeded then paramsCursor.as[Json] else Right(Json.obj())
        _ <- Either.cond(
          params.isObject || params.isArray,
          (),
          DecodingFailure("object or array is expected", paramsCursor.history)
        )
      yield Request(jsonrpc, id, method, params)

  /** Notification is JSON-RPC notification object sent to the client. */
  final case class Notification(jsonrpc: String, method: String, params: Json)

  object Notification:
    given encode: Encoder[Notification] = deriveEncoder

  /** ResultResponse is JSON-RPC response object with result value. */
  final case class ResultResponse(jsonrpc: String, id: ID, result: Json)

  object ResultResponse:
    given encode: Encoder[ResultResponse] = deriveEncoder

  /** ErrorResponse is JSON-RPC response object with error value. */
  final case class ErrorResponse(jsonrpc: String, id: Option[ID], error: Error)

  object ErrorResponse:
    given encode: Encoder[ErrorResponse] = deriveEncoder

    def ParseError(message: String): ErrorResponse =
      ErrorResponse(JsonRPCVersion, None, Error(Error.ParseErrorCode, message))

    def InvalidRequest(id: ID, message: String): ErrorResponse =
      ErrorResponse(JsonRPCVersion, Some(id), Error(Error.InvalidRequestCode, message))

    def MethodNotFound(id: ID, message: String): ErrorResponse =
      ErrorResponse(JsonRPCVersion, Some(id), Error(Error.MethodNotFoundCode, message))

    def InvalidParams(id: ID, message: String): ErrorResponse =
      ErrorResponse(JsonRPCVersion, Some(id), Error(Error.InvalidParamsCode, message))

  /** Error is JSON-RPC error object. */
  final case class Error(code: Int, message: String)

  object Error:
    // `final val` constant is inlined.
    // $COVERAGE-OFF$
    final val ParseErrorCode = -32700
    final val InvalidRequestCode = -32600
    final val MethodNotFoundCode = -32601
    final val InvalidParamsCode = -32602
    final val InternalErrorCode = -32603
    // $COVERAGE-ON$

    given encode: Encoder[Error] = deriveEncoder

  /** IO is an abstraction of I/O for JSON-RPC implementation. */
  trait IO:

    /** Returns an iterator of each input line. */
    def read(): Iterator[String]

    /** Writes a line to output. */
    def write(line: String): Unit

    def write[A: Encoder](value: A): Unit =
      write(value.asJson.noSpaces)

  object IO:
    /** Returns an IO via the standard input/output.
      *
      * Note that it expects `Console.in` to be encoded as UTF-8 (see `Main.main` and #1910).
      */
    def stdio: IO = new IO:
      def read(): Iterator[String] = Iterator.continually(Console.in.readLine()).takeWhile(_ ne null)

      def write(line: String): Unit = synchronized:
        // It writes UTF-8 bytes directly to be independent of the platform's default charset (#1910).
        val bytes = line.getBytes(StandardCharsets.UTF_8)
        Console.out.write(bytes, 0, bytes.length)
        Console.out.write('\n')
        Console.out.flush()

  /** Starts RPC server. It blocks the process until input stream are closed. */
  def run(io: IO)(handlers: (String, Handler)*): Unit =
    val handlerMap = handlers.toMap

    // Start main loop.
    for line <- io.read() do
      // Functions to send notifications and a response to IO.
      // The handler takes these functions for asynchronous execution.
      val sent = new AtomicBoolean(false)
      val notify: Notify = (method, params) =>
        if !sent.get() then io.write(Notification(JsonRPCVersion, method, params))
      val send: ResponseSend = (result: Either[ErrorResponse, ResultResponse]) =>
        if !sent.getAndSet(true) then
          result match
            case Left(response)  => io.write(response)
            case Right(response) => io.write(response)

      val result = for
        request <- read(line)
        (optID, method, paramsJson) = request
        handler <- find(handlerMap, optID, method)
        result <- handler.handle(optID, paramsJson, notify, send)
      yield result

      result match
        case Left(Some(err))        => send(Left(err))
        case Left(None) | Right(()) => () // Skip. A response is sent in handler by the `send` function.

  /** Result is an internal result type on processing JSON-RPC request. */
  type Result[+A] = Either[Option[ErrorResponse], A]

  object Result:

    /** Returns an ok result with the value. */
    def ok[A](value: A): Result[A] = Right(value)

    /** Returns an error result with error object. */
    def raise(error: ErrorResponse): Result[Nothing] =
      Left(Some(error))

    /** Returns an error result without error object. */
    def fail: Result[Nothing] = Left(None)

    /** Returns an error result. This error result has an error value when `cond` is satisfied. */
    def raiseIf(cond: Boolean)(error: => ErrorResponse): Result[Nothing] =
      Left(Option.when(cond)(error))

  /** Reads and decodes a request object from the line. */
  private[cli] def read(line: String): Result[(Option[ID], String, Json)] =
    parse(line) match
      case Left(err)   => Result.raise(ErrorResponse.ParseError(err.getMessage))
      case Right(json) =>
        json.as[Request] match
          case Right(Request(jsonrpc, optID, method, paramsJson)) =>
            if jsonrpc != JsonRPCVersion then
              Result.raiseIf(optID.isDefined)(ErrorResponse.InvalidRequest(optID.get, "invalid JSON-RPC version"))
            else Result.ok((optID, method, paramsJson))
          case Left(err) =>
            val id = json.hcursor.get[ID]("id").getOrElse(NullID)
            Result.raise(ErrorResponse.InvalidRequest(id, err.getMessage))

  /** Finds a handler for the request. */
  private[cli] def find(handlerMap: Map[String, Handler], optID: Option[ID], method: String): Result[Handler] =
    handlerMap.get(method) match
      case Some(handler) => Result.ok(handler)
      case None          =>
        Result.raiseIf(optID.isDefined)(ErrorResponse.MethodNotFound(optID.get, s"method '$method' is not found"))

  /** A function type to send a notification of the method and the parameters in request handler. */
  type Notify = (String, Json) => Unit

  /** A function type to send a response in request handler. */
  type Send[A] = Either[Error, A] => Unit

  /** A function type to send a response in handler. */
  private[cli] type ResponseSend = Either[ErrorResponse, ResultResponse] => Unit

  /** Handler is a handler of JSON-RPC. */
  sealed trait Handler:
    type Params

    def decodeParams: Decoder[Params]

    private[cli] def handle(optID: Option[ID], paramsJson: Json, notify: Notify, send: ResponseSend): Result[Unit]

  /** RequestHandler is a handler of JSON-RPC requests. */
  sealed trait RequestHandler extends Handler:
    type Result

    def encodeResult: Encoder[Result]

    def apply(id: ID, params: Params, notify: Notify, send: Send[Result]): Unit

    private[cli] def handle(
        optID: Option[ID],
        paramsJson: Json,
        notify: Notify,
        send: ResponseSend
    ): RPC.Result[Unit] =
      for
        id <- validateID(optID)
        params <- doDecodeParams(id, paramsJson)
        _ = apply(id, params, notify, wrapSend(id, send))
      yield ()

    private[cli] def validateID(optID: Option[ID]): RPC.Result[ID] =
      optID match
        case Some(id) => RPC.Result.ok(id)
        case None     => RPC.Result.fail

    private[cli] def doDecodeParams(id: ID, paramsJson: Json): RPC.Result[Params] =
      decodeParams.decodeJson(paramsJson) match
        case Right(params) => RPC.Result.ok(params)
        case Left(err)     => RPC.Result.raise(ErrorResponse.InvalidParams(id, err.getMessage))

    private[cli] def wrapSend(id: ID, send: ResponseSend): Send[Result] =
      case Right(result) => send(Right(ResultResponse(JsonRPCVersion, id, encodeResult(result))))
      case Left(err)     => send(Left(ErrorResponse(JsonRPCVersion, Some(id), err)))

  object RequestHandler:
    def apply[P: Decoder, R: Encoder](h: (ID, P, Notify, Send[R]) => Unit): RequestHandler =
      new RequestHandler:
        type Params = P

        def decodeParams: Decoder[P] = Decoder[P]

        type Result = R

        def encodeResult: Encoder[R] = Encoder[R]

        def apply(id: ID, params: P, notify: Notify, send: Send[R]): Unit = h(id, params, notify, send)

  /** NotificationHandler is a handler of JSON-RPC notifications. */
  sealed trait NotificationHandler extends Handler:
    def apply(params: Params): Unit

    private[cli] def handle(optID: Option[ID], paramsJson: Json, notify: Notify, send: ResponseSend): Result[Unit] =
      for
        _ <- validateID(optID)
        params <- doDecodeParams(paramsJson)
        () = apply(params)
      yield ()

    private[cli] def validateID(optID: Option[ID]): Result[Unit] =
      optID match
        case Some(id) => Result.raise(ErrorResponse.InvalidRequest(id, "notification should not have 'id'"))
        case None     => Result.ok(())

    private[cli] def doDecodeParams(paramsJson: Json): Result[Params] =
      decodeParams.decodeJson(paramsJson) match
        case Right(params) => Result.ok(params)
        case Left(_)       => Result.fail

  object NotificationHandler:
    def apply[P: Decoder](h: P => Unit): NotificationHandler = new NotificationHandler:
      type Params = P

      def decodeParams: Decoder[P] = Decoder[P]

      def apply(params: P): Unit = h(params)
