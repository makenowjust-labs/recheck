package codes.quine.labs.recheck

import java.nio.charset.StandardCharsets
import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.atomic.AtomicLong
import scala.annotation.nowarn
import scala.scalanative.libc.stdlib
import scala.scalanative.libc.string.memcpy
import scala.scalanative.unsafe.*
import scala.scalanative.unsigned.*

import io.circe.Decoder
import io.circe.HCursor
import io.circe.Json
import io.circe.parser.decode
import io.circe.syntax.*

import codes.quine.labs.recheck.codec.decodeString
import codes.quine.labs.recheck.codec.encodeString
import codes.quine.labs.recheck.codec.given
import codes.quine.labs.recheck.context.CancellationToken
import codes.quine.labs.recheck.context.CancellationTokenSource
import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.diagnostics.Diagnostics
import codes.quine.labs.recheck.diagnostics.LoneSurrogates
import codes.quine.labs.recheck.parameters.Parameters

/** ReDoSC is a C interface of this library, which `include/recheck.h` declares. */
object ReDoSC:

  /** A dummy decoder for logger. */
  private given decodeLogger: Decoder[Context.Logger] =
    Decoder.decodeUnit.map(_ => null.asInstanceOf[Context.Logger])

  /** Request is a pattern to check with its parameters. */
  private final case class Request(source: String, flags: String, params: Parameters)

  private object Request:
    given decode: Decoder[Request] = (c: HCursor) =>
      for
        source <- c.get("source")(using decodeString)
        flags <- c.get("flags")(using decodeString)
        params <- c.get[Parameters]("params")
      yield Request(source, flags, params)

  /** The last token, where zero is no token. */
  private val lastToken = new AtomicLong(0)

  private val tokens = new ConcurrentHashMap[Long, CancellationTokenSource]

  private lazy val versionCString: CString = allocate(Version.value.getBytes(StandardCharsets.UTF_8))

  @exported("recheck_version")
  def version(): CString = versionCString

  @exported("recheck_token_new")
  def newToken(): Long =
    val token = lastToken.incrementAndGet()
    tokens.put(token, new CancellationTokenSource)
    token

  @exported("recheck_token_cancel")
  def cancelToken(token: Long): Unit =
    val source = tokens.get(token)
    if source ne null then source.cancel()

  @exported("recheck_token_free")
  def freeToken(token: Long): Unit =
    tokens.remove(token)
    ()

  /** Checks the pattern of the request with the logger, which may be `null`, and returns the response, which [[free]]
    * frees.
    */
  @exported("recheck_check")
  def check(request: CString, token: Long, logger: CVoidPtr, data: CVoidPtr): CString =
    respond:
      decode[Request](fromCString(request, StandardCharsets.UTF_8)).map:
        case Request(source, flags, params) =>
          val newParams = params.copy(logger = contextLogger(logger, data))
          ReDoS.check(source, flags, newParams, cancellationToken(token)).asJson

  /** Formats the diagnostics in JSON as the CLI shows them, and returns the response, which [[free]] frees. */
  @exported("recheck_format")
  def format(diagnostics: CString, color: CInt): CString =
    respond:
      decode[Diagnostics](fromCString(diagnostics, StandardCharsets.UTF_8)).map(_.format(color != 0).asJson)

  @exported("recheck_free")
  def free(response: CString): Unit = stdlib.free(response)

  /** Returns the response of the result, or of the error if it fails. */
  @nowarn("msg=Catching Throwable")
  private def respond(result: => Either[Throwable, Json]): CString =
    val response =
      try result.fold(error, json => Json.obj("result" -> json)).noSpaces
      // No exception must go through the frames of C, even a fatal one.
      catch case ex: Throwable => error(ex).noSpaces
    allocate(response.getBytes(StandardCharsets.UTF_8))

  /** Returns a logger calling the logger of C with the data. */
  private def contextLogger(logger: CVoidPtr, data: CVoidPtr): Option[Context.Logger] =
    Option.when[Context.Logger](logger ne null): message =>
      val bytes = LoneSurrogates.escape(message).getBytes(StandardCharsets.UTF_8)
      val string = allocate(bytes)
      if string ne null then
        LoggerCall.recheck_call_logger(logger, string, bytes.length.toCSize, data)
        stdlib.free(string)

  private def cancellationToken(token: Long): Option[CancellationToken] =
    Option.when(token != 0):
      val source = tokens.get(token)
      if source eq null then throw new IllegalArgumentException(s"unknown token: $token")
      source.token

  private def error(ex: Throwable): Json =
    Json.obj("error" -> Json.obj("message" -> encodeString(ex.toString)))

  /** Returns the string of the bytes in the memory of C, or `null` without memory. */
  private def allocate(bytes: Array[Byte]): CString =
    val result = stdlib.malloc((bytes.length + 1).toCSize)
    if result ne null then
      memcpy(result, bytes.at(0), bytes.length.toCSize)
      result(bytes.length) = 0.toByte
    result
