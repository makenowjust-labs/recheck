package codes.quine.labs.recheck

import java.nio.charset.StandardCharsets
import scala.scalanative.libc.stdlib
import scala.scalanative.libc.string.memcpy
import scala.scalanative.unsafe.*
import scala.scalanative.unsigned.*
import scala.util.control.NonFatal

import io.circe.Decoder
import io.circe.Json
import io.circe.parser.decode
import io.circe.syntax.*

import codes.quine.labs.recheck.codec.given
import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.parameters.Parameters

/** ReDoSC is a C interface of this library, which `include/recheck.h` declares. */
object ReDoSC:

  /** A dummy decoder for logger. */
  private given decodeLogger: Decoder[Context.Logger] =
    Decoder.decodeUnit.map(_ => null.asInstanceOf[Context.Logger])

  /** Request is a pattern to check with its parameters. */
  private[recheck] final case class Request(source: String, flags: String, params: Parameters)

  private[recheck] object Request:
    given decode: Decoder[Request] = Decoder.forProduct3("source", "flags", "params")(Request.apply)

  /** Checks the pattern of the request in JSON, and returns the response in JSON. */
  private[recheck] def respond(request: String): String =
    val response =
      try
        decode[Request](request) match
          case Right(Request(source, flags, params)) =>
            Json.obj("result" -> ReDoS.check(source, flags, params.copy(logger = None)).asJson)
          case Left(ex) => error(ex)
      // An exception must not go through the frames of C.
      catch case ex if NonFatal(ex) || ex.isInstanceOf[StackOverflowError] => error(ex)
    response.noSpaces

  private def error(ex: Throwable): Json =
    Json.obj("error" -> Json.obj("message" -> ex.toString.asJson))

  /** Checks the pattern of the request, and returns the response, which [[free]] frees. */
  @exported("recheck_check")
  def check(request: CString): CString =
    val bytes = respond(fromCString(request, StandardCharsets.UTF_8)).getBytes(StandardCharsets.UTF_8)
    val response = stdlib.malloc((bytes.length + 1).toCSize)
    if response ne null then
      memcpy(response, bytes.at(0), bytes.length.toCSize)
      response(bytes.length) = 0.toByte
    response

  @exported("recheck_free")
  def free(response: CString): Unit = stdlib.free(response)
