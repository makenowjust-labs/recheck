package codes.quine.labs.recheck

import scala.scalajs.js
import scala.scalajs.js.annotation.JSExportTopLevel

import io.circe.Decoder
import io.circe.scalajs.convertJsonToJs
import io.circe.scalajs.decodeJs
import io.circe.syntax.*

import codes.quine.labs.recheck.codec.given
import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.exec.Platform
import codes.quine.labs.recheck.exec.Runner
import codes.quine.labs.recheck.parameters.Parameters

/** ReDoSJS is a JavaScript interface of this library. */
object ReDoSJS:

  /** A dummy decoder for logger. */
  private given decodeLogger: Decoder[Context.Logger] =
    Decoder.decodeUnit.map(_ => null.asInstanceOf[Context.Logger])

  /** Checks the given RegExp pattern, running the runtime attacks by the runner, if any. */
  @JSExportTopLevel("check", "recheck")
  def check(
      source: String,
      flags: String,
      originalParams: js.UndefOr[js.Any],
      runner: js.UndefOr[Runner] = js.undefined
  ): js.Any =
    decodeJs[Parameters](originalParams.getOrElse(js.Object())) match
      case Right(params) =>
        // `params.logger` is a dummy, so the logger calls the original JavaScript function.
        val logger = Option.when[Context.Logger](params.logger.isDefined):
          val jsLogger =
            originalParams.asInstanceOf[js.Dictionary[js.Any]]("logger").asInstanceOf[js.Function1[String, Unit]]
          (message: String) => jsLogger(message)
        val d = Platform.withRunner(runner)(ReDoS.check(source, flags, params.copy(logger = logger)))
        convertJsonToJs(d.asJson)
      case Left(ex) => throw ex
