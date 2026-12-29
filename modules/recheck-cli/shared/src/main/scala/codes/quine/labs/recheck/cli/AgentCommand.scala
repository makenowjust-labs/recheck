package codes.quine.labs.recheck.cli

import java.util.concurrent.ExecutorService
import java.util.concurrent.Executors
import java.util.concurrent.ScheduledExecutorService
import java.util.concurrent.ScheduledFuture
import java.util.concurrent.TimeUnit
import scala.annotation.nowarn
import scala.collection.mutable
import scala.concurrent.duration.*

import io.circe.Decoder
import io.circe.Encoder
import io.circe.HCursor
import io.circe.Json
import io.circe.generic.semiauto.*
import io.circe.syntax.*

import codes.quine.labs.recheck.ReDoS
import codes.quine.labs.recheck.cli.AgentCommand.*
import codes.quine.labs.recheck.codec.decodeString
import codes.quine.labs.recheck.codec.encodeString
import codes.quine.labs.recheck.codec.given
import codes.quine.labs.recheck.context.CancellationToken
import codes.quine.labs.recheck.context.CancellationTokenSource
import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.diagnostics.Diagnostics
import codes.quine.labs.recheck.diagnostics.Diagnostics.ErrorKind
import codes.quine.labs.recheck.parameters.Parameters
import codes.quine.labs.recheck.repair.Keep
import codes.quine.labs.recheck.repair.Rx

/** `recheck agent` method types. */
object AgentCommand:

  /** The time without a running execution after which the agent enforces GC. */
  val GCDelay: FiniteDuration = 1.second

  /** A dummy decoder for logger. */
  given decodeLogger: Decoder[Context.Logger] =
    Decoder.decodeUnit.map(_ => null.asInstanceOf[Context.Logger])

  /** `"check"` method parameter. */
  final case class CheckParams(source: String, flags: String, params: Parameters)

  object CheckParams:
    given decode: Decoder[CheckParams] = (c: HCursor) =>
      for
        source <- c.get("source")(using decodeString)
        flags <- c.get("flags")(using decodeString)
        params <- c.get[Parameters]("params")
      yield CheckParams(source, flags, params)

  /** `"repair"` method parameter, where `keep` is `Keep.All` if it is omitted. */
  final case class RepairParams(source: String, flags: String, params: Parameters, keep: Option[Keep])

  object RepairParams:
    given decode: Decoder[RepairParams] = (c: HCursor) =>
      for
        source <- c.get("source")(using decodeString)
        flags <- c.get("flags")(using decodeString)
        params <- c.get[Parameters]("params")
        keep <- c.get[Option[Keep]]("keep")
      yield RepairParams(source, flags, params, keep)

  /** `"cancel"` method parameter. */
  final case class CancelParams(id: RPC.ID)

  object CancelParams:
    given decode: Decoder[CancelParams] = deriveDecoder

  /** "ping" method parameter. */
  final case class PingParams()

  object PingParams:
    given decode: Decoder[PingParams] = deriveDecoder

  /** `"log"` notification parameter. */
  final case class LogParams(id: RPC.ID, message: String)

  object LogParams:
    given encode: Encoder[LogParams] = log => Json.obj("id" := log.id, "message" -> encodeString(log.message))

  /** A running execution token to cancel, which sends the cancelled result by `sendCancelled`. */
  private[cli] final case class Token(sendCancelled: () => Unit, cancellation: CancellationTokenSource)

/** `recheck agent` command implementation. */
class AgentCommand(threadSize: Int, io: RPC.IO = RPC.IO.stdio, gcDelay: FiniteDuration = GCDelay):

  /** A thread pool used by checking. */
  val executor: ExecutorService = Executors.newFixedThreadPool(threadSize)

  /** A map from current running request IDs to their tokens. */
  val tokens: mutable.Map[RPC.ID, Token] = mutable.Map.empty

  /** A timer of the scheduled GC. */
  private val gcTimer: ScheduledExecutorService = Executors.newSingleThreadScheduledExecutor: runnable =>
    val thread = new Thread(runnable)
    thread.setDaemon(true)
    thread

  private var gcTask = Option.empty[ScheduledFuture[?]]

  /** `"check"` method implementation. */
  def handleCheck(id: RPC.ID, check: CheckParams, notify: RPC.Notify, send: RPC.Send[Diagnostics]): Unit =
    val cancelled =
      Diagnostics.Unknown(
        check.source,
        check.flags,
        Diagnostics.Dialect.from(check.params.dialect),
        None,
        None,
        ErrorKind.Cancel,
        Seq.empty,
        None
      )
    execute(id, check.params, notify, send, cancelled)((params, token) =>
      ReDoS.check(check.source, check.flags, params, Some(token))
    )

  /** `"repair"` method implementation. */
  def handleRepair(id: RPC.ID, repair: RepairParams, notify: RPC.Notify, send: RPC.Send[Rx]): Unit =
    val dialect = Diagnostics.Dialect.from(repair.params.dialect)
    val cancelled = Rx.Unknown(repair.source, repair.flags, dialect, Some(ErrorKind.Cancel))
    execute(id, repair.params, notify, send, cancelled)((params, token) =>
      ReDoS.repair(repair.source, repair.flags, params, repair.keep.getOrElse(Keep.All), Some(token))
    )

  /** Runs `run` on the executor, and sends its result, or `cancelled` on cancel. */
  @nowarn("msg=Catching Throwable")
  private def execute[A](id: RPC.ID, params: Parameters, notify: RPC.Notify, send: RPC.Send[A], cancelled: A)(
      run: (Parameters, CancellationToken) => A
  ): Unit =
    val token = Token(() => send(Right(cancelled)), new CancellationTokenSource)
    synchronized:
      tokens.remove(id).foreach(doCancel)
      tokens.update(id, token)
    executor.execute: () =>
      val newParams =
        if params.logger.isDefined then
          params.copy(logger = Some(message => notify("log", LogParams(id, message).asJson)))
        else params
      val result =
        try Right(run(newParams, token.cancellation.token))
        // The client waits for the response of every run, even one ended by a fatal error (e.g. a stack overflow).
        catch case ex: Throwable => Left(RPC.Error(RPC.Error.InternalErrorCode, ex.toString))
      synchronized:
        send(result)
        // Another execution may have the ID after this one is cancelled.
        if tokens.get(id).exists(_ eq token) then tokens.remove(id)
        if tokens.isEmpty then scheduleGC()

  /** `"cancel"` method implementation. */
  def handleCancel(cancel: CancelParams): Unit = synchronized:
    tokens.remove(cancel.id).foreach(doCancel)
    if tokens.isEmpty then scheduleGC()

  /** Cancels the given token execution. */
  def doCancel(token: Token): Unit =
    token.cancellation.cancel()
    token.sendCancelled()

  /** `"ping"` method implementation. */
  @nowarn
  def handlePing(id: RPC.ID, ping: PingParams, notify: RPC.Notify, send: RPC.Send[Unit]): Unit =
    send(Right(()))

  /** Schedules GC after [[gcDelay]] in place of the scheduled one.
    *
    * It runs only if there is no running execution then, so checks in a row do not wait for GC between them.
    */
  private def scheduleGC(): Unit =
    gcTask.foreach(_.cancel(false))
    val task: Runnable = () => synchronized(if tokens.isEmpty then gc())
    gcTask = Some(gcTimer.schedule(task, gcDelay.toMillis, TimeUnit.MILLISECONDS))

  /** Enforces GC. */
  def gc(): Unit =
    System.gc()

  def run(): Unit =
    try
      RPC.run(io)(
        "check" -> RPC.RequestHandler(handleCheck),
        "repair" -> RPC.RequestHandler(handleRepair),
        "cancel" -> RPC.NotificationHandler(handleCancel),
        "ping" -> RPC.RequestHandler(handlePing)
      )
    finally
      synchronized:
        tokens.values.foreach(doCancel)
        tokens.clear()
      executor.shutdown()
      executor.awaitTermination(Long.MaxValue, TimeUnit.NANOSECONDS)
      gcTimer.shutdownNow()
