package codes.quine.labs.recheck.cli

import java.util.concurrent.Semaphore
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicInteger
import scala.concurrent.duration.*

import io.circe.Decoder
import io.circe.Json
import io.circe.syntax.*

import codes.quine.labs.recheck.parameters.Parameters
import codes.quine.labs.recheck.repair.Keep

class AgentCommandSuite extends munit.FunSuite:
  test("AgentCommand.CheckParams.decode"):
    def decode(source: Json): Decoder.Result[AgentCommand.CheckParams] =
      AgentCommand.CheckParams.decode.decodeJson(
        Json.obj("source" := source, "flags" := "u", "params" := Json.obj())
      )

    assertEquals(decode("a".asJson), Right(AgentCommand.CheckParams("a", "u", Parameters())))
    assertEquals(decode(Seq(0x61, 0xd800).asJson), Right(AgentCommand.CheckParams("a\ud800", "u", Parameters())))
    assertEquals(
      decode(Seq(0x10000).asJson).left.map(_.getMessage),
      Left("DecodingFailure at .source: Invalid unit in UTF16 mode: 10000")
    )

  test("AgentCommand.CheckParams.decode: flags with a lone surrogate"):
    val params = Json.obj("source" := "a", "flags" := Seq(0xd800), "params" := Json.obj())
    assertEquals(
      AgentCommand.CheckParams.decode.decodeJson(params),
      Right(AgentCommand.CheckParams("a", "\ud800", Parameters()))
    )

  test("AgentCommand.RepairParams.decode"):
    val params = Json.obj("source" := Seq(0x61, 0xd800), "flags" := "u", "params" := Json.obj())
    assertEquals(
      AgentCommand.RepairParams.decode.decodeJson(params),
      Right(AgentCommand.RepairParams("a\ud800", "u", Parameters(), None))
    )
    assertEquals(
      AgentCommand.RepairParams.decode.decodeJson(params.deepMerge(Json.obj("keep" := "match"))),
      Right(AgentCommand.RepairParams("a\ud800", "u", Parameters(), Some(Keep.Match)))
    )

  test("AgentCommand.run"):
    val simple = """"method":"check","params":{"source":"a","flags":"","params":{}}"""
    val complex =
      """"method":"check","params":{"source":"(a|b|aba)*$","flags":"","params":{"checker":"fuzz","usesAcceleration":false,"dialect":"perl"}}"""
    val simpleLog = """"method":"check","params":{"source":"a","flags":"","params":{"logger":[]}}"""
    val repair = """"method":"repair","params":{"source":"^(a+)+$","flags":"","params":{},"keep":"match-range"}"""
    val in = Seq(
      Right(s"""{"jsonrpc":"${RPC.JsonRPCVersion}","id":0,"method":"ping","params":{}}"""),
      Right(s"""{"jsonrpc":"${RPC.JsonRPCVersion}","id":1,$simple}"""),
      Right(s"""{"jsonrpc":"${RPC.JsonRPCVersion}","id":2,$complex}"""),
      Right(s"""{"jsonrpc":"${RPC.JsonRPCVersion}","method":"cancel","params":{"id":2}}"""),
      Left(3),
      // Duplicated cancel does not effect.
      Right(s"""{"jsonrpc":"${RPC.JsonRPCVersion}","method":"cancel","params":{"id":2}}"""),
      // Check the first request having duplicated ID is canceled.
      Right(s"""{"jsonrpc":"${RPC.JsonRPCVersion}","id":3,$complex}"""),
      Right(s"""{"jsonrpc":"${RPC.JsonRPCVersion}","id":3,$simple}"""),
      Left(2), // Wait the above `check` execution.
      Right(s"""{"jsonrpc":"${RPC.JsonRPCVersion}","id":4,$simpleLog}"""),
      Left(4), // Wait the above `check` execution.
      Right(s"""{"jsonrpc":"${RPC.JsonRPCVersion}","id":5,$repair}"""),
      Left(1), // Wait the above `repair` execution.
      Right(s"""{"jsonrpc":"${RPC.JsonRPCVersion}","id":6,$complex}""")
    )
    val out = Seq.newBuilder[String]
    val sem = new Semaphore(0)
    val io = new RPC.IO:
      def read(): Iterator[String] =
        in.iterator.flatMap:
          case Right(line) => Iterator(line)
          case Left(n)     =>
            sem.acquire(n)
            Iterator.empty

      def write(line: String): Unit =
        sem.release()
        out.addOne(line)

    new AgentCommand(2, io).run()
    assertEquals(
      out.result().sorted, // Result ordering depends on scheduling.
      Seq(
        """{"jsonrpc":"2.0","id":0,"result":{}}""",
        """{"jsonrpc":"2.0","id":1,"result":{"source":"a","flags":"","dialect":{"name":"javascript"},"unitMode":"utf16","usage":"match","status":"safe","complexity":{"type":"safe","summary":"safe","isFuzz":false},"upperBound":null,"refutedAttacks":[],"warnings":[],"checker":"automaton"}}""",
        """{"jsonrpc":"2.0","id":2,"result":{"source":"(a|b|aba)*$","flags":"","dialect":{"name":"perl","utf8":true,"source":"literal"},"unitMode":null,"usage":null,"status":"unknown","error":{"kind":"cancel"},"upperBound":null,"refutedAttacks":[],"warnings":[],"checker":null}}""",
        """{"jsonrpc":"2.0","id":3,"result":{"source":"(a|b|aba)*$","flags":"","dialect":{"name":"perl","utf8":true,"source":"literal"},"unitMode":null,"usage":null,"status":"unknown","error":{"kind":"cancel"},"upperBound":null,"refutedAttacks":[],"warnings":[],"checker":null}}""",
        """{"jsonrpc":"2.0","id":3,"result":{"source":"a","flags":"","dialect":{"name":"javascript"},"unitMode":"utf16","usage":"match","status":"safe","complexity":{"type":"safe","summary":"safe","isFuzz":false},"upperBound":null,"refutedAttacks":[],"warnings":[],"checker":"automaton"}}""",
        """{"jsonrpc":"2.0","id":4,"result":{"source":"a","flags":"","dialect":{"name":"javascript"},"unitMode":"utf16","usage":"match","status":"safe","complexity":{"type":"safe","summary":"safe","isFuzz":false},"upperBound":null,"refutedAttacks":[],"warnings":[],"checker":"automaton"}}""",
        """{"jsonrpc":"2.0","id":5,"result":{"source":"^(a+)+$","flags":"","dialect":{"name":"javascript"},"unitMode":"utf16","usage":"match","status":"repaired","repaired":"^(a)+$","edits":[{"changes":[{"start":3,"end":4,"text":""}]}],"complexity":{"type":"linear","summary":"linear","isFuzz":false},"requested":[0],"kept":[0],"comparison":{"kind":"same"},"isTimeout":false}}""",
        """{"jsonrpc":"2.0","id":6,"result":{"source":"(a|b|aba)*$","flags":"","dialect":{"name":"perl","utf8":true,"source":"literal"},"unitMode":null,"usage":null,"status":"unknown","error":{"kind":"cancel"},"upperBound":null,"refutedAttacks":[],"warnings":[],"checker":null}}""",
        """{"jsonrpc":"2.0","method":"log","params":{"id":4,"message":"automaton: constant pattern"}}""",
        """{"jsonrpc":"2.0","method":"log","params":{"id":4,"message":"parse: finish\n  pattern: /a/"}}""",
        """{"jsonrpc":"2.0","method":"log","params":{"id":4,"message":"parse: start"}}"""
      )
    )

  test("AgentCommand#handleCancel: an ID used again before the cancelled execution ends"):
    val out = Seq.newBuilder[String]
    val started = new Semaphore(0)
    val answered = new Semaphore(0)
    val first = new Semaphore(0)
    val second = new Semaphore(0)
    var cancelled = Seq.empty[String]

    def await(semaphore: Semaphore): Unit = semaphore.tryAcquire(10, TimeUnit.SECONDS)

    def check(id: Int, source: String, params: String): String =
      s"""{"jsonrpc":"2.0","id":$id,"method":"check","params":{"source":"$source","flags":"","params":$params}}"""

    val cancel = """{"jsonrpc":"2.0","method":"cancel","params":{"id":1}}"""
    val io = new RPC.IO:
      def read(): Iterator[String] =
        Iterator(
          () => check(1, "a", """{"logger":[]}"""),
          () =>
            await(started)
            cancel
          ,
          () =>
            await(answered)
            check(1, "b", """{"logger":[]}""")
          ,
          // The two threads are busy, so the third check runs after the first one ends.
          () =>
            await(started)
            first.release()
            check(2, "c", "{}")
          ,
          () =>
            await(answered)
            cancel
          ,
          () =>
            cancelled = out.result().filter(_.contains("\"kind\":\"cancel\""))
            second.release()
            """{"jsonrpc":"2.0","id":3,"method":"ping","params":{}}"""
        ).map(_())

      // The checks with the logger wait at their first message.
      def write(line: String): Unit =
        if line.contains("\"method\":\"log\"") then
          if line.contains("parse: start") then
            val gate = if out.result().isEmpty then first else second
            started.release()
            await(gate)
        else
          out.addOne(line)
          answered.release()

    new AgentCommand(2, io).run()
    assertEquals(cancelled.map(_.contains("\"source\":\"b\"")), Seq(false, true))

  test("AgentCommand#handleCheck: lone surrogate"):
    val out = Seq.newBuilder[String]
    val answered = new Semaphore(0)
    val io = new RPC.IO:
      def read(): Iterator[String] =
        val check = """"method":"check","params":{"source":"\ud800","flags":"","params":{"logger":[]}}"""
        Iterator(s"""{"jsonrpc":"${RPC.JsonRPCVersion}","id":0,$check}""") ++
          Iterator(()).flatMap: _ =>
            answered.tryAcquire(4, 10, TimeUnit.SECONDS)
            Iterator.empty

      def write(line: String): Unit =
        out.addOne(line)
        answered.release()

    new AgentCommand(1, io).run()
    val units = "parse: finish\n  pattern: /\ud800/".map(_.toInt).mkString("[", ",", "]")
    assertEquals(
      out.result(),
      Seq(
        """{"jsonrpc":"2.0","method":"log","params":{"id":0,"message":"parse: start"}}""",
        s"""{"jsonrpc":"2.0","method":"log","params":{"id":0,"message":$units}}""",
        """{"jsonrpc":"2.0","method":"log","params":{"id":0,"message":"automaton: constant pattern"}}""",
        """{"jsonrpc":"2.0","id":0,"result":{"source":[55296],"flags":"","dialect":{"name":"javascript"},"unitMode":"utf16","usage":"match","status":"safe","complexity":{"type":"safe","summary":"safe","isFuzz":false},"upperBound":null,"refutedAttacks":[],"warnings":[],"checker":"automaton"}}"""
      )
    )

  test("AgentCommand#handleCheck: error"):
    def answer(error: Throwable): Seq[String] =
      val out = Seq.newBuilder[String]
      val answered = new Semaphore(0)
      val io = new RPC.IO:
        def read(): Iterator[String] =
          val check = """"method":"check","params":{"source":"a","flags":"","params":{"logger":[]}}"""
          Iterator(s"""{"jsonrpc":"${RPC.JsonRPCVersion}","id":0,$check}""") ++
            Iterator(()).flatMap: _ =>
              answered.tryAcquire(10, TimeUnit.SECONDS)
              Iterator.empty

        def write(line: String): Unit =
          if line.contains("\"message\":\"parse: start\"") then throw error
          out.addOne(line)
          answered.release()

      new AgentCommand(1, io).run()
      out.result()

    assertEquals(
      answer(new StackOverflowError),
      Seq("""{"jsonrpc":"2.0","id":0,"error":{"code":-32603,"message":"java.lang.StackOverflowError"}}""")
    )
    assertEquals(
      answer(new OutOfMemoryError("heap")),
      Seq("""{"jsonrpc":"2.0","id":0,"error":{"code":-32603,"message":"java.lang.OutOfMemoryError: heap"}}""")
    )
    assertEquals(
      answer(new IllegalStateException("bug")),
      Seq("""{"jsonrpc":"2.0","id":0,"error":{"code":-32603,"message":"java.lang.IllegalStateException: bug"}}""")
    )

  test("AgentCommand#gc"):
    val check = """"method":"check","params":{"source":"a","flags":"","params":{}}"""

    // Runs the checks, and returns the number of GC until the input ends, which is after the results and after GC
    // with `waitsGC`.
    def run(checks: Int, gcDelay: FiniteDuration, waitsGC: Boolean): Int =
      val count = new AtomicInteger
      val results = new Semaphore(0)
      val collected = new Semaphore(0)
      val io = new RPC.IO:
        def read(): Iterator[String] =
          (0 until checks).iterator.map(id => s"""{"jsonrpc":"${RPC.JsonRPCVersion}","id":$id,$check}""") ++
            Iterator(()).flatMap: _ =>
              results.acquire(checks)
              if waitsGC then collected.acquire()
              Iterator.empty

        def write(line: String): Unit = results.release()

      val agent = new AgentCommand(1, io, gcDelay):
        override def gc(): Unit =
          super.gc()
          count.incrementAndGet()
          collected.release()
      agent.run()
      count.get()

    assertEquals(run(3, 1.hour, false), 0)
    assertEquals(run(1, 10.millis, true), 1)
