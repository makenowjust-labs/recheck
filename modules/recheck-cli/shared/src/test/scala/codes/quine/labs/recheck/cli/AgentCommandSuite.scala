package codes.quine.labs.recheck.cli

import java.util.concurrent.Semaphore
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicInteger
import scala.concurrent.duration.*

import io.circe.Decoder
import io.circe.Json
import io.circe.syntax.*

import codes.quine.labs.recheck.parameters.Parameters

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

  test("AgentCommand.run"):
    val simple = """"method":"check","params":{"source":"a","flags":"","params":{}}"""
    val complex =
      """"method":"check","params":{"source":"(a|b|aba)*$","flags":"","params":{"checker":"fuzz","usesAcceleration":false,"dialect":"perl"}}"""
    val simpleLog = """"method":"check","params":{"source":"a","flags":"","params":{"logger":[]}}"""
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
      Right(s"""{"jsonrpc":"${RPC.JsonRPCVersion}","id":5,$complex}""")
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
        """{"jsonrpc":"2.0","id":1,"result":{"source":"a","flags":"","dialect":{"name":"javascript"},"unitMode":"utf16","usage":"match","status":"safe","complexity":{"type":"safe","summary":"safe","isFuzz":false},"upperBound":null,"refutedAttacks":[],"checker":"automaton"}}""",
        """{"jsonrpc":"2.0","id":2,"result":{"source":"(a|b|aba)*$","flags":"","dialect":{"name":"perl","utf8":true,"source":"literal"},"unitMode":null,"usage":null,"status":"unknown","error":{"kind":"cancel"},"upperBound":null,"refutedAttacks":[],"checker":null}}""",
        """{"jsonrpc":"2.0","id":3,"result":{"source":"(a|b|aba)*$","flags":"","dialect":{"name":"perl","utf8":true,"source":"literal"},"unitMode":null,"usage":null,"status":"unknown","error":{"kind":"cancel"},"upperBound":null,"refutedAttacks":[],"checker":null}}""",
        """{"jsonrpc":"2.0","id":3,"result":{"source":"a","flags":"","dialect":{"name":"javascript"},"unitMode":"utf16","usage":"match","status":"safe","complexity":{"type":"safe","summary":"safe","isFuzz":false},"upperBound":null,"refutedAttacks":[],"checker":"automaton"}}""",
        """{"jsonrpc":"2.0","id":4,"result":{"source":"a","flags":"","dialect":{"name":"javascript"},"unitMode":"utf16","usage":"match","status":"safe","complexity":{"type":"safe","summary":"safe","isFuzz":false},"upperBound":null,"refutedAttacks":[],"checker":"automaton"}}""",
        """{"jsonrpc":"2.0","id":5,"result":{"source":"(a|b|aba)*$","flags":"","dialect":{"name":"perl","utf8":true,"source":"literal"},"unitMode":null,"usage":null,"status":"unknown","error":{"kind":"cancel"},"upperBound":null,"refutedAttacks":[],"checker":null}}""",
        """{"jsonrpc":"2.0","method":"log","params":{"id":4,"message":"automaton: constant pattern"}}""",
        """{"jsonrpc":"2.0","method":"log","params":{"id":4,"message":"parse: finish\n  pattern: /a/"}}""",
        """{"jsonrpc":"2.0","method":"log","params":{"id":4,"message":"parse: start"}}"""
      )
    )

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
        """{"jsonrpc":"2.0","id":0,"result":{"source":[55296],"flags":"","dialect":{"name":"javascript"},"unitMode":"utf16","usage":"match","status":"safe","complexity":{"type":"safe","summary":"safe","isFuzz":false},"upperBound":null,"refutedAttacks":[],"checker":"automaton"}}"""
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
