package codes.quine.labs.recheck.cli

import java.io.InputStreamReader
import java.nio.charset.StandardCharsets

import cats.syntax.apply.*
import cats.syntax.semigroupk.*
import com.monovore.decline.Command
import com.monovore.decline.Opts
import io.circe.syntax.*

import codes.quine.labs.recheck.ReDoS
import codes.quine.labs.recheck.cli.Main.BatchAction
import codes.quine.labs.recheck.cli.Main.CheckAction
import codes.quine.labs.recheck.cli.Main.RepairAction
import codes.quine.labs.recheck.cli.Main.command
import codes.quine.labs.recheck.codec.given
import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.diagnostics.Diagnostics
import codes.quine.labs.recheck.diagnostics.LoneSurrogate
import codes.quine.labs.recheck.parameters.Parameters
import codes.quine.labs.recheck.repair.Keep
import codes.quine.labs.recheck.repair.Rx

/** Main provides the entrypoint of `recheck` command. */
object Main:

  /** Action is a subcommand of `recheck` command. */
  sealed abstract class Action extends Product with Serializable

  /** BatchAction holds `recheck batch` subcommand parameters. */
  final case class BatchAction(threadSize: Int) extends Action

  /** CheckAction holds `recheck check` subcommand parameters. */
  final case class CheckAction(pattern: InputPattern, params: Parameters, json: Boolean) extends Action

  /** RepairAction holds `recheck repair` subcommand parameters. */
  final case class RepairAction(pattern: InputPattern, params: Parameters, keep: Keep, json: Boolean) extends Action

  /** A command-line definition of `recheck`. */
  def command: Command[Action] =
    Command(name = "recheck", header = "Checks ReDoS vulnerability on the given RegExp pattern"):
      val logger = Opts
        .flag(long = "verbose", short = "v", help = "Enable logging to the standard error.")
        .orFalse
        .map:
          case true =>
            Some[Context.Logger] { message =>
              Console.err.println(s"[${Platform.now()}] ${LoneSurrogate.escape(message)}")
            }
          case false => None
      val params = ParametersOption(logger)

      val pattern = Opts.argument[InputPattern](metavar = "pattern")
      val json = Opts.flag(long = "json", help = "Show the diagnostics in JSON.").orFalse
      val check: Opts[Action] = (pattern, params, json).mapN(CheckAction(_, _, _))

      val agent: Opts[Action] = Opts.subcommand(name = "agent", help = "Starts the batch mode."):
        val threadSize = Opts
          .option[Int](long = "thread-size", short = "t", help = "A number of thread for processing")
          .withDefault(sys.runtime.availableProcessors())

        threadSize.map(BatchAction.apply)

      val repair: Opts[Action] =
        Opts.subcommand(name = "repair", help = "Repairs the given RegExp pattern to a better one."):
          val keep = Opts
            .option[String](
              long = "keep",
              help =
                "What the repair keeps of the matches: all (default), named, match-range, match, or capture numbers " +
                  "and names separated by commas."
            )
            .map: value =>
              def refs = value.split(",").toSeq.map(_.trim).map(r => r.toIntOption.getOrElse[Int | String](r))
              Keep.fromName(value).getOrElse(Keep.Captures(refs))
            .withDefault(Keep.All)
          val json = Opts.flag(long = "json", help = "Show the result in JSON.").orFalse
          (pattern, params, keep, json).mapN(RepairAction(_, _, _, _))

      agent <+> repair <+> check

  // $COVERAGE-OFF$
  /** An entrypoint of `recheck` command. */
  def main(args: Array[String]): Unit =
    // It reads the standard input as UTF-8 to be independent of the platform's default charset (#1910).
    Console.withIn(new InputStreamReader(System.in, StandardCharsets.UTF_8)):
      new Main().run(Platform.arguments(args))
  // $COVERAGE-ON$

class Main:

  // $COVERAGE-OFF$
  def exit(exitCode: Int): Unit = sys.exit(exitCode)
  // $COVERAGE-ON$

  def run(args: Array[String]): Unit = command.parse(args.toSeq, sys.env) match
    case Left(help) =>
      Console.err.println(help.toString)
      exit(2)

    case Right(action: CheckAction) =>
      val diagnostics = ReDoS.check(action.pattern.source, action.pattern.flags, action.params)
      Console.out.println(if action.json then diagnostics.asJson.noSpaces else diagnostics.toString)
      diagnostics match
        case _: Diagnostics.Safe                                => () // skip
        case _: Diagnostics.Vulnerable | _: Diagnostics.Unknown => exit(1)

    case Right(action: RepairAction) =>
      val rx = ReDoS.repair(action.pattern.source, action.pattern.flags, action.params, action.keep)
      Console.out.println(if action.json then rx.asJson.noSpaces else rx.toString)
      rx match
        case _: Rx.Safe | _: Rx.Repaired => () // skip
        case _: Rx.Unknown               => exit(1)

    case Right(action: BatchAction) =>
      new AgentCommand(action.threadSize).run()
