package codes.quine.labs.recheck

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.exception.InvalidRegExpException
import codes.quine.labs.recheck.exception.UnsupportedException
import codes.quine.labs.resyntax.ast.FlagSet
import codes.quine.labs.resyntax.ast.FlagSetException
import codes.quine.labs.resyntax.dialect.Dialect
import codes.quine.labs.resyntax.ir.build.IRBuildResult
import codes.quine.labs.resyntax.ir.build.IRBuilder
import codes.quine.labs.resyntax.ir.build.IRBuildingException
import codes.quine.labs.resyntax.ir.build.MultiFoldingLimitException
import codes.quine.labs.resyntax.parser.NestingLimitException
import codes.quine.labs.resyntax.parser.ParseResult
import codes.quine.labs.resyntax.parser.Parser
import codes.quine.labs.resyntax.parser.ParsingException
import codes.quine.labs.resyntax.parser.SplitCharacterException

/** PatternParser parses patterns, and throws the exceptions of the checker.
  *
  * It throws [[InvalidRegExpException]] on an invalid pattern, and [[UnsupportedException]] on a pattern nested too
  * deeply, with a character split across nodes, or with too many multi-character case foldings in a literal.
  */
private[recheck] object PatternParser:

  /** Parses the source into its flags, its syntax tree, and its IR with the resolved usage. */
  def parse(source: String, flags: String, dialect: Dialect)(using
      ctx: Context
  ): (FlagSet, ParseResult, IRBuildResult) =
    ctx.log("parse: start")
    val flagSet = ctx.interrupt(parseFlags(flags, dialect))
    val parsed = ctx.interrupt(parseSource(source, flagSet, dialect))
    val built = ctx.interrupt(buildIR(parsed, flagSet, dialect))
    ctx.log(s"parse: finish\n  pattern: /$source/$flags")
    (flagSet, parsed, built)

  private def parseFlags(flags: String, dialect: Dialect): FlagSet =
    try FlagSet.parse(flags, dialect)
    catch case ex: FlagSetException => throw new InvalidRegExpException(ex.getMessage)

  private def parseSource(source: String, flagSet: FlagSet, dialect: Dialect): ParseResult =
    try Parser.parse(source, flagSet, dialect)
    catch
      case ex: ParsingException        => throw new InvalidRegExpException(ex.getMessage)
      case ex: NestingLimitException   => throw new UnsupportedException(ex.getMessage)
      case ex: SplitCharacterException => throw new UnsupportedException(ex.getMessage)

  /** Builds the IR of a parsed pattern with the resolved usage. */
  def buildIR(result: ParseResult, flagSet: FlagSet, dialect: Dialect): IRBuildResult =
    try IRBuilder.build(result, flagSet, dialect)
    catch
      case ex: IRBuildingException        => throw new InvalidRegExpException(ex.getMessage)
      case ex: MultiFoldingLimitException => throw new UnsupportedException(ex.getMessage)
