package codes.quine.labs.recheck
package repair

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.diagnostics.Diagnostics
import codes.quine.labs.recheck.diagnostics.LoneSurrogate
import codes.quine.labs.recheck.exception.InvalidRegExpException
import codes.quine.labs.recheck.exception.TimeoutException
import codes.quine.labs.recheck.exception.UnexpectedException
import codes.quine.labs.recheck.exception.UnsupportedException
import codes.quine.labs.recheck.parameters.Parameters
import codes.quine.labs.recheck.repair.RepairSearch.Result
import codes.quine.labs.recheck.repair.edit.NodeWriter
import codes.quine.labs.recheck.repair.edit.isCaseCommand
import codes.quine.labs.resyntax.ast.FlagSet
import codes.quine.labs.resyntax.ast.Green
import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.SourceLocation
import codes.quine.labs.resyntax.ast.SyntaxNode
import codes.quine.labs.resyntax.charset.UnitMode
import codes.quine.labs.resyntax.dialect.Dialect
import codes.quine.labs.resyntax.dialect.UsageKind
import codes.quine.labs.resyntax.ir.IRPattern
import codes.quine.labs.resyntax.ir.build.IRBuildResult
import codes.quine.labs.resyntax.parser.ParseResult
import codes.quine.labs.resyntax.printer.Printer

/** Repair repairs a vulnerable pattern into a safe one that extracts the same, as [[ReDoS.repair]] tells. */
private[recheck] object Repair:

  /** Returns the result of the search that keeps what `keep` tells, or of the first safe one that keeps less without a
    * safe one.
    */
  def run(source: String, flags: String, params: Parameters, keep: Keep)(using ctx: Context): Rx =
    val dialect = Diagnostics.Dialect.from(params.dialect)
    val original = Pattern.parse(source, flags, params.dialect)
    val cache = RepairCache(params)

    def search(captures: Seq[Int]): Result = RepairSearch(original, captures, params, cache).run()

    val requested = keep.captureIndices(original.ir)
    // The captures often tell more than the range of the match, so they are kept without it first.
    val fewer = (requested.filter(_ != 0) +: Seq(Keep.MatchRange, Keep.Match).map(_.captureIndices(original.ir)))
      .filter(_.size < requested.size)
      .distinct

    // A search keeping fewer captures is the result only if it is safe, and the time running out there keeps the earlier
    // repair, if any.
    def safe(captures: Seq[Int], earlier: Result): Option[(Seq[Int], Result)] =
      ctx.log(s"repair: keep ${captures.mkString("[", ", ", "]")}")
      try Some(search(captures)).filter(_.isSafe).map((captures, _))
      catch case _: TimeoutException if earlier != Result.NotFound => None

    val first = (requested, search(requested))
    // The search keeping the least comes first, since the others find nothing safe if it does not.
    val (kept, found) =
      if first._2.isSafe || fewer.isEmpty then first
      else
        safe(fewer.last, first._2).fold(first): least =>
          fewer.init.iterator.flatMap(safe(_, least._2)).nextOption().getOrElse(least)
    found match
      case Result.Safe     => Rx.Safe(source, flags, dialect)
      case Result.NotFound =>
        // The time may have run out in a search keeping fewer captures, whose unsafe result is not taken.
        ctx.interrupt(Rx.Unknown(source, flags, dialect, None))
      case Result.Repaired(repaired, _, complexity, comparison) =>
        val isTimeout = ctx.isOverdue
        if isTimeout then ctx.log("repair: timeout")
        val unitMode = original.ir.unitMode
        // An edit may split a surrogate pair of the source, whose halves are two characters in `UTF16`.
        val edits = if unitMode == UnitMode.UTF16 then escaped(source, repaired) else repaired.edits
        Rx.Repaired(
          source,
          flags,
          dialect,
          unitMode,
          original.usage,
          edits.foldLeft(source)((s, edit) => edit(s)),
          edits,
          complexity,
          requested,
          kept,
          comparison,
          isTimeout
        )

  /** Returns the edits of the repaired pattern, the last of which also escapes the lone surrogates. */
  private def escaped(source: String, repaired: Pattern): Seq[Rx.Edit] =
    val escapes = LoneSurrogate.escapesOf(repaired.source).map((i, escape) => Rx.Change(i, i + 1, escape))
    if escapes.isEmpty then repaired.edits
    else
      val before = repaired.edits.init
      val last = Rx.Edit.compose(
        before.foldLeft(source)((s, edit) => edit(s)),
        Seq(repaired.edits.last, Rx.Edit(escapes))
      )
      before :+ last

  /** Pattern is a pattern parsed in the dialect, with its syntax tree for the edits and its IR for the checks, and the
    * pattern that an edit makes it from with the edited tree, if any.
    *
    * The source, the flags and the dialect decide what it matches, so the equality of patterns compares only them.
    */
  final case class Pattern(source: String, flags: String, dialect: Dialect)(
      val flagSet: FlagSet,
      val parsed: ParseResult,
      val ir: IRPattern,
      val usage: UsageKind,
      origin: Option[(Pattern, NodeData)]
  ):

    /** The edits that make the source in turn from the one of the pattern that no edit makes. */
    def edits: Seq[Rx.Edit] =
      origin.fold(Seq.empty)((pattern, node) => pattern.edits :+ ChangeFinder.find(pattern.parsed.root.green, node))

    /** The IR of the pattern with a repeated search, unless the usage already repeats it or matches only at a position.
      */
    def repeated: Option[IRPattern] =
      Option.when(!ir.anchored && ir.matchLoop.isEmpty):
        PatternParser.buildIR(parsed, flagSet, dialect.withMatchLoop).ir

    private def features: RepairFeatureSet = RepairFeatureSet.from(dialect, flagSet, parsed.unitMode)

    /** Lists the candidates around the spots, which keep the captures of `kept`. */
    def candidates(spots: Set[SourceLocation], kept: Set[Int]): Seq[Candidate] =
      new CandidateFinder(parsed.root, ir, features, kept).find(spots)

    /** Returns the pattern of an edited tree of this pattern, or `None` if the parser does not support it.
      *
      * The quotes (e.g. `\Q.\E`) stay if the edit does not change what they quote, or else the characters in them are
      * escaped.
      */
    def edited(node: NodeData)(using ctx: Context): Option[Pattern] =
      if !hasCaseCommand(parsed.root.green) then
        try parseEdited(node)
        catch
          // An edited tree is printed as a valid pattern, though the parser may not support it.
          // $COVERAGE-OFF$
          case ex: InvalidRegExpException =>
            throw new UnexpectedException(s"an edit makes an invalid pattern: ${ex.getMessage}")
          // $COVERAGE-ON$
      else
        def unquoted(escapesBlanks: Boolean): NodeData =
          NodeWriter(features).unquoted(SyntaxNode.root(node), escapesBlanks)

        LazyList(() => node, () => unquoted(false), () => unquoted(true))
          .map(_())
          .flatMap: node =>
            // The source is invalid or another pattern if an edit moves a character out of its quote.
            try parseEdited(node).filter(_.parsed.root.green == node)
            catch case _: InvalidRegExpException => None
          .headOption

    private def parseEdited(node: NodeData)(using ctx: Context): Option[Pattern] =
      try Some(Pattern.parse(Printer.print(node), flags, dialect, Some((this, node))))
      catch case _: UnsupportedException => None

    private def hasCaseCommand(green: Green): Boolean =
      green.text.elements.exists(_.isCaseCommand) || green.children.exists(hasCaseCommand)

  object Pattern:

    /** Parses the source, throwing the exceptions of [[PatternParser]]. */
    def parse(source: String, flags: String, dialect: Dialect, origin: Option[(Pattern, NodeData)] = None)(using
        ctx: Context
    ): Pattern =
      val (flagSet, parsed, IRBuildResult(ir, usage)) = PatternParser.parse(source, flags, dialect)
      Pattern(source, flags, dialect)(flagSet, parsed, ir, usage, origin)
