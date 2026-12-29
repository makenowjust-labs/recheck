package codes.quine.labs.recheck
package repair

import scala.collection.mutable

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.parameters.Parameters
import codes.quine.labs.recheck.repair.ExampleInput.MaxInputs
import codes.quine.labs.recheck.vm.Interpreter
import codes.quine.labs.recheck.vm.ProgramBuilder
import codes.quine.labs.resyntax.charset.UString
import codes.quine.labs.resyntax.ir.IRAssertKind
import codes.quine.labs.resyntax.ir.IRNode
import codes.quine.labs.resyntax.ir.IRNodeData
import codes.quine.labs.resyntax.ir.IRPattern

/** ExampleSet is the inputs with what the original pattern extracts from them, every one of which a repair keeps.
  *
  * `captures` are the indices of the captures to keep in the original pattern.
  */
private[repair] final class ExampleSet(val captures: Seq[Int], val examples: Seq[ExampleSet.Example]):

  private lazy val (followed, others) = examples.partition(_.isFollowed)

  /** The examples that the latest patterns do not keep, which come first as the next patterns often do not either. */
  private var rejecting = Seq.empty[ExampleSet.Example]

  /** Tests whether the pattern extracts the same from every example but the ones for [[areKeptAfterMatch]], where
    * `indices` are the indices of [[captures]] in it.
    */
  def areKept(extractor: ExampleSet.Extractor, indices: Seq[Int]): Boolean =
    areKept(rejecting.filterNot(_.isFollowed).iterator ++ others, extractor, indices)

  /** Tests the examples that go on after a match as [[areKept]] does, which are many but tell few patterns more. */
  def areKeptAfterMatch(extractor: ExampleSet.Extractor, indices: Seq[Int]): Boolean =
    areKept(rejecting.filter(_.isFollowed).iterator ++ followed, extractor, indices)

  private def areKept(
      examples: Iterator[ExampleSet.Example],
      extractor: ExampleSet.Extractor,
      indices: Seq[Int]
  ): Boolean =
    val rejected = examples.find: e =>
      // Only the range of the match depends on the later matches.
      val extraction = if indices.contains(0) then extractor.all(e.input) else extractor.first(e.input)
      !extraction.exists(_.isSame(e.expected, if e.isClear then indices.zip(captures) else Seq.empty))
    rejecting = (rejected ++: rejecting).distinct.take(ExampleSet.MaxRejecting)
    rejected.isEmpty

private[repair] object ExampleSet:

  /** The characteristic inputs at most that are run for the alternatives and the optional parts, over which no more of
    * them are tried.
    */
  val MaxTried = 40000

  /** The steps of the interpreter at most on an input. */
  val MaxSteps = 10000

  /** The examples at most that come first as the latest patterns do not keep them. */
  val MaxRejecting = 16

  /** Example is an input with what the original pattern extracts from it, where only whether it matches is to keep if
    * it is not `isClear`. It is `isFollowed` if it is another input that goes on after the match.
    */
  final case class Example(
      input: UString,
      expected: Extraction,
      isClear: Boolean = true,
      isFollowed: Boolean = false
  )

  /** Extraction is the ranges of the matches of a repeated search, and the captures of the first one, or of the last
    * one if the usage of the pattern repeats the search.
    */
  final case class Extraction(matches: Seq[(Int, Int)], captures: Option[Seq[Int]]):

    /** Tests whether both extract the same, where a pair of `indices` has the capture indices of this and `that`.
      *
      * Without the pair of the match, only whether they match is the same besides the captures.
      */
    def isSame(that: Extraction, indices: Seq[(Int, Int)]): Boolean =
      val isMatched =
        if indices.contains((0, 0)) then matches == that.matches else matches.isEmpty == that.matches.isEmpty
      isMatched && indices.forall((i, j) => rangeOf(i) == that.rangeOf(j))

    private def rangeOf(index: Int): Option[(Int, Int)] =
      captures.collect { case cs if cs(2 * index) >= 0 => (cs(2 * index), cs(2 * index + 1)) }

  /** ExtractionCache is what a pattern extracts from the inputs, by the first match or, with `true`, by all the
    * matches.
    */
  type ExtractionCache = mutable.Map[(UString, Boolean), Option[Extraction]]

  /** Extractor runs a pattern on the inputs that are not in `extractions`, and adds them to it, where `repeated` is the
    * pattern with a repeated search if there is one. What it extracts is `None` over [[MaxSteps]].
    */
  final class Extractor(
      ir: IRPattern,
      repeated: => Option[IRPattern],
      extractions: ExtractionCache = mutable.Map.empty
  )(using ctx: Context):

    private lazy val run = runner(ir)
    private lazy val runRepeated = repeated.map(runner(_))

    /** Extracts by the pattern alone. */
    def first(input: UString): Option[Extraction] =
      extractions.getOrElseUpdate((input, false), run(input).map(r => Extraction(r.matches, r.captures)))

    /** Extracts the matches of the repeated search if the pattern matches. */
    def all(input: UString): Option[Extraction] = first(input).flatMap: first =>
      if first.matches.isEmpty then Some(first)
      else
        extractions.getOrElseUpdate(
          (input, true),
          runRepeated.fold(Option(first))(_(input).map(r => first.copy(matches = r.matches)))
        )

  /** Returns the function that runs the pattern on an input, which returns `None` over [[MaxSteps]]. */
  private def runner(ir: IRPattern, recordsMarks: Boolean = false)(using
      ctx: Context
  ): UString => Option[Interpreter.Result] =
    val options = Interpreter.Options(limit = MaxSteps, accelerationHitRatio = Parameters.DefaultAccelerationHitRatio)
    val program = ProgramBuilder.build(ir, false, recordsMarks)
    input => Some(Interpreter.run(program, input, options)).filter(_.status != Interpreter.Status.Limit)

  /** Runs the pattern on the inputs following its structure, on the ones that it matches followed by themselves or one
    * of their characters, and on the ones of the characteristic samples that it does not match, where `repeated` is the
    * pattern with a repeated search, which programs may do with a pattern of one search (e.g. to replace every match).
    *
    * The characteristic inputs that it matches tell almost every pattern from it, though a repair may differ on an
    * unusual input. So they are examples only of the alternatives and the optional parts that it matches by on them,
    * but on none of the inputs following its structure (e.g. `(?=ab)\w\w` of `^(?:(?=ab)\w\w|z)$`).
    */
  def of(
      ir: IRPattern,
      repeated: Option[IRPattern],
      // Parameters:
      maxBackReferenceStrings: Int,
      maxDFASize: Int,
      maxNFASize: Int
  )(using ctx: Context): Seq[Example] =
    val extractor = Extractor(ir, repeated)

    def run(inputs: Seq[UString]): Seq[Example] = inputs.flatMap(input => extractor.all(input).map(Example(input, _)))

    var tried = 0

    def characteristicExamples(node: IRNode): Seq[Example] =
      val search = ir.copy(node = node, matchLoop = None)
      val (begin, end) = (IRNodeData.Assert(IRAssertKind.TextBegin), IRNodeData.Assert(IRAssertKind.TextEnd))
      val whole = IRNode(IRNodeData.Sequence(Seq(IRNode(begin), node, IRNode(end))))
      val inputs = Seq(search.copy(node = whole), search).map: ir =>
        CharacteristicSample.of(
          ir,
          maxBackReferenceStrings = maxBackReferenceStrings,
          maxDFASize = maxDFASize,
          maxNFASize = maxNFASize
        )
      // Finding that there is no DFA within the limits takes as long as many inputs.
      tried += inputs.map(_.fold(MaxInputs)(_.size)).sum
      run(inputs.flatten.flatten.distinct)

    val structural = StructuralInputBuilder
      .build(ir)
      .flatMap: input =>
        extractor.all(input.string).map(Example(input.string, _, input.isClear))

    val marked = MarkedPattern.from(ir)
    val runMarked = runner(marked.ir, recordsMarks = true)

    // The indices of the branches that the match on the input of the example goes through.
    def taken(example: Example): Set[Int] =
      val marks = if example.expected.matches.isEmpty then None else runMarked(example.input).map(_.marks)
      marks.fold(Set.empty)(MarkedPattern.branchesOf)

    val covered = structural.iterator.flatMap(taken).toSet
    val missed = marked.branches.indices.iterator
      .filterNot(covered.contains)
      .takeWhile(_ => tried < MaxTried)
      .map(i => characteristicExamples(marked.branches(i)()).filter(taken(_).contains(i)))
      .toVector
    val sample = characteristicExamples(ir.node).filter(_.expected.matches.isEmpty) ++
      ExampleInput.inTurn(missed).take(MaxInputs).map((i, j) => missed(i)(j))
    // The look-aheads of a repair may read after a match, where it is unclear which end is right if the match goes on.
    val matched = if ir.needsSigmaStarAtEnd then structural else Seq.empty
    val followed = matched.iterator
      .collect { case Example(input, Extraction(first +: _, _), true, _) => (input, first) }
      .flatMap: (input, first) =>
        val rests = input +: input.iterator.distinct.map(UString(_)).toSeq
        run(rests.map(input ++ _)).filter(_.expected.matches.headOption.contains(first))
      .take(MaxInputs)
      .map(_.copy(isFollowed = true))
    (structural ++ followed ++ sample).distinct
