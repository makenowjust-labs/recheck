package codes.quine.labs.recheck
package repair

import scala.collection.mutable

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.repair.ExampleInput.Alphanumeric
import codes.quine.labs.recheck.repair.ExampleInput.MaxInputs
import codes.quine.labs.recheck.repair.ExampleInput.MaxLength
import codes.quine.labs.recheck.repair.ExampleInput.Word
import codes.quine.labs.recheck.repair.ExampleInput.characterOf
import codes.quine.labs.recheck.repair.ExampleInput.inTurn
import codes.quine.labs.recheck.repair.StructuralInputBuilder.*
import codes.quine.labs.resyntax.charset.Alphabet
import codes.quine.labs.resyntax.charset.CharSet
import codes.quine.labs.resyntax.charset.UChar
import codes.quine.labs.resyntax.charset.UString
import codes.quine.labs.resyntax.ir.IRNode
import codes.quine.labs.resyntax.ir.IRNodeData.*
import codes.quine.labs.resyntax.ir.IRPattern
import codes.quine.labs.resyntax.ir.IRQuantifier

/** StructuralInputBuilder makes the pieces of the inputs following the structure of a pattern from the characters,
  * where the first input skips what can iterate zero times with `skipsOptional`.
  */
private[repair] final class StructuralInputBuilder(characters: Seq[UChar], skipsOptional: Boolean)(using ctx: Context):

  /** Returns the inputs of the node, the default one first, where `after` is the items after the node, and `isStart` is
    * whether nothing is read before.
    */
  def inputsOf(node: IRNode, after: List[IRNode], isStart: Boolean): Seq[Vector[Piece]] = ctx.interrupt:
    val inputs: Iterator[Vector[Piece]] = node.data match
      case Chars(set)   => characters.iterator.filter(set.contains).map(c => Vector(Piece.Char(c)))
      case Strings(set) =>
        (characters.iterator.filter(set.chars.contains).map(UString(_)) ++ set.strings).map: string =>
          string.iterator.map(Piece.Char(_)).toVector
      case Sequence(ns)    => ofSequence(ns, after, isStart)
      case Disjunction(ns) =>
        val alternatives = together(ns.iterator.map(inputsOf(_, after, isStart))).toVector
        inTurn(alternatives).map((i, j) => alternatives(i)(j))
      case Conditional(_, yes, no) => Iterator(yes, no).flatMap(inputsOf(_, after, isStart))
      case Capture(i, _, n)        => inputsOf(n, after, isStart).iterator.map(Piece.Begin(i) +: _ :+ Piece.End(i))
      case Atomic(n)               => inputsOf(n, after, isStart).iterator
      case Repeat(n, q)            => ofRepetition(n, q, after, isStart)
      // What a positive look-ahead reads may come after it.
      case LookAhead(false, n) => inputsOf(n, Nil, isStart).iterator ++ Iterator(Vector.empty)
      // What a positive look-behind reads is before a match at the start, and else the items before it may read it.
      case LookBehind(false, n, _) =>
        val inputs = inputsOf(n, Nil, isStart)
        (if isStart then inputs :+ Vector.empty else Vector.empty +: inputs).iterator
      case BackReference(indices, _, _) => Iterator(Vector(Piece.Reference(indices)))
      case _                            => Iterator(Vector.empty)
    limited(inputs, MaxTotalSize)

  private def ofSequence(ns: Seq[IRNode], after: List[IRNode], isStart: Boolean): Iterator[Vector[Piece]] =
    val start = ns.indexWhere(!_.canMatchEmpty)
    val all = ns.iterator.zipWithIndex.map: (n, i) =>
      val inputs = inputsOf(n, ns.drop(i + 1).toList ++ after, isStart && (start < 0 || i <= start))
      // The usual characters of a repetition are the word ones, or every one without them (e.g. of ` *`). An item
      // that may not start with all of them is a delimiter (e.g. `["']` after `[^"]+`).
      val before = Option
        .when(i > 0)(ns(i - 1))
        .flatMap(lastRepetition)
        .map(starts)
        .map(set => (set, set.intersect(Word)))
        .collect { case (set, words) if words.subsetOf(starts(n)) => if words.isEmpty then set else words }

      def isRead(input: Vector[Piece]): Boolean = before.exists(set => firstOf(input).exists(set.contains))

      if inputs.headOption.exists(isRead) then inputs else inputs.filterNot(isRead)

    // Stops at an item without inputs, or when even the shortest ones are too long together.
    var shortest = 0
    val items = together(all)
      .takeWhile: item =>
        shortest += item.map(_.size).minOption.getOrElse(0)
        item.nonEmpty && shortest <= MaxLength
      .toVector
    if items.size < ns.size then Iterator.empty
    else
      val default = items.map(_.head)
      val size = default.map(_.size).sum

      def replaced(i: Int, input: Vector[Piece]): Option[Vector[Piece]] = ctx.interrupt:
        Option.when(size - default(i).size + input.size <= MaxLength):
          default.updated(i, input).flatten.toVector

      // The first one of each item is the default.
      val varied = inTurn(items).drop(items.size).flatMap((i, j) => replaced(i, items(i)(j)))
      val again = ns.iterator.zipWithIndex.flatMap: (n, i) =>
        characterRepetition(n).toSeq.flatMap: (set, min) =>
          wordsAgain(default.take(i).flatten, default.drop(i + 1).flatten, set, min)
            .flatMap(word => replaced(i, read(n, word)))
      // Look-aheads read from the same position, so what they read is in any order.
      val lookAheads = ns.indices.filter(ns(_).data.isInstanceOf[LookAhead])
      val reversed = Option.when(lookAheads.size > 1):
        lookAheads
          .zip(lookAheads.reverse)
          .foldLeft(default) { case (inputs, (i, j)) => inputs.updated(i, default(j)) }
          .flatten
          .toVector
      Iterator(default.flatten.toVector) ++ varied ++ again ++ reversed

  private def ofRepetition(
      n: IRNode,
      q: IRQuantifier,
      after: List[IRNode],
      isStart: Boolean
  ): Iterator[Vector[Piece]] =
    val (min, max) = rangeOf(q)
    val all = inputsOf(n, Nil, isStart)
    // A set having the usual character of the repetition is not a delimiter (e.g. `[^ ]` after `.*`).
    val usual = all.flatMap(firstOf).minByOption(!Word.contains(_))
    val stop = if max > 1 then delimiter(after).filterNot(set => usual.exists(set.contains)) else None
    val bodies = all.filterNot(body => stop.exists(set => firstOf(body).exists(set.contains)))
    // One iteration does not tell a repetition from its body.
    val default = if min == 0 && skipsOptional then 0 else min.max(2).min(max)

    // Reads the bodies in turn, or the first one again after all of them without `inTurn`.
    def iterate(count: Int, bodies: Seq[Vector[Piece]], inTurn: Boolean = true): Option[Vector[Piece]] =
      val size = bodies.map(_.size).max
      if size == 0 then Some(Vector.empty)
      else
        Option.when(count.toLong * size <= MaxLength):
          Vector.tabulate(count)(i => bodies(if inTurn || i < bodies.size then i % bodies.size else 0)).flatten

    if bodies.isEmpty then Option.when(min == 0)(Vector.empty).iterator
    else
      val many = Iterations.max(min).min(max)
      // An odd count of the bodies in turn ends with the first one (e.g. `a a a`).
      val turns = Option(5.max(min | 1)).filter(_ <= max)
      Iterator(default, min, (min + 1).min(max), many).distinct.flatMap(iterate(_, bodies.take(1))) ++
        iterate(many, bodies) ++
        bodies.iterator
          .drop(1)
          .flatMap: body =>
            iterate(min.max(2).min(max), Seq(body)) ++
              iterate(many, Seq(bodies.head, body), inTurn = false) ++
              turns.flatMap(iterate(_, Seq(bodies.head, body)))

  /** Takes the inputs up to the total size, but the first one at least. */
  private def limited(inputs: Iterator[Vector[Piece]], maxTotalSize: Int): Seq[Vector[Piece]] =
    var total = 0
    inputs
      .filter(_.size <= MaxLength)
      .take(MaxInputs)
      .takeWhile: input =>
        val isTaken = total == 0 || total < maxTotalSize
        total += input.size
        isTaken
      .toVector

  /** Takes the inputs of each of the nodes, which are within the total size together. */
  private def together(inputs: Iterator[Seq[Vector[Piece]]]): Iterator[Seq[Vector[Piece]]] =
    var rest = MaxTotalSize
    inputs.map: item =>
      val taken = limited(item.iterator, rest)
      rest -= taken.map(_.size).sum
      taken

private[repair] object StructuralInputBuilder:

  /** The total size at most of the inputs made for the items of a node, but the first one of each item. */
  val MaxTotalSize = 500000

  /** The iterations of a repetition that tell it from a bounded one. */
  val Iterations = 10

  /** Input is an input following the structure of a pattern, where it is unclear which part reads what if it is not
    * `isClear`.
    */
  final case class Input(string: UString, isClear: Boolean)

  /** Piece is a part of an input following the structure of a pattern. */
  private[repair] enum Piece:
    case Char(value: UChar)
    case Begin(index: Int)
    case End(index: Int)
    case Reference(indices: Seq[Int])

    /** The words before a repetition that it reads again, after which it is unclear which ones the items read. */
    case Again

  /** Returns the inputs following the structure of the pattern: the one that takes the first alternatives, and the ones
    * that differ from it in an alternative, a character, the iterations of a repetition or the order of look-aheads,
    * with the ones around them.
    *
    * It is unclear which part of the pattern reads a character only where a repetition reads the words before it again
    * (e.g. `foo foo bar` of `foo .*bar`): an iteration of a repetition does not start with the character that ends it
    * (e.g. `>` in `<(.*)>`), and an item after a repetition does not start with a usual character of the repetition if
    * the first input does not (e.g. ` ` of `.` in ` *(.+)`), unless it is a delimiter.
    */
  def build(ir: IRPattern)(using ctx: Context): Seq[Input] =
    val sets = ir.node.collect { case Chars(set) => set }
    // The letters and digits come first, and then the characters in fewer sets, which are not of the delimiters.
    val characters = Alphabet
      // The word boundaries are not character sets, but tell the word characters.
      .refine(ir.unitMode, sets :+ Word)
      .atoms
      .sortBy(atom => (atom.intersect(Alphanumeric).isEmpty, sets.count(atom.subsetOf(_))))
      .map(characterOf)

    val (letters, symbols) = characters.partition(Word.contains)
    // The letters do not make the word boundaries that the pattern may have in a row.
    val ways = Seq((characters, false), (characters, true), (symbols ++ letters, false))
      .map(StructuralInputBuilder(_, _).inputsOf(ir.node, Nil, isStart = true))
    val inputs = inTurn(ways)
      .map((i, j) => ways(i)(j))
      .map(pieces => Input(resolve(pieces), !pieces.contains(Piece.Again)))
      .distinct
      .toSeq
    val other = UString.from(characters.take(1))
    val around = inputs.iterator.flatMap: input =>
      val string = input.string
      Seq(string ++ other, other ++ string, string.slice(0, (string.length - 1).max(0))).map(Input(_, input.isClear))
    (inputs.iterator ++ around).distinct.filter(_.string.length <= MaxLength).take(MaxInputs).toSeq

  /** Returns the string of the pieces, where a reference reads the last capture that is set. */
  private def resolve(pieces: Seq[Piece]): UString =
    val string = mutable.ArrayBuffer.empty[UChar]
    val begins = mutable.Map.empty[Int, Int]
    val captures = mutable.Map.empty[Int, Seq[UChar]]
    pieces.foreach:
      case Piece.Char(c)            => string.addOne(c)
      case Piece.Begin(i)           => begins(i) = string.size
      case Piece.End(i)             => captures(i) = string.slice(begins(i), string.size).toSeq
      case Piece.Again              => ()
      case Piece.Reference(indices) =>
        if string.size <= MaxLength then string.addAll(indices.flatMap(captures.get).headOption.getOrElse(Seq.empty))
    UString.from(string)

  private def firstOf(input: Seq[Piece]): Option[UChar] = input.collectFirst { case Piece.Char(c) => c }

  /** Returns the string of the pieces before a repetition of at least `min` characters of the set, and the parts of it
    * whose rest the pieces after it start with (e.g. `foo` of `foo ` before ` bar`), if the repetition reads them
    * without the character that ends it.
    */
  private def wordsAgain(before: Seq[Piece], after: Seq[Piece], set: CharSet, min: Int): Seq[Seq[UChar]] =
    def charactersOf(pieces: Seq[Piece]): Vector[UChar] = pieces.collect { case Piece.Char(c) => c }.toVector
    val (word, rest) = (charactersOf(before), charactersOf(after))
    val read = word.takeWhile(c => set.contains(c) && !rest.headOption.contains(c)).size
    (read to min.max(1) by -1)
      .filter(size => rest.startsWith(word.iterator.drop(size)))
      .map(word.take)

  /** Returns the set and the minimum of the node if it is an unbounded repetition of characters, out of the captures.
    */
  private def characterRepetition(node: IRNode): Option[(CharSet, Int)] = node.data match
    case Repeat(IRNode(Chars(set), _), IRQuantifier.Unbounded(min, _)) => Some((set, min))
    case Capture(_, _, n)                                              => characterRepetition(n)
    case _                                                             => None

  /** Returns the pieces of the [[characterRepetition]] reading the string. */
  private def read(node: IRNode, string: Seq[UChar]): Vector[Piece] = node.data match
    case Capture(i, _, n) => Piece.Begin(i) +: read(n, string) :+ Piece.End(i)
    case _                => Piece.Again +: string.map(Piece.Char(_)).toVector

  private def rangeOf(q: IRQuantifier): (Int, Int) = q match
    case IRQuantifier.Exact(n)             => (n, n)
    case IRQuantifier.Bounded(min, max, _) => (min, max)
    case IRQuantifier.Unbounded(min, _)    => (min, Int.MaxValue)

  private def isRepetition(node: IRNode): Boolean = node.data match
    case Repeat(_, _: IRQuantifier.Exact) => false
    case Repeat(_, q)                     => rangeOf(q)._2 > 1
    case _                                => false

  /** Returns the body of the repetition that the node ends with, if any. */
  private def lastRepetition(node: IRNode): Option[IRNode] = node.data match
    case Repeat(n, _) if isRepetition(node) => Some(n)
    case Sequence(ns)                       => ns.lastOption.flatMap(lastRepetition)
    case Capture(_, _, n)                   => lastRepetition(n)
    case Atomic(n)                          => lastRepetition(n)
    case _                                  => None

  /** Returns the character set that ends a repetition before the items, if it does alone, over the repetitions of
    * spaces and symbols that may be empty (e.g. `,` of `(.+)\s*,\s*`).
    */
  private def delimiter(after: List[IRNode]): Option[CharSet] = after match
    case next :: rest if isRepetition(next) && next.canMatchEmpty && starts(next).intersect(Word).isEmpty =>
      delimiter(rest)
    case IRNode(Chars(set), _) :: Nil                                                   => Some(set)
    case IRNode(Chars(set), _) :: next :: _ if isRepetition(next) && next.canMatchEmpty => Some(set)
    case _                                                                              => None

  /** Returns the characters that the node may start with. */
  private def starts(node: IRNode): CharSet = node.data match
    case Chars(set)   => set
    case Strings(set) =>
      CharSet.union(set.chars +: set.strings.toSeq.filter(_.nonEmpty).map(s => CharSet.single(s(0))))
    case Sequence(ns) =>
      val (empty, rest) = ns.span(_.canMatchEmpty)
      CharSet.union((empty ++ rest.take(1)).map(starts))
    case _: (LookAhead | LookBehind | NonAtomicLookAhead | NonAtomicLookBehind) => CharSet.empty
    case _ => CharSet.union(node.children.map(starts))
