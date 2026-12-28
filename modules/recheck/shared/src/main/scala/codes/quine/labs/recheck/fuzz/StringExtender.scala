package codes.quine.labs.recheck
package fuzz

import scala.annotation.tailrec
import scala.collection.mutable

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.fuzz.FString.FChar

/** StringExtender extends strings by adding characters while their steps increase, for the patterns whose parts need
  * separate counts (e.g. `a` 21 times and `b` 22 times for `^(?:a|a){21}b{25}$`).
  */
private[fuzz] final class StringExtender(
    chars: Seq[FChar],
    stepsOf: IndexedSeq[FChar] => Long,
    // Parameters:
    limit: Int,
    maxIteration: Int
)(using ctx: Context):

  private type Chars = IndexedSeq[FChar]

  /** The reduced strings that [[extend]] started from. */
  private val started: mutable.Set[Chars] = mutable.Set.empty

  /** Extends the string to one whose steps reach the limit, or returns `None` if it finds none or it started from the
    * same string before.
    */
  def extend(str: Chars): Option[Chars] =
    if maxIteration <= 0 then return None
    val start = reduce(str, IndexedSeq.empty)
    if !started.add(start) then return None

    ctx.log(s"fuzz: extend ${FString(1, start)}")
    // The match may succeed without the last character, which takes few steps (e.g. on `b` for `(?:bb)*b$`).
    extendFrom(start, IndexedSeq.empty, str.takeRight(1), maxIteration)

  /** Extends the string before the suffix, which becomes `nextSuffix` once no addition increases the steps. */
  @tailrec
  private def extendFrom(str: Chars, suffix: Chars, nextSuffix: Chars, iteration: Int): Option[Chars] =
    if stepsOf(str ++ suffix) >= limit then Some(str ++ suffix)
    else if iteration <= 0 then None
    else
      add(str, suffix) match
        case Some(added)            => extendFrom(added, suffix, nextSuffix, iteration - 1)
        case None if suffix.isEmpty => extendFrom(str, nextSuffix, nextSuffix, iteration - 1)
        case None                   => None

  /** Adds the character that increases the steps the most, and the copies of the characters before it. */
  private def add(str: Chars, suffix: Chars): Option[Chars] =
    val additions = for pos <- 0 to str.size; c <- chars yield (str.patch(pos, Seq(c), 0), pos + 1)
    val (added, pos) = additions.maxBy((str, _) => stepsOf(str ++ suffix))
    Option.when(stepsOf(added ++ suffix) > stepsOf(str ++ suffix)):
      reduce((1 to pos).iterator.map(copy(added, suffix, pos, _)).maxBy(str => stepsOf(str ++ suffix)), suffix)

  /** Adds the copies of the `size` characters before the position, as many as they increase the steps. */
  private def copy(str: Chars, suffix: Chars, pos: Int, size: Int): Chars =
    val part = str.slice(pos - size, pos)
    var current = str

    def addCopies(count: Int): Boolean =
      val next = current.patch(pos, IndexedSeq.fill(count)(part).flatten, 0)
      val increases = stepsOf(next ++ suffix) > stepsOf(current ++ suffix)
      if increases then current = next
      increases

    var count = 1
    while addCopies(count) do count *= 2
    while count > 1 do
      count /= 2
      addCopies(count)
    current

  /** Removes the parts that the steps do not need, from the larger ones. */
  private def reduce(str: Chars, suffix: Chars): Chars =
    var current = str
    var steps = stepsOf(str ++ suffix)
    var size = str.size
    while size > 1 do
      size = (size + 1) / 2
      var pos = 0
      while pos < current.size do
        val next = current.patch(pos, Seq.empty, size)
        val nextSteps = stepsOf(next ++ suffix)
        if nextSteps >= steps then
          current = next
          steps = nextSteps
        else pos += size
    current
