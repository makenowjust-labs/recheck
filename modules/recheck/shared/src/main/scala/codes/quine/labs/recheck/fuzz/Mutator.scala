package codes.quine.labs.recheck.fuzz

import scala.util.Random

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.parameters.AlphabetRepresentative
import codes.quine.labs.resyntax.charset.UString
import codes.quine.labs.resyntax.ir.alphabet.PatternAlphabet

/** Mutator makes new strings from the ones of a generation, which has some. */
private[fuzz] final class Mutator(
    random: Random,
    fuzz: FuzzProgram,
    // Parameters:
    alphabetRepresentative: AlphabetRepresentative
)(using ctx: Context):

  import ctx.*

  /** The alphabet of the pattern. */
  private val alphabet: PatternAlphabet = fuzz.alphabet

  /** The parts of the pattern. */
  private val parts: Seq[UString] = fuzz.parts.toSeq

  /** The mutators of a string, which may make none. */
  private val mutators: IndexedSeq[FString => Option[FString]] = IndexedSeq(
    mutateRepeat,
    mutateInsert,
    mutateInsertPart,
    mutateUpdate,
    mutateCopy,
    mutateDelete
  )

  /** Simulates a crossover. */
  def cross(gen: Generation): Seq[FString] = interrupt:
    val t1 = choose(gen)
    val t2 = choose(gen)

    val pos1 = random.between(0, t1.size + 1)
    val pos2 = random.between(0, t2.size + 1)

    val (s1, s2) = FString.cross(t1, t2, pos1, pos2)
    Seq(s1, s2)

  /** Simulates a mutation. */
  def mutate(gen: Generation): Option[FString] = interrupt:
    val mutator = mutators(random.nextInt(mutators.size))
    mutator(choose(gen))

  /** Chooses a string of the generation. */
  private def choose(gen: Generation): FString = gen.traces(random.nextInt(gen.traces.size)).str

  /** A mutator to update a base repeat number. */
  def mutateRepeat(t: FString): Option[FString] =
    if t.isConstant then return None

    val s = random.between(0, 2) match
      case 0 =>
        val d = random.between(-10, 11)
        t.mapN(_ + d)
      case 1 =>
        val d = random.between(2, 8)
        t.mapN(_ * d)
    Some(s)

  /** A mutator to insert a character or a repeat specifier. */
  def mutateInsert(t: FString): Option[FString] =
    val fc = random.between(0, 2) match
      case 0 => chooseChar()
      case 1 =>
        if t.isEmpty then return None
        val m = random.between(0, 10)
        val size = random.between(0, t.size)
        FString.Repeat(m, size)

    val pos = random.between(0, t.size + 1)
    Some(t.insertAt(pos, fc))

  /** A mutator to insert a part of the pattern (with/without a repeat specifier). */
  def mutateInsertPart(t: FString): Option[FString] =
    // Falls back when there is no part in the pattern.
    if parts.isEmpty then return mutateInsert(t)

    val idx = random.between(0, parts.size)
    val part = parts(idx).iterator.map(FString.Wrap(_)).toIndexedSeq
    val fcs = random.between(0, 2) match
      case 0 => part
      case 1 =>
        val m = random.between(0, 10)
        IndexedSeq(FString.Repeat(m, part.size)) ++ part

    val pos = random.between(0, t.size + 1)
    Some(t.insert(pos, fcs))

  /** A mutator to update a character or a repeat specifier. */
  def mutateUpdate(t: FString): Option[FString] =
    if t.isEmpty then return None

    val pos = random.between(0, t.size)
    val fc = t(pos) match
      case FString.Wrap(_)           => chooseChar()
      case FString.Repeat(m0, size0) =>
        val m = random.between(0, 2) match
          case 0 =>
            val d = random.between(-10, 11)
            m0 + d
          case 1 => m0 * 2
        val size = random.between(0, 2) match
          case 0 => random.between(1, t.size - pos + 1)
          case 1 => size0 + random.between(-10, 11)
        FString.Repeat(m, size)

    Some(t.replaceAt(pos, fc))

  /** A mutator to copy a part of characters of a string. */
  def mutateCopy(t: FString): Option[FString] =
    if t.size < 2 then return None

    val pos1 = random.between(0, t.size - 1)
    val size = random.between(1, t.size - pos1 + 1)
    val part = t.seq.slice(pos1, pos1 + size)

    val pos2 = random.between(0, t.size + 1)
    Some(t.insert(pos2, part))

  /** A mutator to delete a part of characters of a string. */
  def mutateDelete(t: FString): Option[FString] =
    if t.size < 2 then return None

    val pos = random.between(0, t.size)
    val size = random.between(1, t.size - pos + 1)
    Some(t.delete(pos, size))

  /** Chooses a character of the alphabet. */
  private def chooseChar(): FString.FChar =
    val idx = random.nextInt(alphabet.pairs.size)
    FString.Wrap(alphabetRepresentative.of(alphabet.pairs(idx)._1))
