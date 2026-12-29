package codes.quine.labs.recheck
package fuzz

import scala.concurrent.duration.Duration

import codes.quine.labs.recheck.automaton.Complexity
import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.diagnostics.RepeatCount
import codes.quine.labs.recheck.parameters.AccelerationMode
import codes.quine.labs.recheck.parameters.AlphabetRepresentative
import codes.quine.labs.recheck.vm.Interpreter
import codes.quine.labs.recheck.vm.Interpreter.Options
import codes.quine.labs.recheck.vm.Interpreter.Status
import codes.quine.labs.resyntax.charset.UChar
import codes.quine.labs.resyntax.ir.IRNode
import codes.quine.labs.resyntax.ir.IRNodeData
import codes.quine.labs.resyntax.ir.IRPattern

/** WitnessSeeder computes an initial generation from the witnesses of the vulnerable complexities. */
object WitnessSeeder:

  /** Computes the seeds of the witnesses of the complexities, the ones for the look-behinds (see [[separatedSeed]]),
    * and the ones with other suffixes for the seeds whose matches succeed (see [[suffixedSeed]]), up to
    * `maxInitialGenerationSize`.
    */
  def seed(
      ir: IRPattern,
      fuzz: FuzzProgram,
      complexities: Seq[Complexity.Vulnerable[UChar]],
      // Parameters:
      limit: Int,
      timeout: Duration,
      maxSize: Int,
      accelerationHitRatio: Double,
      accelerationMode: AccelerationMode,
      alphabetRepresentative: AlphabetRepresentative,
      maxDegree: Int,
      maxInitialGenerationSize: Int
  )(using ctx: Context): Seq[FString] = ctx.interrupt:
    // The first seeds of the witnesses come before the others, so that every witness has a seed.
    val seeds = complexities.map(buildSeeds(_, limit, maxSize, maxDegree))
    val separated = separatedSeed(
      ir,
      fuzz,
      complexities,
      limit = limit,
      maxSize = maxSize,
      alphabetRepresentative = alphabetRepresentative
    )
    val witnessSeed =
      (seeds.map(_.head) ++ seeds.flatMap(_.tail) ++ separated).distinct.take(maxInitialGenerationSize)
    witnessSeed ++ suffixedSeed(
      fuzz,
      witnessSeed,
      limit = limit,
      timeout = timeout,
      accelerationHitRatio = accelerationHitRatio,
      accelerationMode = accelerationMode,
      maxInitialGenerationSize = maxInitialGenerationSize
    )

  /** Builds seeds from the witness of the complexity, for the complexity and for each lower degree. */
  private[fuzz] def buildSeeds(
      complexity: Complexity.Vulnerable[UChar],
      // Parameters:
      limit: Int,
      maxSize: Int,
      maxDegree: Int
  ): Seq[FString] =
    val witness = complexity.witness
    val pumps = witness.pumps.map: (prefix, pump) =>
      prefix.map(FString.Wrap(_)) ++ (FString.Repeat(0, pump.size) +: pump.map(FString.Wrap(_)))
    val seqs =
      (pumps.flatten ++ witness.suffix.map(FString.Wrap(_))) +: (pumps.size - 1 to 1 by -1).map(pumps.take(_).flatten)
    val lowerDegrees = complexity match
      case _: Complexity.Exponential[UChar]    => maxDegree to 2 by -1
      case Complexity.Polynomial(degree, _, _) => degree - 1 to 2 by -1
    val counts =
      complexity.bestRepeatCount(limit, maxSize) +:
        lowerDegrees.map(Complexity.Polynomial(_, witness).bestRepeatCount(limit, maxSize))
    val seeds = for seq <- seqs; n <- counts.map(_.max(1)).distinct yield FString(n, seq.toIndexedSeq)
    seeds.distinct

  /** Builds seeds that repeat each pump of the witnesses followed by a character after which a look-behind of a
    * character succeeds, as the upper bound does not tell where the look-behinds succeed (e.g. `a\n` for `a` on
    * `(?<!.)[a\n]*b`), or by the string before the next pump with such a character, which the pattern may need (e.g.
    * `a; ` for `a` on `(?<![^;]) ?a[^;]*; .*b`).
    */
  private[fuzz] def separatedSeed(
      ir: IRPattern,
      fuzz: FuzzProgram,
      complexities: Seq[Complexity.Vulnerable[UChar]],
      // Parameters:
      limit: Int,
      maxSize: Int,
      alphabetRepresentative: AlphabetRepresentative
  ): Seq[FString] =
    val alphabet = fuzz.alphabet
    val separators = ir.node
      .collect { case IRNodeData.LookBehind(negative, IRNode(IRNodeData.Chars(set), _), _) =>
        if negative then alphabet.refineInvert(set) else alphabet.refine(set)
      }
      .flatten
      .toSet
    val sets = alphabet.pairs.filter(separators.contains).map(_._1)
    // The pumps with a separator, from the ones with the string before the next pump.
    val parts = complexities
      .map(_.witness)
      .flatMap: witness =>
        val pumps = witness.pumps.map(_._2)
        val between =
          pumps.zip(witness.pumps.drop(1).map(_._1)).filter((_, next) => next.exists(c => sets.exists(_.contains(c))))
        val single = for set <- sets; pump <- pumps yield (pump, Seq(alphabetRepresentative.of(set)))
        (between ++ single).map((pump, separator) => (pump ++ separator, witness.suffix))
      .distinct
    for (part, suffix) <- parts yield
      val n = RepeatCount.polynomial(2, suffix.size, part.size, limit, maxSize)
      FString(n.max(1), (FString.Repeat(0, part.size) +: (part ++ suffix).map(FString.Wrap(_))).toIndexedSeq)

  /** Computes the seeds whose matches succeed again, with each literal of the pattern as the suffix after the last
    * repetition, up to `maxInitialGenerationSize` with `seeds`.
    */
  private[fuzz] def suffixedSeed(
      fuzz: FuzzProgram,
      seeds: Seq[FString],
      // Parameters:
      limit: Int,
      timeout: Duration,
      accelerationHitRatio: Double,
      accelerationMode: AccelerationMode,
      maxInitialGenerationSize: Int
  )(using ctx: Context): Seq[FString] = ctx.interrupt:
    val opts = Options(
      acceleration = fuzz.accelerationOf(accelerationMode),
      limit = limit,
      accelerationHitRatio = accelerationHitRatio
    )
    val suffixes = fuzz.parts.toSeq.map(_.iterator.map(FString.Wrap(_)).toIndexedSeq)
    seeds
      .distinctBy(_.seq)
      .iterator
      .filter(seed => Interpreter.runWithTimeout(fuzz.program, seed.toUString, opts, timeout).status == Status.Ok)
      .flatMap: seed =>
        val end = seed.seq.zipWithIndex.collect { case (FString.Repeat(_, size), pos) => pos + 1 + size }.last
        suffixes.map(suffix => FString(seed.n, seed.seq.take(end) ++ suffix))
      .filterNot(seeds.contains)
      .take(maxInitialGenerationSize - seeds.size)
      .toSeq
