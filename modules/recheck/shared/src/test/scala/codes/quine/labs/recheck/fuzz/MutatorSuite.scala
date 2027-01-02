package codes.quine.labs.recheck
package fuzz

import scala.util.Random

import codes.quine.labs.recheck.fuzz.FString.FChar
import codes.quine.labs.recheck.fuzz.FString.Repeat
import codes.quine.labs.recheck.fuzz.FString.Wrap
import codes.quine.labs.recheck.fuzz.Generation.Trace
import codes.quine.labs.recheck.parameters.Parameters
import codes.quine.labs.resyntax.charset.UString

class MutatorSuite extends munit.FunSuite with FuzzHelper:

  /** Builds a mutator of the pattern by a fixed random seed. */
  def mutatorOf(source: String): Mutator =
    val alphabetRepresentative = Parameters.DefaultAlphabetRepresentative
    new Mutator(new Random(0), FuzzProgram.from(parse(source)), alphabetRepresentative = alphabetRepresentative)

  /** The results of many calls of the mutator on the string. */
  def resultsOf(source: String, str: FString)(mutate: Mutator => FString => Option[FString]): Seq[Option[FString]] =
    val mutator = mutatorOf(source)
    Seq.fill(100)(mutate(mutator)(str))

  /** The characters of the string without the repeat specifiers. */
  def charsOf(str: FString): Seq[FChar] = str.seq.filterNot(_.isInstanceOf[Repeat])

  /** The generation of the strings. */
  def generationOf(strs: FString*): Generation =
    Generation(0, strs.map(Trace(_, 1, 1, Set.empty)).toIndexedSeq, Set.empty)

  val constant: FString = FString(UString('a', 'b'))

  test("Mutator#cross"):
    val mutator = mutatorOf("^ab$")
    for _ <- 0 until 100 do
      val crossed = mutator.cross(generationOf(constant, FString(UString('c'))))
      assertEquals(crossed.size, 2)
      // The characters are the ones of the two strings.
      assert(crossed.map(_.size).sum >= 2 && crossed.map(_.size).sum <= 4)
      assert(crossed.flatMap(_.seq).forall(Seq(Wrap('a'), Wrap('b'), Wrap('c')).contains))

  test("Mutator#mutate"):
    def results: Seq[Option[FString]] =
      val mutator = mutatorOf("^ab$")
      Seq.fill(100)(mutator.mutate(generationOf(constant)))
    // Some mutators make no string from a string without repetitions.
    assert(results.contains(None))
    assert(results.flatten.distinct.size > 1)
    // The same random seed makes the same strings.
    assertEquals(results, results)

  test("Mutator#mutateRepeat"):
    assertEquals(resultsOf("^a*$", constant)(_.mutateRepeat).flatten, Seq.empty)
    val str = repeatOf('a', 10)
    val results = resultsOf("^a*$", str)(_.mutateRepeat).flatten
    assert(results.forall(s => s.seq == str.seq && s.n >= 1))
    assert(results.exists(_.n < 10) && results.exists(_.n >= 20))

  test("Mutator#mutateInsert"):
    val results = resultsOf("^ab$", constant)(_.mutateInsert).flatten
    assert(results.exists(_.countRepeat == 1) && results.exists(charsOf(_).size == 3))
    // A repeat specifier has nothing to repeat in an empty string.
    val empty = resultsOf("^ab$", FString(UString()))(_.mutateInsert)
    assert(empty.contains(None) && empty.flatten.forall(_.size == 1))

  test("Mutator#mutateInsertPart"):
    val results = resultsOf("^abc$", FString(UString('x')))(_.mutateInsertPart).flatten
    assert(results.forall(charsOf(_).containsSlice("abc".map(c => Wrap(c.toInt)))))
    assert(results.exists(_.isConstant) && results.exists(!_.isConstant))
    // A pattern without parts inserts a character or a repeat specifier.
    assertEquals(
      resultsOf("^a*$", constant)(_.mutateInsertPart),
      resultsOf("^a*$", constant)(_.mutateInsert)
    )

  test("Mutator#mutateUpdate"):
    assertEquals(resultsOf("^ab$", FString(UString()))(_.mutateUpdate).flatten, Seq.empty)
    assert(resultsOf("^ab$", constant)(_.mutateUpdate).flatten.forall(s => s.isConstant && s.size == 2))
    val results = resultsOf("^a*$", repeatOf('a', 1))(_.mutateUpdate).flatten
    assert(results.exists(_.seq.head != Repeat(0, 1)) && results.exists(_.seq.last != Wrap('!')))

  test("Mutator#mutateCopy"):
    assertEquals(resultsOf("^ab$", FString(UString('a')))(_.mutateCopy).flatten, Seq.empty)
    val results = resultsOf("^ab$", constant)(_.mutateCopy).flatten
    assertEquals(results.map(_.size).toSet, Set(3, 4))
    assert(results.flatMap(_.seq).forall(constant.seq.contains))

  test("Mutator#mutateDelete"):
    assertEquals(resultsOf("^ab$", FString(UString('a')))(_.mutateDelete).flatten, Seq.empty)
    val results = resultsOf("^ab$", constant)(_.mutateDelete).flatten
    assertEquals(results.map(_.size).toSet, Set(0, 1))
