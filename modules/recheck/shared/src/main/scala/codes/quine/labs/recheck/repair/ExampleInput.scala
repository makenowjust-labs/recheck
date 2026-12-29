package codes.quine.labs.recheck
package repair

import codes.quine.labs.resyntax.charset.CharSet
import codes.quine.labs.resyntax.charset.UChar

/** ExampleInput is what the ways to make the inputs of [[ExampleSet]] have in common. */
private[repair] object ExampleInput:

  /** The inputs at most that each way to make them gives. */
  val MaxInputs = 2000

  /** The length of an input at most. */
  val MaxLength = 1000

  /** The characters that an input has rather than the others of the same atom. */
  private val Ordinary = (('a' to 'z') ++ ('A' to 'Z') ++ ('0' to '9') ++ ('!' to '~')).map(_.toInt).distinct

  /** The ASCII letters and digits. */
  val Alphanumeric: CharSet = CharSet.of(Ordinary.take(62)*)

  /** The ASCII word characters. */
  val Word: CharSet = Alphanumeric.union(CharSet.single('_'))

  /** Returns the character of the atom in the inputs. */
  def characterOf(atom: CharSet): UChar = Ordinary.find(atom.contains).getOrElse(atom.representative)

  /** Returns the indices of the elements of the sequences, as pairs of the index of a sequence and the one in it, which
    * take one from each sequence in turn, so that a limit does not leave only the ones of the first sequences.
    */
  def inTurn(seqs: Seq[Seq[Any]]): Iterator[(Int, Int)] =
    for
      j <- Iterator.range(0, seqs.map(_.size).maxOption.getOrElse(0))
      i <- seqs.indices.iterator
      if j < seqs(i).size
    yield (i, j)
