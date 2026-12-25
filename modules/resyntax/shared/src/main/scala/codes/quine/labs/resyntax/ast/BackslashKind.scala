package codes.quine.labs.resyntax.ast

sealed abstract class BackslashKind extends Product with Serializable

object BackslashKind:

  sealed abstract class BackslashValue extends BackslashKind:

    def value: Int

  final case class Unknown(value: Int) extends BackslashValue

  /** Escape is an escape of a value in the style. */
  final case class Escape(style: EscapeStyle, value: Int) extends BackslashValue

  /** ControlBytes is Boost.Regex's `\c` before a non-ASCII character in a source read by its bytes, which makes a
    * control character of the first byte only (e.g. `\xE3\xA9` of `\cé`).
    */
  final case class ControlBytes(char: Int, bytes: IndexedSeq[Int]) extends BackslashValue:

    def value: Int = bytes.head

  final case class EscapeClass(kind: EscapeClassKind) extends BackslashKind

  final case class EscapeBackReference(style: BackReferenceStyle, ref: Reference) extends BackslashKind

  /** EscapeCall is `\g<x>` escape. */
  final case class EscapeCall(style: NameStyle, ref: Reference.BaseReference) extends BackslashKind

  final case class Assert(kind: AssertKind) extends BackslashKind
