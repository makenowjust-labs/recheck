package codes.quine.labs.resyntax.ast

/** ExtendedClassItem is an item of Perl's extended bracketed character class (e.g. `[a-z] - [aeiou]` of
  * `(?[ [a-z] - [aeiou] ])`, see [[Green]]).
  *
  * {{{
  * ExtendedClassItem ::= Term (("+" | "|" | "-" | "^") Term)*
  * Term              ::= Unary ("&" Unary)*
  * Unary             ::= "!" Unary | "(" ExtendedClassItem ")" | Operand | Interpolation
  * }}}
  */
sealed abstract class ExtendedClassItem extends Green with Product with Serializable:

  def children: IndexedSeq[Green] = this match
    case ExtendedClassItem.Operand(item)             => IndexedSeq(item)
    case ExtendedClassItem.Interpolation(node)       => IndexedSeq(node)
    case ExtendedClassItem.Operation(_, left, right) => IndexedSeq(left, right)
    case ExtendedClassItem.Complement(item)          => IndexedSeq(item)
    case ExtendedClassItem.Paren(item)               => IndexedSeq(item)

object ExtendedClassItem:

  /** Operand is a bracketed class, a POSIX class or an escape (e.g. `[a-z]`, `[:word:]` and `\p{L}`).
    *
    * A bracketed class is a [[ClassItemData.ClassNest]].
    */
  final case class Operand(item: ClassItemData)(val text: Text) extends ExtendedClassItem

  /** Interpolation is an extended class in a group with flags, which is how Perl writes an interpolated one (e.g.
    * `(?^u:(?[ \p{Thai} ]))`).
    */
  final case class Interpolation(node: NodeData)(val text: Text) extends ExtendedClassItem

  /** Operation is a binary operation (e.g. `[a-z] - [aeiou]`). */
  final case class Operation(kind: ExtendedClassOperatorKind, left: ExtendedClassItem, right: ExtendedClassItem)(
      val text: Text
  ) extends ExtendedClassItem

  /** Complement is the complement `!` of the item (e.g. `![a]`). */
  final case class Complement(item: ExtendedClassItem)(val text: Text) extends ExtendedClassItem

  /** Paren is the item in parentheses (e.g. `([a] + [b])`). */
  final case class Paren(item: ExtendedClassItem)(val text: Text) extends ExtendedClassItem
