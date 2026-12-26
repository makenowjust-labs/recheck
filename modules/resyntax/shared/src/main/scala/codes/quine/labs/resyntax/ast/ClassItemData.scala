package codes.quine.labs.resyntax.ast

/** ClassItemData is an item of a class (see [[Green]]). */
sealed abstract class ClassItemData extends Green with Product with Serializable:

  def children: IndexedSeq[Green] = this match
    case ClassItemData.ClassUnion(items)                  => items
    case ClassItemData.ClassIntersection(left, right)     => IndexedSeq(left, right)
    case ClassItemData.ClassDiff(left, right)             => IndexedSeq(left, right)
    case ClassItemData.ClassNestIntersection(left, right) => IndexedSeq(left, right)
    case ClassItemData.ClassNestDiff(left, right)         => IndexedSeq(left, right)
    case ClassItemData.ClassSymmetricDiff(left, right)    => IndexedSeq(left, right)
    case ClassItemData.ClassExplicitUnion(left, right)    => IndexedSeq(left, right)
    case ClassItemData.ClassNest(_, item)                 => IndexedSeq(item)
    case ClassItemData.ClassRange(begin, end)             => IndexedSeq(begin, end)
    case ClassItemData.ClassRangeChain(values)            => values
    case ClassItemData.ClassUnicodeList(items)            => items
    case ClassItemData.ClassExpansion(items)              => items
    case ClassItemData.ClassNamedSequence(values)         => values
    case _                                                => IndexedSeq.empty

object ClassItemData:

  final case class ClassUnion(items: IndexedSeq[ClassItemData])(val text: Text) extends ClassItemData

  final case class ClassIntersection(left: ClassItemData, right: ClassItemData)(val text: Text) extends ClassItemData

  final case class ClassDiff(left: ClassItemData, right: ClassItemData)(val text: Text) extends ClassItemData

  /** ClassNestIntersection is ICU's intersection `&` with a nested class (e.g. `[[a-z]&[aeiou]]`).
    *
    * Its left is the items before it in the union, as it binds as tightly as a union, unlike `&&`.
    */
  final case class ClassNestIntersection(left: ClassItemData, right: ClassItemData)(val text: Text)
      extends ClassItemData

  /** ClassNestDiff is ICU's difference `-` with a nested class (e.g. `[[a-z]-[aeiou]]`).
    *
    * Its left is the items before it in the union, as it binds as tightly as a union, unlike `--`.
    */
  final case class ClassNestDiff(left: ClassItemData, right: ClassItemData)(val text: Text) extends ClassItemData

  /** ClassSymmetricDiff is python-regex's symmetric difference (e.g. `[a-c~~b-d]`). */
  final case class ClassSymmetricDiff(left: ClassItemData, right: ClassItemData)(val text: Text) extends ClassItemData

  /** ClassExplicitUnion is python-regex's union operator `||` (e.g. `[a-c||x]`), unlike the implicit union of the items
    * in a row.
    */
  final case class ClassExplicitUnion(left: ClassItemData, right: ClassItemData)(val text: Text) extends ClassItemData

  final case class ClassNest(invert: Boolean, item: ClassItemData)(val text: Text) extends ClassItemData

  final case class ClassPOSIX(invert: Boolean, name: String)(val text: Text) extends ClassItemData

  /** ClassCollatingElement is POSIX's collating element `[.name.]` in a class (e.g. `[[.space.]]`). */
  final case class ClassCollatingElement(name: String)(val text: Text) extends ClassItemData

  /** ClassEquivalence is POSIX's equivalence class `[=name=]` in a class (e.g. `[[=a=]]`). */
  final case class ClassEquivalence(name: String)(val text: Text) extends ClassItemData

  final case class ClassRange(begin: ClassValue, end: ClassValue)(val text: Text) extends ClassItemData

  /** ClassRangeChain is ranges in a row of a source read by its bytes, where a character between two hyphens ends a
    * range with its first byte and begins the next one with its last byte (e.g. `a-é-ÿ` is `a-\xC3`, `\xA9-\xC3` and
    * `\xBF`).
    */
  final case class ClassRangeChain(values: IndexedSeq[ClassValue])(val text: Text) extends ClassItemData

  final case class ClassBackslashClass(klass: EscapeClassKind)(val text: Text) extends ClassItemData

  /** ClassUnicodeList is Ruby's `\u{...}` of several code points in a class (e.g. `[\u{41 42}]`), which Ruby expands
    * into an escape for each before reading the class.
    *
    * The items are the escapes, whose texts are their digits, where an escape at an end of the list is the end of a
    * range with the value beside the list if `-` is between them: the first item is a range from the value before the
    * list (e.g. `0-A` of `0-\u{41 42}`, whose text is `0-\u{41`), and the last item is a range to the value after it
    * (e.g. `B-z` of `\u{41 42}-z`, whose text is `42}-z`). A range between two lists joins them into one, where the
    * range is in the middle of the items (e.g. `1-A` of `\u{30 31}-\u{41 42}`, whose text is `31}-\u{41`).
    */
  final case class ClassUnicodeList(items: IndexedSeq[ClassItemData])(val text: Text) extends ClassItemData

  /** ClassExpansion is the characters that Perl's lexer makes of one character in a class (e.g. `SS` of `[\Uß]`), with
    * an escape that takes the first of them (e.g. `\cS` and `S` of `[\c\Uß]`).
    *
    * The items are the literals, whose texts are empty since they have no source of their own, and their source is the
    * text of the expansion. A literal at an end is the end of a range with the value beside it if `-` is between them,
    * as the ones of [[ClassUnicodeList]] (e.g. `S-z` of `[\Uß-z]`, whose text is `-z`).
    */
  final case class ClassExpansion(items: IndexedSeq[ClassItemData])(val text: Text) extends ClassItemData

  /** ClassNamedSequence is Perl's `\N{U+...}` of several code points in a class (e.g. `[\N{U+41.42}]`), which matches
    * the string of them.
    *
    * The values are the escapes, whose texts are their digits (e.g. `41`).
    */
  final case class ClassNamedSequence(values: IndexedSeq[ClassValue])(val text: Text) extends ClassItemData

  sealed abstract class ClassValue extends ClassItemData:

    def value: Int

  final case class ClassBackslashValue(kind: BackslashKind.BackslashValue)(val text: Text) extends ClassValue:

    def value: Int = kind.value

  final case class ClassLiteral(value: Int)(val text: Text) extends ClassValue
