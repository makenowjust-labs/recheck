package codes.quine.labs.resyntax.ast

/** ClassItemData is an item of a class (see [[Green]]). */
sealed abstract class ClassItemData extends Green with Product with Serializable:

  def children: Seq[Green] = this match
    case ClassItemData.ClassUnion(items)                  => items
    case ClassItemData.ClassIntersection(left, right)     => Seq(left, right)
    case ClassItemData.ClassDiff(left, right)             => Seq(left, right)
    case ClassItemData.ClassNestIntersection(left, right) => Seq(left, right)
    case ClassItemData.ClassNestDiff(left, right)         => Seq(left, right)
    case ClassItemData.ClassSymmetricDiff(left, right)    => Seq(left, right)
    case ClassItemData.ClassExplicitUnion(left, right)    => Seq(left, right)
    case ClassItemData.ClassNest(_, item)                 => Seq(item)
    case ClassItemData.ClassRange(begin, end)             => Seq(begin, end)
    case _                                                => Seq.empty

object ClassItemData:

  final case class ClassUnion(items: Seq[ClassItemData])(val text: Option[Text]) extends ClassItemData

  object ClassUnion:

    def apply(items: Seq[ClassItemData]): ClassUnion = new ClassUnion(items)(None)

    def apply(items: ClassItemData*)(using DummyImplicit): ClassUnion = new ClassUnion(items)(None)

  final case class ClassIntersection(left: ClassItemData, right: ClassItemData)(val text: Option[Text])
      extends ClassItemData

  object ClassIntersection:

    def apply(left: ClassItemData, right: ClassItemData): ClassIntersection = new ClassIntersection(left, right)(None)

  final case class ClassDiff(left: ClassItemData, right: ClassItemData)(val text: Option[Text]) extends ClassItemData

  object ClassDiff:

    def apply(left: ClassItemData, right: ClassItemData): ClassDiff = new ClassDiff(left, right)(None)

  /** ClassNestIntersection is ICU's intersection `&` with a nested class (e.g. `[[a-z]&[aeiou]]`).
    *
    * Its left is the items before it in the union, as it binds as tightly as a union, unlike `&&`.
    */
  final case class ClassNestIntersection(left: ClassItemData, right: ClassItemData)(val text: Option[Text])
      extends ClassItemData

  object ClassNestIntersection:

    def apply(left: ClassItemData, right: ClassItemData): ClassNestIntersection =
      new ClassNestIntersection(left, right)(None)

  /** ClassNestDiff is ICU's difference `-` with a nested class (e.g. `[[a-z]-[aeiou]]`).
    *
    * Its left is the items before it in the union, as it binds as tightly as a union, unlike `--`.
    */
  final case class ClassNestDiff(left: ClassItemData, right: ClassItemData)(val text: Option[Text])
      extends ClassItemData

  object ClassNestDiff:

    def apply(left: ClassItemData, right: ClassItemData): ClassNestDiff = new ClassNestDiff(left, right)(None)

  /** ClassSymmetricDiff is python-regex's symmetric difference (e.g. `[a-c~~b-d]`). */
  final case class ClassSymmetricDiff(left: ClassItemData, right: ClassItemData)(val text: Option[Text])
      extends ClassItemData

  object ClassSymmetricDiff:

    def apply(left: ClassItemData, right: ClassItemData): ClassSymmetricDiff =
      new ClassSymmetricDiff(left, right)(None)

  /** ClassExplicitUnion is python-regex's union operator `||` (e.g. `[a-c||x]`), unlike the implicit union of the items
    * in a row.
    */
  final case class ClassExplicitUnion(left: ClassItemData, right: ClassItemData)(val text: Option[Text])
      extends ClassItemData

  object ClassExplicitUnion:

    def apply(left: ClassItemData, right: ClassItemData): ClassExplicitUnion =
      new ClassExplicitUnion(left, right)(None)

  final case class ClassNest(invert: Boolean, item: ClassItemData)(val text: Option[Text]) extends ClassItemData

  object ClassNest:

    def apply(invert: Boolean, item: ClassItemData): ClassNest = new ClassNest(invert, item)(None)

  final case class ClassPOSIX(invert: Boolean, name: String)(val text: Option[Text]) extends ClassItemData

  object ClassPOSIX:

    def apply(invert: Boolean, name: String): ClassPOSIX = new ClassPOSIX(invert, name)(None)

  /** ClassCollatingElement is POSIX's collating element `[.name.]` in a class (e.g. `[[.space.]]`). */
  final case class ClassCollatingElement(name: String)(val text: Option[Text]) extends ClassItemData

  object ClassCollatingElement:

    def apply(name: String): ClassCollatingElement = new ClassCollatingElement(name)(None)

  /** ClassEquivalence is POSIX's equivalence class `[=name=]` in a class (e.g. `[[=a=]]`). */
  final case class ClassEquivalence(name: String)(val text: Option[Text]) extends ClassItemData

  object ClassEquivalence:

    def apply(name: String): ClassEquivalence = new ClassEquivalence(name)(None)

  final case class ClassRange(begin: ClassValue, end: ClassValue)(val text: Option[Text]) extends ClassItemData

  object ClassRange:

    def apply(begin: ClassValue, end: ClassValue): ClassRange = new ClassRange(begin, end)(None)

  final case class ClassBackslashClass(klass: EscapeClassKind)(val text: Option[Text]) extends ClassItemData

  object ClassBackslashClass:

    def apply(klass: EscapeClassKind): ClassBackslashClass = new ClassBackslashClass(klass)(None)

  /** ClassUnicodeList is Ruby's `\u{...}` of several code points in a class (e.g. `[\u{41 42}]`), which Ruby expands
    * into an escape for each before reading the class.
    *
    * The items are the escapes, where an escape at an end of the list is the end of a range with the value beside the
    * list if `-` is between them: the first item is a range from the value before the list (e.g. `0-A` of
    * `0-\u{41 42}`), and the last item is a range to the value after it (e.g. `B-z` of `\u{41 42}-z`). A range between
    * two lists joins them into one, where the range is in the middle of the items (e.g. `1-A` of
    * `\u{30 31}-\u{41 42}`).
    *
    * The items are not children, since they have no text of their own.
    */
  final case class ClassUnicodeList(items: Seq[ClassItemData])(val text: Option[Text]) extends ClassItemData

  object ClassUnicodeList:

    def apply(items: Seq[ClassItemData]): ClassUnicodeList = new ClassUnicodeList(items)(None)

  /** ClassExpansion is the characters that Perl's case command makes of one character in a class (e.g. `SS` of
    * `[\Uß]`).
    *
    * The items are the literals, where a literal at an end is the end of a range with the value beside it if `-` is
    * between them, as the ones of [[ClassUnicodeList]] (e.g. `S-z` of `[\Uß-z]`). The items are not children, since
    * they have no text of their own.
    */
  final case class ClassExpansion(items: Seq[ClassItemData])(val text: Option[Text]) extends ClassItemData

  object ClassExpansion:

    def apply(items: Seq[ClassItemData]): ClassExpansion = new ClassExpansion(items)(None)

  sealed abstract class ClassValue extends ClassItemData:

    def value: Int

  final case class ClassBackslashValue(kind: BackslashKind.BackslashValue)(val text: Option[Text]) extends ClassValue:

    def value: Int = kind.value

  object ClassBackslashValue:

    def apply(kind: BackslashKind.BackslashValue): ClassBackslashValue = new ClassBackslashValue(kind)(None)

  final case class ClassLiteral(value: Int)(val text: Option[Text]) extends ClassValue

  object ClassLiteral:

    def apply(value: Int): ClassLiteral = new ClassLiteral(value)(None)
