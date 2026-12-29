package codes.quine.labs.recheck
package repair

import codes.quine.labs.resyntax.ast.BackslashKind
import codes.quine.labs.resyntax.ast.ClassItemData
import codes.quine.labs.resyntax.ast.EscapeClassKind
import codes.quine.labs.resyntax.ast.EscapeStyle
import codes.quine.labs.resyntax.ast.NodeData
import codes.quine.labs.resyntax.ast.Text
import codes.quine.labs.resyntax.ast.TextElement
import codes.quine.labs.resyntax.charset.CharSet
import codes.quine.labs.resyntax.charset.UChar
import codes.quine.labs.resyntax.charset.UnitMode

/** ClassBuilder builds a node of a character set with its text in the syntax of the dialect. */
private[repair] object ClassBuilder:

  /** Builds the nonempty set as a character class, or as the character itself if it is a single one without a meaning.
    */
  def apply(set: CharSet, features: RepairFeatureSet): NodeData =
    if set.isEmpty then throw new IllegalArgumentException("an empty character set")
    if set.intervalCount == 1 && set.intervalEnd(0) - set.intervalStart(0) == 1 && isLiteral(set.head) then
      NodeData.Literal(set.head)(piece(set.head.toChar.toString))
    else
      val complement = set.complement(features.unitMode)
      if complement.nonEmpty && complement.intervalCount < set.intervalCount then
        klass(true, union(items(complement, features)))
      else klass(false, union(items(set, features)))

  /** Returns a class of the item. */
  def klass(invert: Boolean, item: ClassItemData): NodeData =
    val open = TextElement.Piece(if invert then "[^" else "[")
    NodeData.Class(invert, item)(Text(Seq(open, TextElement.Child(0), TextElement.Piece("]"))))

  /** Returns the union of the items, or the item itself if it is only one, as the parser does. */
  def union(items: Seq[ClassItemData]): ClassItemData =
    items match
      case Seq(item) => item
      case _         => ClassItemData.ClassUnion(items.toIndexedSeq)(Text(items.indices.map(TextElement.Child(_))))

  /** Returns the escape of the class (e.g. `\S`). */
  def escape(klass: EscapeClassKind): NodeData =
    NodeData.Backslash(BackslashKind.EscapeClass(klass))(piece(s"\\${letterOf(klass)}"))

  /** Returns the escape of the class in a class (e.g. `\S`). */
  def escapeClass(klass: EscapeClassKind): ClassItemData =
    ClassItemData.ClassBackslashClass(klass)(piece(s"\\${letterOf(klass)}"))

  private def letterOf(klass: EscapeClassKind): String =
    klass match
      case EscapeClassKind.Digit    => "d"
      case EscapeClassKind.NonDigit => "D"
      case EscapeClassKind.Space    => "s"
      case EscapeClassKind.NonSpace => "S"
      case EscapeClassKind.Word     => "w"
      case EscapeClassKind.NonWord  => "W"
      // The edits write only the escapes of digits, spaces and words.
      // $COVERAGE-OFF$
      case _ => sys.error("unreachable")
      // $COVERAGE-ON$

  /** Returns the character out of a class, escaped if it has a meaning there, or if it is a blank or `#` with
    * `escapesBlanks`, which a verbose flag skips.
    */
  def literal(c: UChar, escapesBlanks: Boolean): NodeData =
    def escape(style: EscapeStyle, text: String): NodeData =
      NodeData.Backslash(BackslashKind.Escape(style, c))(piece(text))

    if c < 0x80 && syntax.contains(c.toChar) then escape(EscapeStyle.Single(c.toChar), s"\\${c.toChar}")
    else if escapesBlanks && c < 0x80 && (c == '#' || Character.isWhitespace(c)) then
      escape(EscapeStyle.Hex2, f"\\x$c%02X")
    else NodeData.Literal(c)(piece(new String(Character.toChars(c))))

  /** The punctuations with a meaning out of a class. */
  private val syntax = "\\^$.[]|()*+?{}"

  private def isWord(c: UChar): Boolean =
    ('0' <= c && c <= '9') || ('A' <= c && c <= 'Z') || ('a' <= c && c <= 'z') || c == '_'

  private def isLiteral(c: UChar): Boolean = isWord(c) || c < 0x80 && plain.contains(c.toChar)

  /** Returns the items of a character class of the set. */
  def items(set: CharSet, features: RepairFeatureSet): Seq[ClassItemData] =
    set.intervals.toSeq.flatMap: (start, end) =>
      val last = end - 1
      if start == last then Seq(value(start, features))
      else if start + 1 == last then Seq(value(start, features), value(last, features))
      else
        val text = Text(Seq(TextElement.Child(0), TextElement.Piece("-"), TextElement.Child(1)))
        Seq(ClassItemData.ClassRange(value(start, features), value(last, features))(text))

  /** The punctuations escaped by a backslash, which every dialect reads as themselves in a class. */
  private val escaped = "\\]^-[$.*+?(){}|/"

  /** The punctuations written as they are. A space and `#` are not, because a verbose flag may skip them. */
  private val plain = "!\"%&',:;<=>@`~"

  private def value(c: UChar, features: RepairFeatureSet): ClassItemData.ClassValue =
    def escape(style: EscapeStyle, text: String): ClassItemData.ClassValue =
      ClassItemData.ClassBackslashValue(BackslashKind.Escape(style, c))(piece(text))

    if isLiteral(c) then ClassItemData.ClassLiteral(c)(piece(c.toChar.toString))
    // The parser reads `\-` as an unknown escape, and the others as single escapes.
    else if c == '-' then ClassItemData.ClassBackslashValue(BackslashKind.Unknown(c))(piece("\\-"))
    else if escaped.contains(c.toChar) && c < 0x80 then escape(EscapeStyle.Single(c.toChar), s"\\${c.toChar}")
    else if c < 0x80 || features.unitMode == UnitMode.Byte then escape(EscapeStyle.Hex2, f"\\x$c%02X")
    else if features.hasBackslashXBracket then escape(EscapeStyle.HexBracket, f"\\x{$c%X}")
    else if features.hasBackslashUnicodeBracket then escape(EscapeStyle.UnicodeBracket, f"\\u{$c%X}")
    else if c <= 0xffff && features.hasBackslashUnicodeHex then escape(EscapeStyle.UnicodeHex4, f"\\u$c%04X")
    else if features.hasBackslashUnicodeHex8 then escape(EscapeStyle.UnicodeHex8, f"\\U$c%08X")
    // Every dialect has an escape for the units of its modes.
    // $COVERAGE-OFF$
    else sys.error("unreachable")
    // $COVERAGE-ON$

  private def piece(text: String): Text = Text(Seq(TextElement.Piece(text)))
