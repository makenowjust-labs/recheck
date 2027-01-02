package codes.quine.labs.resyntax.ir

import codes.quine.labs.resyntax.charset.CaseMapping
import codes.quine.labs.resyntax.charset.CharSet
import codes.quine.labs.resyntax.charset.UChar
import codes.quine.labs.resyntax.charset.UnitMode

/** IRCaseEquivalence is a dialect's relation of case-insensitive matching of single code values.
  *
  * The compilers use it for case-insensitive back-references; character sets in IR are already closed under it.
  */
sealed abstract class IRCaseEquivalence:

  /** Returns the code values that match a code value of the set case-insensitively (including the set itself). */
  def closure(set: CharSet): CharSet

  /** Returns the code values that a range of a class matches case-insensitively.
    *
    * Java tests a code value against a range with its case mappings, which differs from [[closure]].
    */
  def closeRange(set: CharSet): CharSet = closure(set)

  /** Whether the code values match case-insensitively, which is whether the [[closure]] of one has the other. */
  def equiv(a: UChar, b: UChar): Boolean = closure(CharSet.single(a)).contains(b)

object IRCaseEquivalence:

  /** Identity matches a code value only with itself. */
  case object Identity extends IRCaseEquivalence:

    def closure(set: CharSet): CharSet = set

  /** Keyed matches code values mapped to the same key. */
  final case class Keyed(mapping: CaseMapping, unitMode: UnitMode) extends IRCaseEquivalence:

    def closure(set: CharSet): CharSet = mapping.closure(set).restrict(unitMode)

    override def equiv(a: UChar, b: UChar): Boolean = mapping(a) == mapping(b)

  /** JavaUnicode is Java's `CASE_INSENSITIVE` with `UNICODE_CASE`.
    *
    * A character matches another iff `toLowerCase(toUpperCase(c))` is equal (`Pattern.SingleU`).
    *
    * A code point matches a range iff it, its `toUpperCase` or its `toLowerCase(toUpperCase(c))` is in the range, or
    * one of the latter two closes the range by [[javaClosingFold]] (`Pattern.CIRangeU`).
    */
  case object JavaUnicode extends IRCaseEquivalence:

    def closure(set: CharSet): CharSet = javaKey.closure(set)

    override def closeRange(set: CharSet): CharSet =
      val targets = set.union(javaClosingFold.image(set.intersect(javaClosingFold.domain)))
      set.union(CaseMapping.SimpleUpper.preimage(targets)).union(javaKey.preimage(targets))

    override def equiv(a: UChar, b: UChar): Boolean = javaKey(a) == javaKey(b)

  /** JavaASCII is Java's `CASE_INSENSITIVE` without `UNICODE_CASE`, which folds ASCII letters only. */
  case object JavaASCII extends IRCaseEquivalence:

    def closure(set: CharSet): CharSet = asciiFold.closure(set)

    override def equiv(a: UChar, b: UChar): Boolean = asciiFold(a) == asciiFold(b)

  /** PCRERestrict is PCRE's caseless restrict (`r`) and Perl's `aa`, which fold no ASCII and non-ASCII characters
    * together.
    */
  final case class PCRERestrict(mapping: CaseMapping, unitMode: UnitMode) extends IRCaseEquivalence:

    def closure(set: CharSet): CharSet =
      val ascii = set.intersect(ASCII)
      val other = set.diff(ASCII)
      mapping.closure(ascii).intersect(ASCII).union(mapping.closure(other).diff(ASCII)).restrict(unitMode)

  /** PerlNative is Perl's `/d` rules without a reason to use Unicode rules.
    *
    * A native (non-UTF-8) string uses ASCII rules for `U+0080..U+00FF`, and a code point above `U+00FF` makes the
    * string UTF-8, which uses Unicode rules.
    */
  final case class PerlNative(unitMode: UnitMode) extends IRCaseEquivalence:

    def closure(set: CharSet): CharSet =
      set.union(CaseMapping.SimpleFold.closure(set).diff(Latin1)).restrict(unitMode)

  /** PerlLocale is Perl's `/l` rules in the C locale.
    *
    * Below `U+0100` only ASCII letters fold, and above it Unicode rules apply, but no character folds across them (e.g.
    * `k` and `K`, or `ß` and `ẞ`).
    */
  final case class PerlLocale(unitMode: UnitMode) extends IRCaseEquivalence:

    def closure(set: CharSet): CharSet =
      val above = set.diff(Byte)
      asciiFold.closure(set.intersect(Byte)).union(CaseMapping.SimpleFold.closure(above).diff(Byte)).restrict(unitMode)

  /** PythonRegex is python-regex's simple case folding, where `I`, `i`, `İ` and `ı` match without transitivity.
    *
    * Two of them match when one is a simple case mapping of the other: `I` matches `i` and `ı`, `i` matches `I` and
    * `İ`, but `ı` does not match `i`, and `İ` does not match `I`.
    */
  final case class PythonRegex(unitMode: UnitMode) extends IRCaseEquivalence:

    def closure(set: CharSet): CharSet =
      val turkic = set.intersect(TurkicIChars).iterator.map(TurkicI).toSeq
      CharSet.union(CaseMapping.SimpleFold.closure(set.diff(TurkicIChars)) +: turkic).restrict(unitMode)

  /** The characters that each of `I`, `i`, `İ` and `ı` matches in python-regex. */
  private val TurkicI: Map[UChar, CharSet] = Map(
    0x49 -> CharSet.of(0x49, 0x69, 0x131),
    0x69 -> CharSet.of(0x49, 0x69, 0x130),
    0x130 -> CharSet.of(0x69, 0x130),
    0x131 -> CharSet.of(0x49, 0x131)
  )

  private val TurkicIChars: CharSet = CharSet.of(TurkicI.keys.toSeq*)

  private val ASCII: CharSet = CharSet.range(0, 0x7f)

  private val Byte: CharSet = CharSet.range(0, 0xff)

  private val Latin1: CharSet = CharSet.range(0x80, 0xff)

  lazy val asciiFold: CaseMapping = CaseMapping.fromEntries(('A'.toInt to 'Z').map(c => (c, c + 0x20)))

  /** Java's key `toLowerCase(toUpperCase(c))` of the simple mappings, which `UNICODE_CASE` compares. */
  lazy val javaKey: CaseMapping =
    val domain = CaseMapping.SimpleUpper.domain.union(CaseMapping.SimpleLower.domain)
    CaseMapping.fromEntries(domain.iterator.map(c => (c, CaseMapping.SimpleLower(CaseMapping.SimpleUpper(c)))))

  /** Java's mapping of a code point of a range to the character closing the range under `UNICODE_CASE`.
    *
    * It is the `C`, `S` and `T` mappings of CaseFolding.txt whose image does not map back to the code point by
    * `toUpperCase` or `toLowerCase`, and `ı` to `I`.
    */
  lazy val javaClosingFold: CaseMapping =
    val turkic = CaseMapping.SimpleFoldTurkic.entries.filter((c, f) => CaseMapping.SimpleFold(c) != f)
    val entries = (CaseMapping.SimpleFold.entries ++ turkic).filter: (c, f) =>
      CaseMapping.SimpleUpper(f) != c && CaseMapping.SimpleLower(f) != c
    // Java 26 adds `ı` to `I` by hand (`GenerateCaseFolding`), as CaseFolding.txt has no mapping from `ı`.
    CaseMapping.fromEntries(entries ++ Iterator((0x131, 0x49)))
