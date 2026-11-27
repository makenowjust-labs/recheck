package codes.quine.labs.recheck
package repair

import codes.quine.labs.resyntax.ast.FlagSet
import codes.quine.labs.resyntax.charset.UnitMode
import codes.quine.labs.resyntax.dialect.Dialect

/** RepairFeatureSet is the syntax of a dialect that the edits of repairs write. */
private[repair] final case class RepairFeatureSet(
    /** The unit of the input. */
    mode: UnitMode,
    // Boost.Regex, ICU, Java, PCRE, Perl, Python, python-regex, Ruby
    hasPossessiveBacktrackStrategy: Boolean,
    // Boost.Regex, ICU, Java, PCRE, Perl, Python, python-regex
    hasPossessiveCurlyBacktrackStrategy: Boolean,
    // .NET, Boost.Regex, ICU, Java, PCRE, Perl, Python, python-regex, Ruby
    hasAtomicGroup: Boolean,
    // Boost.Regex, PCRE, Perl, python-regex, Ruby
    hasBackslashCut: Boolean,
    // Boost.Regex, ICU, Java, PCRE, Perl
    hasBackslashXBracket: Boolean,
    // JavaScript (with `uv`), Ruby
    hasBackslashUnicodeBracket: Boolean,
    // .NET, ICU, Java, JavaScript, Python (`str`), python-regex, Ruby
    hasBackslashUnicodeHex: Boolean,
    // ICU, Python (`str`), python-regex
    hasBackslashUnicodeHex8: Boolean
)

private[repair] object RepairFeatureSet:

  def from(dialect: Dialect, flagSet: FlagSet, mode: UnitMode): RepairFeatureSet =
    import dialect.*

    val isByte = mode == UnitMode.Byte
    val isUnicode = flagSet.unicode || flagSet.unicodeSets || (isPCRE && mode.isCodePoint)

    RepairFeatureSet(
      mode = mode,
      hasPossessiveBacktrackStrategy =
        isBoostRegex || isICU || isJava || isPCRE || isPerl || isPython || isPythonRegex || isRuby,
      hasPossessiveCurlyBacktrackStrategy =
        isBoostRegex || isICU || isJava || isPCRE || isPerl || isPython || isPythonRegex,
      hasAtomicGroup =
        isDotNet || isBoostRegex || isICU || isJava || isPCRE || isPerl || isPython || isPythonRegex || isRuby,
      hasBackslashCut = isBoostRegex || isPCRE || isPerl || isPythonRegex || isRuby,
      hasBackslashXBracket = isBoostRegex || isICU || isJava || isPCRE || isPerl,
      hasBackslashUnicodeBracket = (isJavaScript && isUnicode) || isRuby,
      hasBackslashUnicodeHex =
        isDotNet || isICU || isJava || isJavaScript || (isPython && !isByte) || isPythonRegex || isRuby,
      hasBackslashUnicodeHex8 = isICU || (isPython && !isByte) || isPythonRegex
    )
