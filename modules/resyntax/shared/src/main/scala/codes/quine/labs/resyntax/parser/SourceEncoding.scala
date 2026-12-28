package codes.quine.labs.resyntax.parser

import codes.quine.labs.resyntax.charset.UnitMode
import codes.quine.labs.resyntax.dialect.Dialect

/** SourceEncoding is how the parser reads the characters of a pattern source. */
enum SourceEncoding:

  /** Text reads the source as characters, by code points or UTF-16 code units (see `FeatureSet.readsAsUnicode`). */
  case Text

  /** Latin1 reads each character as a byte, and rejects a character above `U+00FF` (Python's bytes pattern). */
  case Latin1

  /** UTF8 reads the UTF-8 bytes of the source (PCRE without UTF mode, Perl's byte strings and Ruby's ASCII-8BIT). */
  case UTF8

object SourceEncoding:

  /** Returns the encoding of a source in the dialect whose input is in the unit mode. */
  def from(dialect: Dialect, unitMode: UnitMode): SourceEncoding =
    if unitMode != UnitMode.Byte then Text
    else if dialect.isPython || dialect.isPythonRegex then Latin1
    else UTF8
