package codes.quine.labs.resyntax.parser

import codes.quine.labs.resyntax.ast.SyntaxNode
import codes.quine.labs.resyntax.charset.UnitMode

/** ParseResult is the syntax tree of a pattern, with how the engine reads the input and the source, which the source
  * may decide (e.g. PCRE's `(*UTF)`).
  */
final case class ParseResult(
    /** The root of the syntax tree, whose text is the source. */
    root: SyntaxNode,
    /** The unit of the input. */
    unitMode: UnitMode,
    /** How the engine reads the characters of the source. */
    sourceEncoding: SourceEncoding
)
