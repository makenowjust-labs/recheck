package codes.quine.labs.resyntax.parser

/** SplitCharacterException is thrown when a character that Perl's lexer makes several of, or that Perl reads by its
  * bytes, is in two nodes (e.g. `ß` of `\p\Uß`, which is `\pSS`).
  *
  * Unlike [[ParsingException]], the pattern may be valid on the engine.
  */
final class SplitCharacterException(val pos: Int) extends Exception:

  override def getMessage: String = s"Character split across nodes at $pos"
