package codes.quine.labs.resyntax.dialect

/** UsageKind is how a program uses a pattern, which changes the cost of the matching.
  *
  * The `usage` setting of a dialect (e.g. `Dialect.Python.Usage`) has the kinds that the dialect's API has.
  */
enum UsageKind:

  /** Auto is `MatchLoop` with the `g` flag of JavaScript and Perl, and `Match` otherwise. */
  case Auto

  /** Match searches for the first match from each position of the input (e.g. Python's `search`). */
  case Match

  /** PrefixMatch tries a match only at the start of the input (e.g. Python's `match`), as `\A(?:P)` does. */
  case PrefixMatch

  /** FullMatch takes only a match of the whole input (e.g. Python's `fullmatch`), as `\A(?:P)\z` does. */
  case FullMatch

  /** MatchLoop repeats the search from the end of the last match (e.g. Python's `finditer`). */
  case MatchLoop

  /** ContiguousMatchLoop repeats a match only at the end of the last match (e.g. a loop of Python's `match`). */
  case ContiguousMatchLoop

  def name: String = this match
    case Auto                => "auto"
    case Match               => "match"
    case PrefixMatch         => "prefix-match"
    case FullMatch           => "full-match"
    case MatchLoop           => "match-loop"
    case ContiguousMatchLoop => "contiguous-match-loop"
