package codes.quine.labs.resyntax.dialect

/** Dialect is a regular expression dialect specifier, with the settings of the dialect that do not come from the
  * pattern or its flags.
  */
enum Dialect:

  /** JavaScript specifies JavaScript (ECMA-262) dialect, whose `usage` is how the program uses the pattern. */
  case JavaScript(usage: JavaScript.Usage = JavaScript.Usage.Auto)

  /** Java specifies Java dialect, whose `usage` is how the program uses the pattern. */
  case Java(usage: Java.Usage = Java.Usage.Auto)

  /** DotNet specifies .NET dialect, whose `usage` is how the program uses the pattern. */
  case DotNet(usage: DotNet.Usage = DotNet.Usage.Auto)

  /** PCRE specifies PCRE dialect, as PHP's `preg_*` functions use it, whose `usage` is how the program uses the
    * pattern.
    *
    * It has no encoding: `u` or `(*UTF)` reads UTF-8, and the others read bytes.
    */
  case PCRE(usage: PCRE.Usage = PCRE.Usage.Auto)

  /** Python specifies Python dialect, whose `type` is the string type of the pattern and its input, and `usage` is how
    * the program uses the pattern.
    */
  case Python(`type`: Python.Type = Python.Type.Str, usage: Python.Usage = Python.Usage.Auto)

  /** PythonRegex specifies the dialect of Python's third-party `regex` package, whose `type` is the string type of the
    * pattern and its input, and `usage` is how the program uses the pattern.
    */
  case PythonRegex(`type`: Python.Type = Python.Type.Str, usage: Python.Usage = Python.Usage.Auto)

  /** Ruby specifies Ruby dialect, whose `encoding` is the encoding of the regexp, and `usage` is how the program uses
    * the regexp.
    */
  case Ruby(encoding: Ruby.Encoding = Ruby.Encoding.UTF8, usage: Ruby.Usage = Ruby.Usage.Auto)

  /** Perl specifies Perl dialect, where `source` is how the pattern is given, and `usage` is how the program uses the
    * pattern.
    *
    * With `utf8`, the program has `use utf8` and its strings are text with the UTF-8 flag (e.g. decoded input), which
    * match code points with Unicode rules. Otherwise, they are byte strings, whose non-ASCII literals are UTF-8 bytes.
    */
  case Perl(utf8: Boolean = true, source: PerlSource = PerlSource.Literal, usage: Perl.Usage = Perl.Usage.Auto)

  /** ICU specifies the dialect of ICU4C's regular expressions (`uregex` and `icu::RegexPattern`), which match UTF-16
    * strings, and `usage` is how the program uses the pattern.
    */
  case ICU(usage: ICU.Usage = ICU.Usage.Auto)

  /** BoostRegex specifies the dialect of Boost.Regex's perl syntax (`boost::regex_constants::perl`), whose `type` is
    * the character type of the pattern and its input, and `usage` is how the program uses the pattern.
    */
  case BoostRegex(`type`: BoostRegex.Type = BoostRegex.Type.Char, usage: BoostRegex.Usage = BoostRegex.Usage.Auto)

  def name: String = this match
    case _: JavaScript  => "javascript"
    case _: Java        => "java"
    case _: DotNet      => "dotnet"
    case _: PCRE        => "pcre"
    case _: Python      => "python"
    case _: PythonRegex => "python-regex"
    case _: Ruby        => "ruby"
    case _: Perl        => "perl"
    case _: ICU         => "icu"
    case _: BoostRegex  => "boost-regex"

  /** Returns the kind of the `usage` setting, or `None` for `Auto`. */
  def usageKind: Option[UsageKind] = this match
    case JavaScript(usage)     => usage.kind
    case Java(usage)           => usage.kind
    case DotNet(usage)         => usage.kind
    case PCRE(usage)           => usage.kind
    case Python(_, usage)      => usage.kind
    case PythonRegex(_, usage) => usage.kind
    case Ruby(_, usage)        => usage.kind
    case Perl(_, _, usage)     => usage.kind
    case ICU(usage)            => usage.kind
    case BoostRegex(_, usage)  => usage.kind

  /** Returns the dialect with the usage `MatchLoop`. */
  def withMatchLoop: Dialect = this match
    case _: JavaScript         => JavaScript(JavaScript.Usage.MatchLoop)
    case _: Java               => Java(Java.Usage.MatchLoop)
    case _: DotNet             => DotNet(DotNet.Usage.MatchLoop)
    case _: PCRE               => PCRE(PCRE.Usage.MatchLoop)
    case Python(tpe, _)        => Python(tpe, Python.Usage.MatchLoop)
    case PythonRegex(tpe, _)   => PythonRegex(tpe, Python.Usage.MatchLoop)
    case Ruby(encoding, _)     => Ruby(encoding, Ruby.Usage.MatchLoop)
    case Perl(utf8, source, _) => Perl(utf8, source, Perl.Usage.MatchLoop)
    case _: ICU                => ICU(ICU.Usage.MatchLoop)
    case BoostRegex(tpe, _)    => BoostRegex(tpe, BoostRegex.Usage.MatchLoop)

  def isJavaScript: Boolean = this match
    case _: JavaScript => true
    case _             => false

  def isJava: Boolean = this match
    case _: Java => true
    case _       => false

  def isDotNet: Boolean = this match
    case _: DotNet => true
    case _         => false

  def isPCRE: Boolean = this match
    case _: PCRE => true
    case _       => false

  def isPython: Boolean = this match
    case _: Python => true
    case _         => false

  def isPythonRegex: Boolean = this match
    case _: PythonRegex => true
    case _              => false

  def isRuby: Boolean = this match
    case _: Ruby => true
    case _       => false

  def isPerl: Boolean = this match
    case _: Perl => true
    case _       => false

  def isICU: Boolean = this match
    case _: ICU => true
    case _      => false

  def isBoostRegex: Boolean = this match
    case _: BoostRegex => true
    case _             => false

object Dialect:

  /** Returns the dialect with its default settings. */
  def of(name: String): Option[Dialect] = name match
    case "javascript"   => Some(JavaScript())
    case "java"         => Some(Java())
    case "dotnet"       => Some(DotNet())
    case "pcre"         => Some(PCRE())
    case "python"       => Some(Python())
    case "python-regex" => Some(PythonRegex())
    case "ruby"         => Some(Ruby())
    case "perl"         => Some(Perl())
    case "icu"          => Some(ICU())
    case "boost-regex"  => Some(BoostRegex())
    case _              => None

  object JavaScript:

    /** Usage is how a JavaScript program uses the pattern. */
    enum Usage:

      /** Auto is `MatchLoop` with the `g` flag, and `Match` without it. */
      case Auto

      /** Match is `RegExp#exec` (and `RegExp#test`). */
      case Match

      /** MatchLoop is `String#matchAll` (and `String#replaceAll` and the other methods with the `g` flag). */
      case MatchLoop

      def kind: Option[UsageKind] = this match
        case Auto      => None
        case Match     => Some(UsageKind.Match)
        case MatchLoop => Some(UsageKind.MatchLoop)

      def name: String = kind.fold("auto")(_.name)

    object Usage:

      def of(name: String): Option[Usage] = values.find(_.name == name)

  object Java:

    /** Usage is how a Java program uses the pattern. */
    enum Usage:

      /** Auto is `Match`. */
      case Auto

      /** Match is `Matcher#find`. */
      case Match

      /** PrefixMatch is `Matcher#lookingAt`. */
      case PrefixMatch

      /** FullMatch is `Matcher#matches` (and `String#matches`). */
      case FullMatch

      /** MatchLoop is a loop of `Matcher#find` (and `Matcher#replaceAll` and `Pattern#split`). */
      case MatchLoop

      /** ContiguousMatchLoop is a loop of `Matcher#lookingAt` from the end of the last match. */
      case ContiguousMatchLoop

      def kind: Option[UsageKind] = this match
        case Auto                => None
        case Match               => Some(UsageKind.Match)
        case PrefixMatch         => Some(UsageKind.PrefixMatch)
        case FullMatch           => Some(UsageKind.FullMatch)
        case MatchLoop           => Some(UsageKind.MatchLoop)
        case ContiguousMatchLoop => Some(UsageKind.ContiguousMatchLoop)

      def name: String = kind.fold("auto")(_.name)

    object Usage:

      def of(name: String): Option[Usage] = values.find(_.name == name)

  object DotNet:

    /** Usage is how a .NET program uses the pattern. */
    enum Usage:

      /** Auto is `Match`. */
      case Auto

      /** Match is `Regex.Match` (and `Regex.IsMatch`). */
      case Match

      /** MatchLoop is `Regex.Matches` (and `Regex.Replace` and `Regex.Split`). */
      case MatchLoop

      def kind: Option[UsageKind] = this match
        case Auto      => None
        case Match     => Some(UsageKind.Match)
        case MatchLoop => Some(UsageKind.MatchLoop)

      def name: String = kind.fold("auto")(_.name)

    object Usage:

      def of(name: String): Option[Usage] = values.find(_.name == name)

  object PCRE:

    /** Usage is how a PHP program uses the pattern. */
    enum Usage:

      /** Auto is `Match`. */
      case Auto

      /** Match is `preg_match`. */
      case Match

      /** MatchLoop is `preg_match_all` (and `preg_replace` and `preg_split`). */
      case MatchLoop

      def kind: Option[UsageKind] = this match
        case Auto      => None
        case Match     => Some(UsageKind.Match)
        case MatchLoop => Some(UsageKind.MatchLoop)

      def name: String = kind.fold("auto")(_.name)

    object Usage:

      def of(name: String): Option[Usage] = values.find(_.name == name)

  object Python:

    /** Type is the string type of a Python pattern and its input. */
    enum Type:

      /** Str is a `str` pattern, which matches code points. */
      case Str

      /** Bytes is a `bytes` pattern, which matches bytes. */
      case Bytes

      def name: String = this match
        case Str   => "str"
        case Bytes => "bytes"

    object Type:

      def of(name: String): Option[Type] = values.find(_.name == name)

    /** Usage is how a Python program uses the pattern. */
    enum Usage:

      /** Auto is `Match`. */
      case Auto

      /** Match is `search`. */
      case Match

      /** PrefixMatch is `match` (and `prefixmatch`). */
      case PrefixMatch

      /** FullMatch is `fullmatch`. */
      case FullMatch

      /** MatchLoop is `finditer` (and `findall`, `sub` and `split`). */
      case MatchLoop

      /** ContiguousMatchLoop is a loop of `match` from the end of the last match. */
      case ContiguousMatchLoop

      def kind: Option[UsageKind] = this match
        case Auto                => None
        case Match               => Some(UsageKind.Match)
        case PrefixMatch         => Some(UsageKind.PrefixMatch)
        case FullMatch           => Some(UsageKind.FullMatch)
        case MatchLoop           => Some(UsageKind.MatchLoop)
        case ContiguousMatchLoop => Some(UsageKind.ContiguousMatchLoop)

      def name: String = kind.fold("auto")(_.name)

    object Usage:

      def of(name: String): Option[Usage] = values.find(_.name == name)

  object Ruby:

    /** Encoding is the encoding of a Ruby regexp. */
    enum Encoding:

      /** UTF8 is UTF-8, which matches code points. */
      case UTF8

      /** ASCII8Bit is ASCII-8BIT (as `n` makes), which matches bytes. */
      case ASCII8Bit

      def name: String = this match
        case UTF8      => "UTF-8"
        case ASCII8Bit => "ASCII-8BIT"

    object Encoding:

      def of(name: String): Option[Encoding] = values.find(_.name == name)

    /** Usage is how a Ruby program uses the pattern. */
    enum Usage:

      /** Auto is `Match`. */
      case Auto

      /** Match is `Regexp#match` (and `=~` and `match?`). */
      case Match

      /** PrefixMatch is `String#start_with?`. */
      case PrefixMatch

      /** MatchLoop is `String#scan` (and `String#gsub` and `String#split`). */
      case MatchLoop

      /** ContiguousMatchLoop is a loop of `StringScanner#scan`. */
      case ContiguousMatchLoop

      def kind: Option[UsageKind] = this match
        case Auto                => None
        case Match               => Some(UsageKind.Match)
        case PrefixMatch         => Some(UsageKind.PrefixMatch)
        case MatchLoop           => Some(UsageKind.MatchLoop)
        case ContiguousMatchLoop => Some(UsageKind.ContiguousMatchLoop)

      def name: String = kind.fold("auto")(_.name)

    object Usage:

      def of(name: String): Option[Usage] = values.find(_.name == name)

  object Perl:

    /** Usage is how a Perl program uses the pattern. */
    enum Usage:

      /** Auto is `MatchLoop` with the `g` flag, and `Match` without it. */
      case Auto

      /** Match is `=~` without the `g` flag. */
      case Match

      /** MatchLoop is a loop of `=~` with the `g` flag (and `s///g` and `split`). */
      case MatchLoop

      def kind: Option[UsageKind] = this match
        case Auto      => None
        case Match     => Some(UsageKind.Match)
        case MatchLoop => Some(UsageKind.MatchLoop)

      def name: String = kind.fold("auto")(_.name)

    object Usage:

      def of(name: String): Option[Usage] = values.find(_.name == name)

  object ICU:

    /** Usage is how an ICU program uses the pattern. */
    enum Usage:

      /** Auto is `Match`. */
      case Auto

      /** Match is `uregex_find`. */
      case Match

      /** PrefixMatch is `uregex_lookingAt`. */
      case PrefixMatch

      /** FullMatch is `uregex_matches`. */
      case FullMatch

      /** MatchLoop is a loop of `uregex_findNext` (and `uregex_replaceAll` and `uregex_split`). */
      case MatchLoop

      /** ContiguousMatchLoop is a loop of `uregex_lookingAt` from the end of the last match. */
      case ContiguousMatchLoop

      def kind: Option[UsageKind] = this match
        case Auto                => None
        case Match               => Some(UsageKind.Match)
        case PrefixMatch         => Some(UsageKind.PrefixMatch)
        case FullMatch           => Some(UsageKind.FullMatch)
        case MatchLoop           => Some(UsageKind.MatchLoop)
        case ContiguousMatchLoop => Some(UsageKind.ContiguousMatchLoop)

      def name: String = kind.fold("auto")(_.name)

    object Usage:

      def of(name: String): Option[Usage] = values.find(_.name == name)

  object BoostRegex:

    /** Type is the character type of a Boost.Regex pattern and its input. */
    enum Type:

      /** Char is `boost::regex` over `char`, which matches bytes and classifies them in the C locale. */
      case Char

      /** U32Regex is `boost::u32regex`, which matches code points and classifies them by ICU. */
      case U32Regex

      def name: String = this match
        case Char     => "char"
        case U32Regex => "u32regex"

    object Type:

      def of(name: String): Option[Type] = values.find(_.name == name)

    /** Usage is how a Boost.Regex program uses the pattern. */
    enum Usage:

      /** Auto is `Match`. */
      case Auto

      /** Match is `regex_search` (and `u32regex_search`). */
      case Match

      /** PrefixMatch is `regex_search` (and `u32regex_search`) with `match_continuous`. */
      case PrefixMatch

      /** FullMatch is `regex_match` (and `u32regex_match`). */
      case FullMatch

      /** MatchLoop is `regex_iterator` (and `regex_replace` and `regex_token_iterator`). */
      case MatchLoop

      /** ContiguousMatchLoop is a loop of `regex_search` with `match_continuous` from the end of the last match. */
      case ContiguousMatchLoop

      def kind: Option[UsageKind] = this match
        case Auto                => None
        case Match               => Some(UsageKind.Match)
        case PrefixMatch         => Some(UsageKind.PrefixMatch)
        case FullMatch           => Some(UsageKind.FullMatch)
        case MatchLoop           => Some(UsageKind.MatchLoop)
        case ContiguousMatchLoop => Some(UsageKind.ContiguousMatchLoop)

      def name: String = kind.fold("auto")(_.name)

    object Usage:

      def of(name: String): Option[Usage] = values.find(_.name == name)
