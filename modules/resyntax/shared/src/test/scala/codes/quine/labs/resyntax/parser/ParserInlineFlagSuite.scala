package codes.quine.labs.resyntax.parser
import codes.quine.labs.resyntax.ast.CommandKind
import codes.quine.labs.resyntax.ast.CommandKind.*
import codes.quine.labs.resyntax.ast.ExpectedNodes.*
import codes.quine.labs.resyntax.ast.FlagSet
import codes.quine.labs.resyntax.ast.FlagSetDiff
import codes.quine.labs.resyntax.ast.GroupKind
import codes.quine.labs.resyntax.dialect.Dialect.*

class ParserInlineFlagSuite extends munit.FunSuite with ParserHelper:

  check("(?i)", "", DotNet(), Java(), PCRE(), Perl(), Python(), Ruby()):
    Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(ignoreCase = true), None)))
  check("(?m)", "", DotNet(), Java(), PCRE(), Perl(), Python(), Ruby()):
    Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(multiline = true), None)))
  check("(?x)", "", DotNet(), Java(), PCRE(), Perl(), Python(), Ruby()):
    Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(verbose = true), None)))
  check("(?J)", "", PCRE()):
    Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(dupNames = true), None)))
  error("(?J)", "", DotNet(), Java(), Perl(), Python(), Ruby())("Invalid flag at 2")
  check("(?L)", "", Python(Python.Type.Bytes)):
    Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(localeUpper = true), None)))
  error("(?L)", "", DotNet(), Java(), PCRE(), Perl(), Python(), Ruby())("Invalid flag at 2")
  check("(?U)", "", Java()):
    Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(ungreedy = true), None)))
  check("(?U)", "", PCRE()):
    Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(ungreedy = true), None)))
  error("(?U)", "", DotNet(), Perl(), Python(), Ruby())("Invalid flag at 2")
  check("(?a)", "", PCRE(), Perl(), Python(), Ruby()):
    Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(ascii = true), None)))
  error("(?a)", "", DotNet(), Java())("Invalid flag at 2")
  check("(?aD)", "", PCRE())(Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(asciiDigit = true), None))))
  check("(?aP)", "", PCRE())(Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(asciiPOSIX = true), None))))
  check("(?aS)", "", PCRE())(Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(asciiSpace = true), None))))
  check("(?aT)", "", PCRE())(Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(asciiPOSIXDigit = true), None))))
  check("(?aW)", "", PCRE())(Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(asciiWord = true), None))))
  checkSameTree("(?aDa)", "(?aaD)", "", PCRE()):
    Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(ascii = true, asciiDigit = true), None)))
  checkSameTree("(?aU)", "(?Ua)", "", PCRE()):
    Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(ascii = true, ungreedy = true), None)))
  check("(?a-aD)", "", PCRE()):
    Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(ascii = true), Some(FlagSet(asciiDigit = true)))))
  check("(?-aW:a)", "", PCRE()):
    Group(GroupKind.InlineFlag(FlagSetDiff(FlagSet(), Some(FlagSet(asciiWord = true)))), Literal('a'))
  check("(?^aS)", "", PCRE())(Command(CommandKind.ResetFlag(FlagSet(asciiSpace = true))))
  error("(?aDS)", "", PCRE())("Invalid flag at 4")
  error("(?aD)", "", Perl(), Python(), Ruby())("Invalid flag at 3")
  check("(?c)", "", Java(), Perl()):
    Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(continue = true), None)))
  error("(?c)", "", DotNet(), PCRE(), Python(), Ruby())("Invalid flag at 2")
  check("(?d)", "", Java(), Perl(), Ruby()):
    Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(hasIndices = true), None)))
  error("(?d)", "", DotNet(), PCRE(), Python())("Invalid flag at 2")
  check("(?g)", "", Perl()):
    Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(global = true), None)))
  error("(?g)", "", DotNet(), Java(), PCRE(), Python(), Ruby())("Invalid flag at 2")
  check("(?l)", "", Perl()):
    Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(localeLower = true), None)))
  error("(?l)", "", DotNet(), Java(), PCRE(), Python(), Ruby())("Invalid flag at 2")
  check("(?n)", "", DotNet(), PCRE(), Perl()):
    Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(explicitCapture = true), None)))
  error("(?n)", "", Java(), Python(), Ruby())("Invalid flag at 2")
  check("(?o)", "", Perl()):
    Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(once = true), None)))
  error("(?o)", "", DotNet(), Java(), PCRE(), Python(), Ruby())("Invalid flag at 2")
  check("(?p)", "", Perl()):
    Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(preserve = true), None)))
  error("(?p)", "", DotNet(), Java(), PCRE(), Python(), Ruby())("Invalid flag at 2")
  check("(?r)", "", PCRE()):
    Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(nonDestructive = true), None)))
  error("(?r)", "", DotNet(), Java(), Perl(), Python(), Ruby())("Invalid flag at 2")
  check("(?s)", "", DotNet(), Java(), PCRE(), Perl(), Python()):
    Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(dotAll = true), None)))
  error("(?s)", "", Ruby())("Invalid flag at 2")
  check("(?u)", "", Java(), Perl(), Python(), Ruby()):
    Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(unicode = true), None)))
  error("(?u)", "", DotNet(), PCRE())("Invalid flag at 2")
  error("(?u)", "", Python(Python.Type.Bytes))("Invalid flag at 2")
  checkSameTree("(?i-m+s-x)", "(?is-mx)", "", DotNet()):
    Command(
      CommandKind.InlineFlag(
        FlagSetDiff(FlagSet(ignoreCase = true, dotAll = true), Some(FlagSet(multiline = true, verbose = true)))
      )
    )
  check("(?+)", "", DotNet())(Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(), None))))
  error("(?i-m-s)", "", Java(), PCRE(), Perl())("Invalid flag at 5")
  error("(?i-m-s)", "", Ruby())("Invalid flag at 6")
  checkSameTree("(?i-m-x)", "(?i-mx)", "", Ruby()):
    Command(
      CommandKind.InlineFlag(FlagSetDiff(FlagSet(ignoreCase = true), Some(FlagSet(multiline = true, verbose = true))))
    )
  checkSameTree("(?--i:a)", "(?-i:a)", "", Ruby()):
    Group(GroupKind.InlineFlag(FlagSetDiff(FlagSet(), Some(FlagSet(ignoreCase = true)))), Literal('a'))
  error("(?--i)", "", Java(), PCRE(), Perl())("Invalid group at 3")
  error("(?<\ud835\udc65>a)", "", DotNet())("Invalid identifier at 3")
  check("(?xx)", "", PCRE(), Perl()):
    Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(verbose = true, verboseMore = true), None)))
  checkSameTree("(?xx)", "(?x)", "", DotNet(), Java(), Python(), Ruby()):
    Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(verbose = true), None)))

  // Java skips whitespace and comments around the flags, and reads an `x` at once (checked with Java).
  checkSameTree("(?i m)", "(?im)", "x", Java()):
    Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(ignoreCase = true, multiline = true), None)))
  checkSameTree("(?i - m)", "(?i-m)", "x", Java()):
    Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(ignoreCase = true), Some(FlagSet(multiline = true)))))
  checkSameTree("(?i :a)", "(?i:a)", "x", Java()):
    Group(GroupKind.InlineFlag(FlagSetDiff(FlagSet(ignoreCase = true), None)), Literal('a'))
  checkSameTree("(?- i)", "(?-i)", "x", Java()):
    Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(), Some(FlagSet(ignoreCase = true)))))
  checkSameTree("(?x i)", "(?ix)", "", Java()):
    Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(ignoreCase = true, verbose = true), None)))
  error("(?i x)", "", Java())("Invalid flag at 3")
  error("(?i-x m)", "x", Java())("Invalid flag at 5")
  error("(?-x i)", "x", Java())("Invalid group at 4")
  error("(?i m)", "x", PCRE(), Perl(), Python(), Ruby())("Invalid flag at 3")
  checkSameTree("(?I)", "(?i)", "", DotNet()):
    Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(ignoreCase = true), None)))
  error("(?I)", "", Java(), PCRE(), Perl(), Python(), Ruby())("Invalid flag at 2")
  check("(?)", "", Java(), PCRE(), Perl())(Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(), None))))
  error("(?)", "", DotNet(), Python(), Ruby())("Invalid flag at 2")
  check("(?-)", "", DotNet(), Java(), PCRE(), Perl(), Ruby()):
    Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(), Some(FlagSet()))))
  error("(?-:a)", "", JavaScript(), Python())("Invalid flag at 3")
  check("(?i-:a)", "", DotNet(), Java(), JavaScript(), PCRE(), Perl(), Ruby()):
    Group(GroupKind.InlineFlag(FlagSetDiff(FlagSet(ignoreCase = true), Some(FlagSet()))), Literal('a'))
  error("(?i-:a)", "", Python())("Invalid flag at 4")
  // The order of the flags is not kept.
  checkSameTree("(?mi)", "(?im)", "", DotNet(), Java(), PCRE(), Perl(), Python()):
    Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(ignoreCase = true, multiline = true), None)))
  checkSameTree("(?-xi:a)", "(?-ix:a)", "", DotNet(), Java(), PCRE(), Perl(), Python(), Ruby()):
    Group(GroupKind.InlineFlag(FlagSetDiff(FlagSet(), Some(FlagSet(ignoreCase = true, verbose = true)))), Literal('a'))
  checkSameTree("(?ii)", "(?i)", "", DotNet(), Java(), PCRE(), Perl(), Python(), Ruby()):
    Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(ignoreCase = true), None)))
  error("(?ii:a)", "", JavaScript())("Duplicated flag at 3")
  check("(?i-i)", "", DotNet(), Java(), PCRE(), Perl(), Ruby()):
    Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(ignoreCase = true), Some(FlagSet(ignoreCase = true)))))
  error("(?i-i:a)", "", JavaScript(), Python())("Invalid flag at 4")
  checkSameTree("(?aa)", "(?a)", "", PCRE(), Python(), Ruby()):
    Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(ascii = true), None)))
  check("(?aa)", "", Perl()):
    Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(ascii = true, asciiRestrict = true), None)))
  error("(?aaa)", "", Perl())("Duplicated flag at 4")
  error("(?uu)", "", Perl())("Duplicated flag at 3")
  // Onigmo's last character set flag wins: `/(?au)\w/` matches `é`, but `/(?ua)\w/` does not.
  checkSameTree("(?au)", "(?u)", "", Ruby())(
    Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(unicode = true), None)))
  )
  checkSameTree("(?ua)", "(?a)", "", Ruby())(Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(ascii = true), None))))
  checkSameTree("(?ad)", "(?d)", "", Ruby()):
    Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(hasIndices = true), None)))
  checkSameTree("(?ia)", "(?ai)", "", Ruby()):
    Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(ignoreCase = true, ascii = true), None)))
  error("(?au)", "", Perl(), Python())("Invalid flag at 3")
  check("(?-a:a)", "", PCRE()):
    Group(GroupKind.InlineFlag(FlagSetDiff(FlagSet(), Some(FlagSet(ascii = true)))), Literal('a'))
  error("(?-a:a)", "", Perl(), Python(), Ruby())("Invalid flag at 3")
  check("(?im-s:a)", "", JavaScript()):
    Group(
      GroupKind.InlineFlag(FlagSetDiff(FlagSet(ignoreCase = true, multiline = true), Some(FlagSet(dotAll = true)))),
      Literal('a')
    )
  error("(?x:a)", "", JavaScript())("Invalid flag at 2")
  error("(?i)", "", JavaScript())("Invalid group at 0")
  checkSameTree("(?i)(?#x)(?m)a", "(?i)(?m)a", "", Python()):
    Sequence(
      Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(ignoreCase = true), None))),
      Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(multiline = true), None))),
      Literal('a')
    )
  checkSameTree("(?x) (?i)a", "(?x)(?i)a", "", Python()):
    Sequence(
      Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(verbose = true), None))),
      Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(ignoreCase = true), None))),
      Literal('a')
    )
  error("a(?i)", "", Python())("Inline flag not at the start at 1")
  error("a|(?i)", "", Python())("Inline flag not at the start at 2")
  error("((?i))", "", Python())("Inline flag not at the start at 1")
  check("a(?x)b|c", "", DotNet(), Java(), PCRE(), Perl()):
    Disjunction(
      Sequence(Literal('a'), Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(verbose = true), None))), Literal('b')),
      Literal('c')
    )
  check("a(?x)b|c", "", Ruby()):
    Sequence(
      Literal('a'),
      Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(verbose = true), None))),
      Disjunction(Literal('b'), Literal('c'))
    )
  check("(?x:a)", "", DotNet(), Java(), PCRE(), Perl(), Python(), Ruby()):
    Group(GroupKind.InlineFlag(FlagSetDiff(FlagSet(verbose = true), None)), Literal('a'))
  checkSameTree(" (?x: a ) ", " (?x:a) ", "", DotNet(), Java(), PCRE(), Perl(), Python(), Ruby()):
    Sequence(
      Literal(' '),
      Group(GroupKind.InlineFlag(FlagSetDiff(FlagSet(verbose = true), None)), Literal('a')),
      Literal(' ')
    )
  check("(?x-i)", "", DotNet(), Java(), PCRE(), Perl(), Ruby()):
    Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(verbose = true), Some(FlagSet(ignoreCase = true)))))
  error("(?x-i)", "", Python())("Invalid group at 0")
  check("(?x-i:a)", "", DotNet(), Java(), PCRE(), Perl(), Python(), Ruby()):
    Group(GroupKind.InlineFlag(FlagSetDiff(FlagSet(verbose = true), Some(FlagSet(ignoreCase = true)))), Literal('a'))

  error("a(?i)*", "", DotNet(), Java(), PCRE(), Perl())("Nothing to repeat at 5")

  error("(?i", "", Java(), PCRE(), Ruby())("Invalid flag at 3")
  error("(?i!)", "", DotNet(), Ruby())("Invalid flag at 3")
  error("(?i-m!)", "", DotNet(), Ruby())("Invalid flag at 5")

  // python-regex's inline flags, whose global ones (`b`, `e`, `p`, `r`, `V0` and `V1`) cannot be removed.
  for (flags, flagSet) <- Seq(
      "b" -> FlagSet(bestMatch = true),
      "e" -> FlagSet(evaluate = true),
      "f" -> FlagSet(fullCase = true),
      "p" -> FlagSet(preserve = true),
      "r" -> FlagSet(nonDestructive = true),
      "w" -> FlagSet(word = true),
      "L" -> FlagSet(localeUpper = true),
      "V0" -> FlagSet(version0 = true)
    )
  do check(s"(?$flags)", "", PythonRegex())(Command(CommandKind.InlineFlag(FlagSetDiff(flagSet, None))))
  check("(?u)", "", PythonRegex(Python.Type.Bytes)):
    Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(unicode = true), None)))
  check("(?)a", "", PythonRegex()):
    Sequence(Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(), None))), Literal('a'))
  check("a(?i)b", "", PythonRegex()):
    Sequence(Literal('a'), Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(ignoreCase = true), None))), Literal('b'))
  checkSameTree("(?V 1)", "(?V1)", "x", PythonRegex()):
    Command(CommandKind.InlineFlag(FlagSetDiff(FlagSet(version1 = true), None)))
  check("(?r:a)", "", PythonRegex()):
    Group(GroupKind.InlineFlag(FlagSetDiff(FlagSet(nonDestructive = true), None)), Literal('a'))
  error("(?V2)", "", PythonRegex())("Invalid flag at 2")
  error("(?V", "", PythonRegex())("Invalid flag at 2")
  for c <- Seq('V', 'b', 'e', 'f', 'w') do error(s"(?$c)", "", Python())("Invalid flag at 2")
  error("(?-r)", "", PythonRegex())("Invalid flag at 3")
  error("(?i-V1)", "", PythonRegex())("Invalid flag at 4")
  error("(?i-i)", "", PythonRegex())("Invalid flag at 4")
  error("(?-)", "", PythonRegex())("Invalid flag at 3")
  error("(?i-:a)", "", PythonRegex())("Invalid flag at 4")

  // ICU's inline flags are `dimswx` and `u`, which skip whitespace only when `x` is on before them.
  checkSameTree("(?dimswux)", "(?dimsuwx)", "", ICU()):
    val flagSet = FlagSet(
      hasIndices = true,
      ignoreCase = true,
      multiline = true,
      dotAll = true,
      word = true,
      unicode = true,
      verbose = true
    )
    Command(InlineFlag(FlagSetDiff(flagSet, None)))
  checkSameTree("(?i x)", "(?ix)", "x", ICU())(
    Command(InlineFlag(FlagSetDiff(FlagSet(ignoreCase = true, verbose = true), None)))
  )
  error("(?x i)", "", ICU())("Invalid flag at 3")
  error("(?)", "", ICU())("Invalid flag at 2")
  checkSameTree("(?-i-i)", "(?-i)", "", ICU())(
    Command(InlineFlag(FlagSetDiff(FlagSet(), Some(FlagSet(ignoreCase = true)))))
  )

  // Boost.Regex's inline flags are `imsx`.
  check("(?imsx-imsx)", "", BoostRegex()):
    val flagSet = FlagSet(ignoreCase = true, multiline = true, dotAll = true, verbose = true)
    Command(InlineFlag(FlagSetDiff(flagSet, Some(flagSet))))
  check("(?-)", "", BoostRegex())(Command(InlineFlag(FlagSetDiff(FlagSet(), Some(FlagSet())))))
  error("(?)", "", BoostRegex())("Invalid flag at 2")
  error("(?n)", "", BoostRegex())("Invalid flag at 2")
  error("(?p)", "", BoostRegex())("Invalid flag at 2")
  error("(?^i)", "", BoostRegex())("Invalid group at 2")
  error("(?i-m-s)", "", BoostRegex())("Invalid flag at 5")
