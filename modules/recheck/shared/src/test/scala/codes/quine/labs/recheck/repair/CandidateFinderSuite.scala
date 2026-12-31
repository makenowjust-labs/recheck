package codes.quine.labs.recheck
package repair

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.resyntax.ast.SourceLocation
import codes.quine.labs.resyntax.dialect.Dialect
import codes.quine.labs.resyntax.printer.Printer

class CandidateFinderSuite extends munit.FunSuite:

  given ctx: Context = Context()

  /** Returns the sources of the candidates around every atom of the source with the removed captures and whether each
    * is a fallback, keeping all the captures unless `kept` is given.
    *
    * It checks that each source reads back as the edited tree, which is in the shape that the parser makes, and that
    * the changes of the edit make it.
    */
  def find(
      source: String,
      dialect: Dialect = Dialect.JavaScript(),
      flags: String = "",
      kept: Option[Set[Int]] = None
  ): Seq[(String, Seq[Int], Boolean)] =
    val pattern = Repair.Pattern.parse(source, flags, dialect)
    val kept1 = kept.getOrElse((0 to pattern.ir.captureCount).toSet)
    pattern
      .candidates(Set(SourceLocation(0, source.length)), kept1)
      .map: candidate =>
        val edited = Printer.print(candidate.node)
        assertEquals(Repair.Pattern.parse(edited, flags, dialect).parsed.root.green, candidate.node, edited)
        assertEquals(ChangeFinder.find(pattern.parsed.root.green, candidate.node)(source), edited)
        val indices = pattern.ir.captureGroups.map(group => group.loc -> group.index).toMap
        (edited, candidate.removedCaptures.map(indices), candidate.isFallback)

  /** Returns the sources of the candidates. */
  def edited(source: String, dialect: Dialect = Dialect.JavaScript(), flags: String = ""): Seq[String] =
    find(source, dialect, flags).map(_._1)

  test("CandidateFinder#find: possessive quantifiers and atomic groups"):
    assertEquals(
      edited("a*b", Dialect.Java()),
      Seq("a*+b", "a?b", "ab", "(?<!a)a*b", "(?:(?<!a)a+)?b", "(?:(?<!a)|\\G)a*b")
    )
    assertEquals(
      edited("a{2,}b", Dialect.Java()),
      Seq("a{2,}+b", "a{2}b", "(?<!a)a{2,}b", "(?:(?<!a)|\\G)a{2,}b")
    )
    // Ruby reads `a{2,}+` as a repetition of `a{2,}`, and .NET has no possessive quantifiers.
    assertEquals(edited("a{2,}b", Dialect.Ruby()).head, "(?>a{2,})b")
    assertEquals(edited("a*b", Dialect.DotNet()).head, "(?>a*)b")
    // JavaScript has neither, so a negative look-ahead of the atom comes as a fallback.
    assertEquals(find("a*b").head, ("a*(?!a)b", Seq.empty, true))
    // So does one of alternatives of fixed items, which does not copy a capture.
    assert(clue(find("(?:a|bc)+b")).contains(("(?:a|bc)+(?!a|bc)b", Seq.empty, true)))
    assert(clue(find("(a|bc)+b")).contains(("(a|bc)+(?!a|bc)b", Seq.empty, true)))
    assert(!edited("(?:a|bc)+(?!a|bc)b").exists(_.contains("(?!a|bc)(?!a|bc)")))
    assert(!edited("(?:a|bc+)+b").exists(_.contains("(?!a|bc+)b")))
    assertEquals(
      edited("a*?b", Dialect.Java()),
      Seq("a??b", "ab", "(?<!a)a*?b", "(?:(?<!a)a+?)??b", "(?:(?<!a)|\\G)a*?b")
    )
    assertEquals(edited("a++b", Dialect.Java()), Seq.empty)

  test("CandidateFinder#find: repetitions up to the first of the items after them"):
    assert(clue(edited(".*Mobile.*AspiegelBot")).contains("(?:(?!Mobile).)*Mobile.*AspiegelBot"))
    assert(clue(edited("(?:ab|c)*cd")).contains("(?:(?!cd)(?:ab|c))*cd"))
    assert(clue(edited("(?:\\w+\\s)*foo\\s(?:\\w+\\s)*bar")).contains("(?:(?!foo\\s)\\w+\\s)*foo\\s(?:\\w+\\s)*bar"))
    // The items after it may be out of the group, and a lazy one with a capture is not copied by its minimum.
    assert(clue(edited("(a*)ab")).contains("((?:(?!ab)a)*)ab"))
    assert(!edited("(a)+?b").exists(_.contains("(?!")))
    // `D` that starts with no character of `X` gives none.
    assert(!edited("(?:ab|c)*xd").exists(_.contains("(?!x")))

  test("CandidateFinder#find: the same edits at once"):
    assert(clue(edited("^(.+),(.+),x$", flags = "s")).contains("^(.[^,]*),(.[^,]*),x$"))
    assert(clue(edited("^\\s*,\\s*,x$", Dialect.Java())).contains("^\\s*+,\\s*+,x$"))
    // Different repetitions are not edited at once, nor are the same ones before different items.
    assert(!edited("^(.+),(.*),x$", flags = "s").contains("^(.[^,]*),([^,]*),x$"))
    assert(clue(edited("^(.+),(.+),(.+);x$", flags = "s")).contains("^(.[^,]*),(.[^,]*),(.+);x$"))

  test("CandidateFinder#find: lazy repetitions before a delimiter"):
    assert(clue(edited("<(.*?)>", flags = "s")).contains("<([^>]*)>"))
    // The next item may be after the end of a group, and it may be a repetition reading at least once.
    // The minimum reads the characters of the next item too.
    assert(clue(edited("\\[(.+?)\\]x", flags = "s")).contains("\\[(.[^\\]]*)\\]x"))
    assert(clue(edited("\\[(.{2,}?)\\]x", flags = "s")).contains("\\[(.{2}[^\\]]*)\\]x"))
    assert(clue(edited("x(.*?)\\d+", flags = "s")).contains("x([^0-9]*)\\d+"))
    assert(clue(edited("x(.*?)\\d{2}", flags = "s")).contains("x([^0-9]*)\\d{2}"))
    assert(clue(edited("x(.*?)\\d{1,3}", flags = "s")).contains("x([^0-9]*)\\d{1,3}"))
    // An item that may not read a character first stops nothing.
    assert(!edited("(.*?)(?:x|y)", flags = "s").exists(_.contains("([^")))
    assert(!edited("(.*?)$", flags = "s").exists(_.contains("[^")))

  test("CandidateFinder#find: repetitions read at most once or exactly their minimums"):
    // The look-behinds before the repetitions at the start and the look-aheads after them are not about these.
    def reduced(source: String): Seq[String] =
      edited(source).filterNot(s => s.contains("(?<!") || s.contains("(?!"))
    assertEquals(reduced("(?:ab)*c"), Seq("(?:ab)?c", "(?:ab)c"))
    assertEquals(reduced("(?:ab)*?c"), Seq("(?:ab)??c", "(?:ab)c"))
    assertEquals(reduced("(?:ab){3,}c"), Seq("(?:ab){3}c"))
    // An exact repetition has no candidates, so only the outer one has.
    assertEquals(reduced("(?:a{2})*"), Seq("(?:a{2})?", "(?:a{2})"))

  test("CandidateFinder#find: alternatives"):
    assertEquals(edited("(?:a|a)"), Seq("(?:a)"))
    assertEquals(edited("(?:a|b|a)"), Seq("(?:a|b)"))
    assertEquals(edited("(?:[ab]|[bc])"), Seq("(?:[ab]|c)"))
    assertEquals(edited("(?:a|b)"), Seq.empty)
    assertEquals(edited("(?:(?[[ab]-[b]])|a)", Dialect.Perl()), Seq("(?:(?[[ab]-[b]]))"))
    // Ruby's `ß` with `i` reads `ss` too, so its location has several sets and gives none, and `s` stays.
    assertEquals(edited("(?i:ß|s)", Dialect.Ruby()), Seq.empty)
    // An alternative with a capture stays.
    assertEquals(edited("(?:a|(a))"), Seq.empty)
    assertEquals(edited("(?:a|(?<x>a))"), Seq.empty)
    assertEquals(edited("(?<y>a)(?:a|(?<x-y>a))", Dialect.DotNet()), Seq.empty)

  test("CandidateFinder#find: alternatives of repetitions read by the earlier ones in turn"):
    assert(clue(edited("(?:ab|abab)*")).contains("(?:ab)*"))
    assert(clue(edited("(ab|abab)+")).contains("(ab)+"))
    assert(clue(edited("(?:a|b|ab)*")).contains("(?:a|b)*"))
    assert(clue(edited("(?:a|b|[ab]{2})*")).contains("(?:a|b)*"))
    // `[ab]` reads `b`, which `a` does not.
    assert(!edited("(?:a|[ab]a)*").contains("(?:a)*"))
    assert(!edited("(?:ab|ba)*").contains("(?:ab)*"))
    assert(!edited("(?:a|(aa))*").contains("(?:a)*"))

  test("CandidateFinder#find: alternatives of repetitions without the earlier ones"):
    assert(clue(edited("(?:\\{[^}]+\\}|[^}])+")).containsSlice(Seq("(?:\\{[^}]+\\}|(?!\\{)[^}])+")))
    assert(clue(edited("(?:\\{[^}]+\\}|[^}])+")).contains("(?:\\{[^}]+\\}|(?!\\{[^}]+\\})[^}])+"))
    // An alternative that starts with no character of the earlier one, or an earlier one with a capture, gives none.
    assert(!edited("(?:\\{[^}]+\\}|a)+").exists(_.contains("(?!\\{")))
    assert(!edited("(?:(\\{)[^}]+\\}|[^}])+").exists(_.contains("(?!\\{")))

  test("CandidateFinder#find: optional atoms read by the next iteration"):
    assert(clue(edited("(?:.*(?:\\r\\n?|\\n))*")).contains("(?:.*(?:\\r|\\n))*"))
    assert(clue(edited("(?:\\r\\n?|\\n)*")).contains("(?:\\r|\\n)*"))
    // `x` is not skippable, no alternative reads `\n` alone, and the next iteration changes the capture of `(a)*`.
    assert(!edited("(?:x(?:\\r\\n?|\\n))*").contains("(?:x(?:\\r|\\n))*"))
    assert(!edited("(?:.*(?:\\r\\n?|a))*").contains("(?:.*(?:\\r|a))*"))
    assert(!edited("(?:(a)*(?:\\r\\n?|\\n))*").contains("(?:(a)*(?:\\r|\\n))*"))

  test("CandidateFinder#find: repetitions of the powers of a word"):
    assert(clue(edited("(?:aa|aaa)*")).contains("(?:aa)*(?:aaa)?"))
    assert(clue(edited("(?:aaa|aaaaa)*")).contains("(?:aaa)*(?:aaaaa|aaaaaaaaaa)?"))
    assert(clue(edited("(?:\\d{2}|\\d{3})+")).contains("(?:\\d{2})*(?:\\d{2}|\\d{3})"))
    assert(clue(edited("(?:abab|ab)*")).contains("(?:ab)*"))
    assert(clue(edited("(?:(?[[a]])|aa)*", Dialect.Perl())).contains("(?[[a]])*"))
    // A kept capture captures the last iteration, and one not kept is removed.
    assert(clue(edited("(aa|aaa)*")).contains("(?:(?:aa)*(aa|aaa))?"))
    assert(clue(edited("(aa|aaa)+")).contains("(?:aa)*(aa|aaa)"))
    assert(clue(find("(aa|aaa)*", kept = Some(Set(0)))).contains(("(?:aa)*(?:aaa)?", Seq(1), false)))
    assert(!edited("(?:aa|ab)*").exists(_.startsWith("(?:aa)*")))
    assert(!edited("(?:aa|aaa)*?").exists(_.startsWith("(?:aa)*")))

  test("CandidateFinder#find: adjacent repetitions"):
    assert(clue(edited("a*[ab]*")).containsSlice(Seq("[ab]*", "a*(?:b[ab]*)?")))
    assert(clue(edited("\\d+\\d+")).contains("\\d+\\d"))
    assert(clue(edited("\\d{2,}\\d{2,}")).contains("\\d{2,}\\d{2}"))
    assert(clue(edited("\\d+\\.?\\d+")).contains("\\d+(?:\\.\\d+|\\d)"))
    assert(clue(edited("\\d+\\.?\\d*")).contains("\\d+(?:\\.\\d*)?"))
    // The characters of the next atom are removed, by the complement of the complement for a class escape.
    assert(clue(edited("\\s*\\n\\s*")).contains("[^\\S\\x0A]*\\n\\s*"))
    assert(clue(edited("\\W*;\\W*")).contains("[^\\w;]*;\\W*"))
    // A repetition reads its minimum first, so `xx` matches as before.
    assert(clue(edited("(?:\\w+x)*")).contains("(?:\\w[^\\Wx]*x)*"))
    assert(clue(edited("[a\\n]*\\n")).contains("a*\\n"))
    // The next one may be out of the group, or in another.
    assert(clue(edited("([^;]+)[^x]*y")).contains("([^;]+)(?:;[^x]*)?y"))
    assert(clue(edited("a+(?:[ab]*c)")).contains("a+(?:(?:b[ab]*)?c)"))
    assert(clue(edited("(a*)(a+)")).contains("(a*)(a)"))
    assert(!edited("(a*)[ab]*").contains("()[ab]*"))
    assert(!edited("\\d+(?:\\.?)\\d+").contains("\\d+(?:(?:\\.\\d+|\\d))"))

  test("CandidateFinder#find: optional groups after repetitions"):
    assert(clue(edited("[ab]+(b?[^ ]*)?;")).contains("[ab]+((?![ab])b?[^ ]*)?;"))
    assert(clue(edited("[ab]+(b?[^ ]*|)c")).contains("[ab]+((?![ab])b?[^ ]*|)c"))
    assert(clue(edited("a+(?:ab|bc|a)?")).contains("a+(?:(?!a)ab|bc|(?!a)a)?"))
    // The group is not optional, or does not start with a character of the repetition.
    assert(!edited("a+(?:ab|bc)").exists(_.contains("(?:(?!a)")))
    assert(!edited("a+(?:bc)?").exists(_.contains("(?:(?!")))

  test("CandidateFinder#find: boundaries of repetitions"):
    assert(clue(edited("(\\d+)\\.?([ab]?\\d+)")).contains("(\\d+(?!\\d\\d))\\.?([ab]?\\d+)"))
    assert(clue(edited("[\\d.]+[\\w%]+")).contains("[\\d.]+(?![\\d.][\\w%])[\\w%]+"))
    assert(clue(edited("a+(?:b?a{2,})")).contains("a+(?!aa{2})(?:b?a{2,})"))
    // The next item reads no character of the repetition, or it is not a repetition of an atom.
    assert(!edited("a+b?c+").exists(_.contains("(?!ac)")))
    assert(!edited("a+(?:ab|ac)+").exists(_.contains("a+(?!aa")))
    assert(!edited("a+$").exists(_.contains("a+(?!aa")))

  test("CandidateFinder#find: words with spaces between them"):
    assert(clue(edited("([^\\n]+?)\\s*$")).contains("(\\S+(?:[^\\S\\x0A]+\\S+)*)\\s*$"))
    assert(clue(edited("(.+?)\\s*\\}", flags = "s")).contains("([^\\s\\}]+(?:\\s+[^\\s\\}]+)*)\\s*\\}"))
    assert(clue(edited("([a-z ]+?)\\s*;")).contains("([a-z]+(?:[\\x20]+[a-z]+)*)\\s*;"))
    assert(clue(edited("(.+?) *;", flags = "s")).contains("([^\\x20;]+(?: +[^\\x20;]+)*) *;"))
    assert(clue(edited("(.+?) *;", flags = "s")).contains("( *[^\\x20;]+(?: +[^\\x20;]+)*) *;"))
    assert(clue(edited("(.*?) *;", flags = "s")).contains("((?:[^\\x20;]+(?: +[^\\x20;]+)*)?) *;"))
    assert(clue(edited("(.*?) *;", flags = "s")).contains("([^\\x20;]*(?: +[^\\x20;]+)*) *;"))
    // The fixed items after the spaces are in a look-ahead.
    assert(
      clue(edited("(.+?) *-;", flags = "s"))
        .contains("((?:(?!-;)[^\\x20])+(?: +(?:(?!-;)[^\\x20])+)*) *-;")
    )
    // Only the first character after the spaces is not the first one of the fixed items.
    assert(
      clue(edited("^(.+?)\\s+\\(x", flags = "s"))
        .contains("^(\\S+(?:\\s+[^\\s\\(]\\S*)*)\\s+\\(x")
    )
    // A greedy one is read without the spaces at the end too.
    assert(clue(edited("(.+) *;", flags = "s")).contains("([^\\x20;]+(?: +[^\\x20;]+)*) *;"))
    assert(!edited("(.++) *;", Dialect.Java()).exists(_.contains("(?: +")))
    assert(!edited("(.+?) ?;", flags = "s").exists(_.contains("(?: +")))
    assert(!edited("([a-z]+?) *;").exists(_.contains("(?: +")))

  test("CandidateFinder#find: repetitions up to the items after optional items"):
    assert(clue(edited("<(.*)\\s*>", flags = "s")).contains("<([^>]*)\\s*>"))
    assert(clue(edited("<(.*)\\s*(?:>|;)", flags = "s")).contains("<((?:(?!>|;).)*)\\s*(?:>|;)"))
    assert(clue(edited("<(.*)(\\/>|;)", flags = "s")).contains("<((?:(?!\\/>|;).)*)(\\/>|;)"))
    assert(!edited("<(.*)(?:>+|;)", flags = "s").exists(_.startsWith("<((?:(?!")))

  test("CandidateFinder#find: repetitions that stop at the last one after a greedy one"):
    assert(
      clue(edited("^.+(mi[a-z]+) x", flags = "s"))
        .containsSlice(Seq("^.+(mi(?:(?!mi)[a-z])+) x", "^.+(mi[a-z](?:(?!mi)[a-z])*) x"))
    )
    // A lazy one reads up to the first one, and one that cannot read it does not reach the last one.
    assert(!edited("^.+?(mi[a-z]+) x", flags = "s").exists(_.contains("(?!mi)[a-z]")))
    assert(!edited("^[0-9]+(mi[a-z]+) x").exists(_.contains("(?!mi)[a-z]")))
    assert(!edited("^(a).+(mi[a-z]+)\\1", flags = "s").exists(_.contains("(?!mi)[a-z]")))

  test("CandidateFinder#find: unrolled repetitions"):
    assert(clue(edited("(?:\\w+\\s?)*")).contains("(?:\\w+(?:\\s\\w+)*\\s?)?"))
    assert(clue(edited("x(?:\\w+\\s?)+")).contains("x\\w+(?:\\s\\w+)*\\s?"))
    // Ruby reads `{2}` after `+` as a repetition of it, so the unrolled one needs a group.
    assert(clue(edited("(?:\\w+\\s?)+{2}", Dialect.Ruby())).contains("(?:\\w+(?:\\s\\w+)*\\s?){2}"))
    assert(clue(edited("(?:\\s*x\\s*)*")).contains("(?:\\s*x(?:\\s*x)*\\s*)?"))
    assert(clue(edited("(?:\\s*x\\s*)+")).contains("(?:\\s*x(?:\\s*x)*\\s*)"))
    // Unrolling removes a capture not kept.
    assert(
      clue(find("([a-z]+\\s?)*", kept = Some(Set(0))))
        .contains(("(?:[a-z]+(?:\\s[a-z]+)*\\s?)?", Seq(1), false))
    )
    assert(!edited("([a-z]+\\s?)*").exists(_.startsWith("(?:")))

  test("CandidateFinder#find: look-behinds for searches"):
    assert(clue(edited("\\s*$")).contains("(?<!\\s)\\s*$"))
    assert(clue(edited("(?<n>\\s*)$")).contains("(?<!\\s)(?<n>\\s*)$"))
    assert(!edited("^\\s*$").exists(_.contains("(?<!")))
    assert(clue(edited("(?:ab)*c")).contains("(?<!ab)(?:ab)*c"))
    // The look-behind in the optional part keeps the empty match after another match.
    assert(clue(edited("\\s*$")).contains("(?:(?<!\\s)\\s+)?$"))
    assert(clue(edited("(?<n>\\s*)$")).contains("(?<n>(?:(?<!\\s)\\s+)?)$"))
    assert(clue(edited("\\s*?$")).contains("(?:(?<!\\s)\\s+?)??$"))
    assert(clue(edited("([a-z]+)?$")).contains("(?:(?<![a-z])([a-z]+))?$"))
    assert(clue(edited("([a-z]+){0,3}$")).contains("(?:(?<![a-z])([a-z]+){1,3})?$"))
    assert(!edited("\\s+$").exists(_.contains("(?:(?<!")))
    // Each alternative has its own look-behind.
    assert(clue(edited("^\\s+|\\s+$")).contains("^\\s+|(?<!\\s)\\s+$"))
    assert(clue(edited("(?:a+|(b*))c")).contains("(?:(?<!a)a+|(?<!b)(b*))c"))
    assert(clue(edited("(?:a+|(b*))c")).contains("(?:(?<!a)a+|((?:(?<!b)b+)?))c"))
    assert(clue(edited("(\\s)+$")).contains("(?<!\\s)(\\s)+$"))
    assert(clue(edited("(ab)+$")).contains("(?<!ab)(ab)+$"))
    // Without `\G`, a match may start after a character that another one ends with, unless it is every one of `E`.
    assert(clue(edited("[a-z/]+=[a-z]")).contains("(?<![\\/])[a-z/]+=[a-z]"))
    assert(clue(edited("[a-z]+=b?(?:c|d)\\b")).contains("(?<![abe-z])[a-z]+=b?(?:c|d)\\b"))
    assert(clue(edited("\\d+x|[a-z/]+[a-z]")).contains("(?<!\\d)\\d+x|(?<![\\/])[a-z/]+[a-z]"))
    assert(clue(edited("[a-z/]+=(?>[a-z])", Dialect.Python())).contains("(?<![\\/])[a-z/]+=(?>[a-z])"))
    assertEquals(edited("[a-z]+=[a-z]").filter(_.startsWith("(?<!")), Seq("(?<![a-z])[a-z]+=[a-z]"))
    // The same atoms before a repetition are a part of it.
    assert(clue(edited("\\s\\s*$")).contains("(?<!\\s)\\s\\s*$"))
    assert(!edited("\\S\\s*$").exists(_.contains("(?<!")))
    // `(a+)?` matches after `a` only if it matches from that `a`, but `(a{2,})?` may match nothing there.
    assert(clue(edited("(a+)?$")).contains("(?<!a)(a+)?$"))
    assert(!edited("(a{2,})?$").exists(_.contains("(?<!")))
    assert(!edited("(?:a+){2}$").exists(_.contains("(?<!")))
    // With the fixed items at the start, the start of a match moves to the first of them, which `\K` keeps.
    assert(
      clue(edited("foo[a-z]*bar", Dialect.PCRE()))
        .contains("(?:(?<![a-z])|\\G)(?:(?!foo)[a-z])*\\Kfoo[a-z]*bar")
    )
    assert(clue(edited("ab(?:ab)*c", Dialect.PCRE())).contains("(?:(?<!ab)|\\G)(?:(?!ab)ab)*\\Kab(?:ab)*c"))
    // Without `\K`, the match is not kept.
    assert(!edited("foo[a-z]*bar").exists(_.startsWith("(?<!")))
    assert(clue(find("foo[a-z]*bar", kept = Some(Set.empty))).exists(_._1 == "(?<![a-z])(?:(?!foo)[a-z])*foo[a-z]*bar"))
    // The items may have repetitions and captures if a later one starts after the first one, as the first atom reads
    // none of the characters of the rest. The look-ahead has no captures.
    def restricted(source: String): Seq[String] =
      find(source, kept = Some(Set.empty)).map(_._1).filter(_.startsWith("(?<!"))
    assert(clue(restricted("; *(Pixel.*?)x")).contains("(?<!.)(?:(?!; *Pixel).)*; *(Pixel.*?)x"))
    assertEquals(restricted("(M) (\\d+|x).*X"), Seq("(?<!.)(?:(?!M (?:\\d+|x)).)*(M) (\\d+|x).*X"))
    // No word of the alternatives is inside another, though `M` is in `XBMC`, and the first atoms of alternatives read
    // none of the characters of the rest.
    assertEquals(restricted("(?:MSIE|XBMC).*X"), Seq("(?<!.)(?:(?!MSIE|XBMC).)*(?:MSIE|XBMC).*X"))
    assertEquals(restricted("(a\\d+|b\\d+).*X"), Seq("(?<!.)(?:(?!a\\d+|b\\d+).)*(a\\d+|b\\d+).*X"))
    assertEquals(restricted("(?:aab|ab).*X"), Seq("(?<!.)(?:(?!aab|ab).)*(?:aab|ab).*X"))
    // A word inside another may end first.
    assertEquals(restricted("(?:abcd|b).*X"), Seq.empty)
    // Only one iteration of a repetition of words is before the items that may read nothing.
    assert(clue(restricted("(?:x|null)+;?.*X")).contains("(?<!.)(?:(?!x|null).)*(?:x|null)+;?.*X"))
    assert(clue(restricted("(x|null)+;*(y*.*X)")).contains("(?<!.)(?:(?!x|null).)*(x|null)+;*(y*.*X)"))
    assertEquals(restricted("(?:x|null){2,}y?.*X"), Seq.empty)
    assertEquals(restricted("(?:x|null)+y.*X"), Seq.empty)
    // Every match of `P` has a prefix of its shortest length that matches too, so the first one ends first.
    assert(clue(restricted("version/([\\w.]+).+?x")).contains("(?<!.)(?:(?!version/[\\w.]+).)*version/([\\w.]+).+?x"))
    assert(clue(restricted("(Da)/(9).(\\d+).*x")).contains("(?<!.)(?:(?!Da/9.\\d+).)*(Da)/(9).(\\d+).*x"))
    assert(!restricted("a\\d+a.*x").exists(_.contains("(?!a\\d+a)")))
    // A repetition at the start of a look-ahead reads in turn too.
    assertEquals(restricted("(?=.*a)(?=.*b)"), Seq("(?<!.)(?=.*a)(?=.*b)"))
    assertEquals(restricted("(foo|bar)(?=.*X)"), Seq("(?<!.)(?:(?!foo|bar).)*(foo|bar)(?=.*X)"))
    // A later `P` may end first (e.g. on `baXa`), or `P` may read what `E` does not.
    assertEquals(restricted("(?:a|b.{3}).*X"), Seq.empty)
    assertEquals(restricted("a\\n?.*X"), Seq.empty)
    assertEquals(restricted("(?:a|bc)(?:xy)*z"), Seq.empty)
    // The last item may read nothing.
    assertEquals(restricted("ab(?:c|).*X"), Seq("(?<!.)(?:(?!ab).)*ab(?:c|).*X"))
    // `P` reads a line terminator only among others.
    assert(clue(restricted("; *P([^;]+).*X")).contains("(?<!.)(?:(?!; *P[^;]+).)*; *P([^;]+).*X"))

  test("CandidateFinder#find: starts at the last one"):
    def restarted(source: String, kept: Set[Int] = Set.empty): Seq[String] =
      find(source, kept = Some(kept)).map(_._1).filterNot(_.startsWith("(?<!"))
    assert(clue(restarted("foo.*bar")).contains("foo(?:(?!foo).)*bar"))
    assert(clue(restarted("foo(.*?)bar")).contains("foo((?:(?!foo).)*?)bar"))
    assert(clue(restarted("a[a-z]*!")).contains("a[b-z]*!"))
    // It is only a fallback if the start of the match is kept.
    assert(clue(find("foo.*bar")).contains(("foo(?:(?!foo).)*bar", Seq.empty, true)))
    // It is a fallback if a repetition after the next item that reads something reads `P`, unless it is at the end.
    def candidates(source: String): Seq[(String, Seq[Int], Boolean)] = find(source, kept = Some(Set.empty))
    assert(clue(candidates("a[ab]*c[ab]*!")).contains(("ab*c[ab]*!", Seq.empty, true)))
    assert(clue(candidates("a[ab]*c[bc]*!")).contains(("ab*c[bc]*!", Seq.empty, false)))
    assert(clue(candidates("a[ab]*(c[ab]*)")).contains(("ab*(c[ab]*)", Seq.empty, false)))
    assert(clue(candidates("a[ab]*c(?:d[ab]*|e)")).contains(("ab*c(?:d[ab]*|e)", Seq.empty, false)))
    // The bodies that cannot read `P` stay, and the look-ahead is before every alternative.
    assert(clue(restarted("foo(?:a|bc)*.*!")).contains("foo(?:a|bc)*(?:(?!foo).)*!"))
    assert(clue(restarted("foo[a-z]*(?:-*.*)!")).contains("foo(?:(?!foo)[a-z])*(?:-*(?:(?!foo).)*)!"))
    assert(
      clue(restarted("foo[a-z]*(?:[a-z]|--)*!")).contains("foo(?:(?!foo)[a-z])*(?:(?!foo)(?:[a-z]|--))*!")
    )
    assert(!clue(restarted("foo(?:(?!foo).)*bar")).exists(_.contains("(?!foo)(?!foo)")))
    // `P` is one iteration of a repetition, and the alternatives with it are not read again.
    assert(clue(restarted("(?:-|nan)+;?(?:\\s|-|~)*(.*=)")).contains("(?:-|nan);?(?:\\s|~)*((?:(?!-|nan).)*=)"))
    assert(clue(restarted("-+(?:-|--)*.*=")).contains("-[^\\x0A\\x0D\\-\\u2028\\u2029]*="))

  test("CandidateFinder#find: starts that are not escaped"):
    def escaped(source: String): Seq[String] = find(source).filter(_._3).map(_._1).filter(_.startsWith("(?<!\\\\)"))
    assertEquals(escaped("\"(?:[^\"\\\\]|\\\\.)*\""), Seq("(?<!\\\\)\"(?:[^\"\\\\]|\\\\.)*\""))
    assertEquals(
      escaped("(['\"])(?:(?!\\1)[^\\\\]|\\\\[^x])*\\1"),
      Seq("(?<!\\\\)(['\"])(?:(?!\\1)[^\\\\]|\\\\[^x])*\\1")
    )
    // The escape does not read the start, it is one itself, or the look-behind is already there.
    assertEquals(escaped("\"(?:[^\"\\\\]|\\\\[a-z])*\""), Seq.empty)
    assertEquals(escaped("\\\\(?:[^\"\\\\]|\\\\.)*\""), Seq.empty)
    assertEquals(escaped("(?<!\\\\)\"(?:[^\"\\\\]|\\\\.)*\"").filter(_.startsWith("(?<!\\\\)(?<!")), Seq.empty)

  test("CandidateFinder#find: alternatives without the longer ones"):
    assert(clue(edited("^(?:.*(?:\\r?\\n|\\r))*x")).contains("^(?:.*(?:\\r?\\n|\\r(?!\\n)))*x"))
    assert(clue(edited("^(?:a|ab)*x")).contains("^(?:a(?!b)|ab)*x"))
    assert(!edited("^(?:a|b+)*x").exists(_.contains("a(?!")))

  test("CandidateFinder#find: the last iteration out of a repetition"):
    assert(clue(edited("^(([a-z])+.)+$", flags = "s")).contains("^(?:[a-z]+[^a-z])*(([a-z])+.)$"))

  test("CandidateFinder#find: the last iteration out of a repetition read zero times"):
    assert(clue(edited("^(?:\\d+[\\d,])*$")).contains("^(?:(?:\\d+,)*\\d+[\\d,])?$"))

  test("CandidateFinder#find: repetitions that stop at the next start after an assertion and a repetition"):
    assert(clue(edited("(?<!\\d)\\d+ x=(.+);")).contains("(?<!\\d)\\d+ x=((?:(?!(?<!\\d)\\d+ x=).)+);"))

  test("CandidateFinder#find: repetitions that stop at the next start in an alternative"):
    assert(clue(edited("; *(a.*?|b) c")).contains("; *(a(?:(?!; *a).)*?|b) c"))

  test("CandidateFinder#find: repetitions that stop at the next start in one of nested alternatives"):
    assert(clue(edited("\\^((\\w+)|\\[(.*?)\\])")).contains("\\^((\\w+)|\\[((?:(?!\\^\\[).)*?)\\])"))

  test("CandidateFinder#find: repetitions at the start of a line"):
    assert(clue(edited("^\\s*x", Dialect.Ruby())).contains("^[^\\S\\x0A]*x"))

  test("CandidateFinder#find: repetitions in a group at the start of a line"):
    assert(clue(edited("^(\\s*)x", flags = "m")).contains("^([^\\S\\x0A\\x0D\\u2028\\u2029]*)x"))

  test("CandidateFinder#find: repetitions at the start of the text"):
    assert(!clue(edited("^\\s*x")).exists(_.contains("[")))

  test("CandidateFinder#find: repetitions at the start of a line that read a character at least once"):
    assert(!clue(edited("^\\s+x", Dialect.Ruby())).exists(_.contains("[")))

  test("CandidateFinder#find: an optional part after repeated alternatives"):
    assert(clue(edited("^(\\d|,)*\\.?\\d*$")).contains("^(\\d|,)*(?:\\.\\d*)?$"))

  test("CandidateFinder#find: a negative look-ahead that is already there"):
    assert(!clue(edited("^\\d*(?!\\d)$")).contains("^\\d*(?!\\d)(?!\\d)$"))

  test("CandidateFinder#find: repetitions that stop at the next start"):
    def stopped(source: String): Seq[String] = find(source).filter(_._3).map(_._1)
    assert(clue(stopped("\\[\\[([^\\]]+)\\]\\]")).contains("\\[\\[((?:(?!\\[\\[)[^\\]])+)\\]\\]"))
    // The minimum may stay as it is.
    assert(clue(stopped("<[^>]+>")).containsSlice(Seq("<[^<>]+>", "<[^>][^<>]*>")))
    // All the repetitions stop at once, or only one of them does.
    val two = clue(stopped("foo.*bar.*baz"))
    assert(two.contains("foo(?:(?!foo).)*bar(?:(?!foo).)*baz"))
    assert(two.contains("foo(?:(?!foo).)*bar.*baz"))
    assert(two.contains("foo.*bar(?:(?!foo).)*baz"))
    // The start goes on over a repetition of an atom.
    val over = clue(stopped("; *Pixel (.*) Build"))
    assert(over.contains("; *Pixel ([^\\x0A\\x0D;\\u2028\\u2029]*) Build"))
    assert(over.contains("; *Pixel ((?:(?!; *Pixel ).)*) Build"))
    // The items that may be empty are not a start, and the assertions are only a part of one.
    assert(clue(stopped("\\s*\\bfoo.*bar")).contains("\\s*\\bfoo(?:(?!\\bfoo).)*bar"))
    assert(clue(stopped("(?<!x)foo.*bar")).contains("(?<!x)foo(?:(?!(?<!x)foo).)*bar"))
    // Each alternative has its own start, and what follows them stops at any of them.
    val each = stopped("(?:a[^!]*!|b[^?]*\\?).*z")
    assert(clue(each).contains("(?:a[^!a]*!|b[^\\?b]*\\?)(?:(?!a|b).)*z"))
    // The repetitions that read no start stay, and so do the ones in a look-around.
    assertEquals(stopped("a[b-z]*a(?!.*c)"), Seq("a[b-z]*(?![b-z])a(?!.*c)", "a[b-z]*a(?!.*(?!.)c)"))
    // An iteration that does not start with a character of the start may have one after it.
    assert(clue(stopped("a(?:b|ca)*(?:d|a[e-z]*)*!")).exists(_.contains("(?:(?!a)(?:b|ca))*")))
    // It does not stop there again.
    assertEquals(stopped("foo(?:(?!foo).)*bar"), Seq.empty)
    assertEquals(stopped("foo.(?:(?!bar)(?!foo).)*bar"), Seq.empty)
    assert(clue(stopped("(?:a[^!]*!|b)(?:(?!a|b).)*c")).forall(_.endsWith("(?:(?!a|b).)*c")))
    // What a back-reference reads depends on the start.
    assertEquals(stopped("(['\"])a.*\\1"), Seq("(['\"])a.*(?!.)\\1"))

  test("CandidateFinder#find: bounded repetitions"):
    // Only the edits that keep the number of the iterations apply.
    assert(clue(edited("(?:a+){2,40}")).containsSlice(Seq("(?:a+){2}", "a{2,}")))
    assert(clue(edited("(?:a*?)+")).contains("a*?"))
    assert(!edited("(a+){2}").contains("a{2,}"))
    assert(clue(edited("a{1,50}b", Dialect.Java())).containsSlice(Seq("a{1,50}+b", "ab")))
    assert(clue(edited("[a.]{1,9}\\.")).contains("[a.]a{0,8}\\."))
    assert(!edited("(?:ab|abab){0,3}").contains("(?:ab){0,3}"))

  test("CandidateFinder#find: conditionals"):
    val pcre = Dialect.PCRE()
    assert(clue(edited("^(x)?(?(1)(?:a|a)|b)", pcre)).contains("^(x)?(?(1)(?:a)|b)"))
    assert(clue(edited("^(x)?(?(1)b|(?:a|a))", pcre)).contains("^(x)?(?(1)b|(?:a))"))
    assert(clue(edited("^(x)?(?(1)(?:a|a))", pcre)).contains("^(x)?(?(1)(?:a))"))
    assert(clue(edited("^(?(?=a*b)c|d)", pcre)).contains("^(?(?=a*+b)c|d)"))
    // The items after a branch are the ones after the conditional, not the other branch, and none is after a condition.
    assert(clue(edited("^(x)?(?(1)[ab]+|c)b", pcre)).contains("^(x)?(?(1)[ab]a*|c)b"))
    assert(!edited("^(x)?(?(1)[ab]+|b)c", pcre).contains("^(x)?(?(1)[ab]a*|b)c"))
    assert(!edited("^(?(?=[ab]+)b|c)", pcre).contains("^(?(?=[ab]a*)b|c)"))
    // A capture in a conditional is not copied, but removed from the copies in the look-arounds.
    assertEquals(edited("^(x)?(?:a|(?(1)(a)|a))", pcre), Seq.empty)
    assert(
      clue(edited("^(?:ab(?(?=c)(c)|d)|a)*", pcre)).forall(source => "\\(c\\)".r.findAllIn(source).size <= 1)
    )

  test("CandidateFinder#find: branch resets"):
    for dialect <- Seq(Dialect.PCRE(), Dialect.Perl(), Dialect.PythonRegex()) do
      // An alternative with a capture in a branch reset stays, and one without a capture does not.
      val repeated = edited("^(?:x(?|(a)|(b))|x(?|(a)|(b)))*$", dialect)
      assert(!clue(repeated).contains("^(?:x(?|(a)|(b)))*$"))
      assert(clue(edited("^(?:x(?|a|b)|x(?|a|b))*$", dialect)).contains("^(?:x(?|a|b))*$"))
      // A copy has no captures.
      val restricted = edited("x(?|(a)|(b|c)).*X", dialect)
      assert(clue(restricted).contains("(?:(?<!.)|\\G)(?:(?!x(?:a|(?:b|c))).)*\\Kx(?|(a)|(b|c)).*X"))

  test("CandidateFinder#find: captures before one that is referred to"):
    // Without the first one, the number of the other would change.
    def removed(source: String): Seq[Int] =
      find(source, Dialect.PCRE(), kept = Some(Set(0, 2))).flatMap(_._2).distinct
    assertEquals(removed("^([a-z]+\\s?)*(;)$"), Seq(1))
    assertEquals(removed("^([a-z]+\\s?)*(;)\\2$"), Seq.empty)
    assertEquals(removed("^([a-z]+\\s?)*(;)?(?(2)x|y)$"), Seq.empty)

  test("CandidateFinder#find: captures before a relative reference"):
    def removed(source: String, dialect: Dialect = Dialect.PCRE()): Seq[Int] =
      find(source, dialect, kept = Some(Set(0, 1))).flatMap(_._2).distinct
    assertEquals(removed("^(x)([a-z]+\\s?)*\\g{-2}$"), Seq.empty)
    assertEquals(removed("^(x)([a-z]+\\s?)*(?(-2)y|z)$"), Seq.empty)
    assertEquals(removed("^(x)([a-z]+\\s?)*\\k<-2>$", Dialect.Ruby()), Seq.empty)
    assertEquals(removed("^(x)([a-z]+\\s?)*\\k<-2+0>$", Dialect.Ruby()), Seq.empty)
    assertEquals(removed("^(x)([a-z]+\\s?)*(?(DEFINE)(?-2))$"), Seq.empty)
    assertEquals(removed("^(x)([a-z]+\\s?)*(?(DEFINE)(*scs:(-2)y))$"), Seq.empty)
    assertEquals(removed("^(x)([a-z]+\\s?)*(?:\\g<-2>){0}$", Dialect.Ruby()), Seq.empty)
    assertEquals(removed("^(x)([a-z]+\\s?)*(?(<-2>)y|z)$", Dialect.Ruby()), Seq.empty)
    assertEquals(removed("^(x)\\g{-1}([a-z]+\\s?)*$"), Seq(2))
    assertEquals(removed("^(x)(?(-1)y|z)([a-z]+\\s?)*$"), Seq(2))

  test("CandidateFinder#find: named captures before unnamed groups"):
    // Ruby's unnamed groups capture only without the named ones, and a look-behind would be invalid with one.
    def removed(source: String, dialect: Dialect = Dialect.Ruby(), flags: String = ""): Seq[Int] =
      find(source, dialect, flags, kept = Some(Set(0))).flatMap(_._2).distinct
    assertEquals(removed("^(?<x>[a-z]+\\s?)*(?<!(;))$"), Seq.empty)
    assertEquals(removed("^(?<x>[a-z]+\\s?)*(?<!;)$"), Seq(1))
    // The unnamed groups do not capture without the named ones either.
    assertEquals(removed("^(?<x>[a-z]+\\s?)*(;)$", Dialect.DotNet(), "n"), Seq(1))

  test("CandidateFinder#find: written forms and quotes"):
    // The nodes keep their written forms, including a repetition whose body is edited.
    assertEquals(edited("\\x61{02}(?:a|a)"), Seq("\\x61{02}(?:a)"))
    assertEquals(edited("(?:a|a){02}").head, "(?:a){02}")
    // A quote stays as it is.
    assertEquals(edited("\\Q.\\E(?:a|a)", Dialect.Java()), Seq("\\Q.\\E(?:a)"))

  test("CandidateFinder#find: blanks of the extended mode"):
    // The items of a sequence are adjacent over the blanks, which stay.
    assert(
      clue(edited("a* # x\n [ab]*", Dialect.Java(), "x")).containsSlice(Seq(" # x\n [ab]*", "a* # x\n (?:b[ab]*)?"))
    )
    assertEquals(edited("(?: a | a )", Dialect.Java(), "x"), Seq("(?: a )"))
    assert(clue(edited(" (?: \\w+ \\s? )* ", Dialect.Java(), "x")).contains(" (?:\\w+(?:\\s\\w+)*\\s?)? "))
