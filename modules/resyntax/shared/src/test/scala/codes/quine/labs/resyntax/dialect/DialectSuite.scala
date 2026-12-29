package codes.quine.labs.resyntax.dialect

import codes.quine.labs.resyntax.dialect.Dialect.*

class DialectSuite extends munit.FunSuite:

  val All: Seq[Dialect] =
    Seq(JavaScript(), Java(), DotNet(), PCRE(), Python(), PythonRegex(), Ruby(), Perl(), ICU(), BoostRegex())

  test("Dialect#name and Dialect.of"):
    assertEquals(
      All.map(_.name),
      Seq("javascript", "java", "dotnet", "pcre", "python", "python-regex", "ruby", "perl", "icu", "boost-regex")
    )
    for dialect <- All do assertEquals(Dialect.of(dialect.name), Some(dialect))
    assertEquals(Dialect.of("perl5"), None)

  test("Dialect#isX"):
    val checks = Seq[Dialect => Boolean](
      _.isJavaScript,
      _.isJava,
      _.isDotNet,
      _.isPCRE,
      _.isPython,
      _.isPythonRegex,
      _.isRuby,
      _.isPerl,
      _.isICU,
      _.isBoostRegex
    )
    for (dialect, i) <- All.zipWithIndex; (check, j) <- checks.zipWithIndex do
      assertEquals(check(dialect), i == j, dialect)
    assert(Perl(utf8 = false, source = PerlSource.String).isPerl)

  test("Dialect settings"):
    assertEquals(Python.Type.values.toSeq.map(_.name), Seq("str", "bytes"))
    assertEquals(Ruby.Encoding.values.toSeq.map(_.name), Seq("UTF-8", "ASCII-8BIT"))
    assertEquals(BoostRegex.Type.values.toSeq.map(_.name), Seq("char", "u32regex"))
    assertEquals(BoostRegex.Type.of("u32regex"), Some(BoostRegex.Type.U32Regex))
    assertEquals(BoostRegex.Type.of("wchar_t"), None)
    assertEquals(Python.Type.of("bytes"), Some(Python.Type.Bytes))
    assertEquals(Ruby.Encoding.of("ASCII-8BIT"), Some(Ruby.Encoding.ASCII8Bit))
    assertEquals(Ruby.Encoding.of("str"), None)
    assertEquals(Python(), Python(Python.Type.Str))
    assertEquals(PythonRegex(), PythonRegex(Python.Type.Str))
    assertEquals(BoostRegex(), BoostRegex(BoostRegex.Type.Char))
    assertEquals(Perl(), Perl(utf8 = true, source = PerlSource.Literal))

  test("Dialect settings: usage"):
    val all = Seq("auto", "match", "prefix-match", "full-match", "match-loop", "contiguous-match-loop")
    assertEquals(JavaScript.Usage.values.toSeq.map(_.name), Seq("auto", "match", "match-loop"))
    assertEquals(Java.Usage.values.toSeq.map(_.name), all)
    assertEquals(DotNet.Usage.values.toSeq.map(_.name), Seq("auto", "match", "match-loop"))
    assertEquals(PCRE.Usage.values.toSeq.map(_.name), Seq("auto", "match", "match-loop"))
    assertEquals(Perl.Usage.values.toSeq.map(_.name), Seq("auto", "match", "match-loop"))
    assertEquals(Python.Usage.values.toSeq.map(_.name), all)
    assertEquals(
      Ruby.Usage.values.toSeq.map(_.name),
      Seq("auto", "match", "prefix-match", "match-loop", "contiguous-match-loop")
    )
    assertEquals(ICU.Usage.values.toSeq.map(_.name), all)
    assertEquals(BoostRegex.Usage.values.toSeq.map(_.name), all)
    assertEquals(JavaScript.Usage.of("match-loop"), Some(JavaScript.Usage.MatchLoop))
    assertEquals(JavaScript.Usage.of("prefix-match"), None)
    assertEquals(DotNet.Usage.of("match-loop"), Some(DotNet.Usage.MatchLoop))
    assertEquals(PCRE.Usage.of("match-loop"), Some(PCRE.Usage.MatchLoop))
    assertEquals(Perl.Usage.of("auto"), Some(Perl.Usage.Auto))
    assertEquals(Perl.Usage.of("prefix-match"), None)
    assertEquals(Java.Usage.of("full-match"), Some(Java.Usage.FullMatch))
    assertEquals(Python.Usage.of("prefix-match"), Some(Python.Usage.PrefixMatch))
    assertEquals(Ruby.Usage.of("full-match"), None)
    assertEquals(ICU.Usage.of("match"), Some(ICU.Usage.Match))
    assertEquals(BoostRegex.Usage.of("prefix-match"), Some(BoostRegex.Usage.PrefixMatch))
    assertEquals(JavaScript(), JavaScript(JavaScript.Usage.Auto))
    assertEquals(Java(), Java(Java.Usage.Auto))
    assertEquals(DotNet(), DotNet(DotNet.Usage.Auto))
    assertEquals(PCRE(), PCRE(PCRE.Usage.Auto))
    assertEquals(Perl(), Perl(utf8 = true, PerlSource.Literal, Perl.Usage.Auto))
    assertEquals(Python(), Python(Python.Type.Str, Python.Usage.Auto))
    assertEquals(PythonRegex(), PythonRegex(Python.Type.Str, Python.Usage.Auto))
    assertEquals(Ruby(), Ruby(Ruby.Encoding.UTF8, Ruby.Usage.Auto))
    assertEquals(ICU(), ICU(ICU.Usage.Auto))
    assertEquals(BoostRegex(), BoostRegex(BoostRegex.Type.Char, BoostRegex.Usage.Auto))

  test("Dialect#withMatchLoop"):
    for dialect <- All do
      assertEquals(dialect.withMatchLoop.usageKind, Some(UsageKind.MatchLoop), dialect)
      assertEquals(dialect.withMatchLoop.name, dialect.name)
    assertEquals(
      Perl(utf8 = false, PerlSource.String).withMatchLoop,
      Perl(utf8 = false, PerlSource.String, Perl.Usage.MatchLoop)
    )
    assertEquals(
      Python(Python.Type.Bytes, Python.Usage.FullMatch).withMatchLoop,
      Python(Python.Type.Bytes, Python.Usage.MatchLoop)
    )
    assertEquals(
      Ruby(Ruby.Encoding.ASCII8Bit).withMatchLoop,
      Ruby(Ruby.Encoding.ASCII8Bit, Ruby.Usage.MatchLoop)
    )

  test("Dialect#usageKind"):
    for usage <- JavaScript.Usage.values do assertEquals(JavaScript(usage).usageKind, usage.kind)
    for usage <- Java.Usage.values do assertEquals(Java(usage).usageKind, usage.kind)
    for usage <- DotNet.Usage.values do assertEquals(DotNet(usage).usageKind, usage.kind)
    for usage <- PCRE.Usage.values do assertEquals(PCRE(usage).usageKind, usage.kind)
    for usage <- Perl.Usage.values do assertEquals(Perl(usage = usage).usageKind, usage.kind)
    for usage <- Python.Usage.values do
      assertEquals(Python(usage = usage).usageKind, usage.kind)
      assertEquals(PythonRegex(usage = usage).usageKind, usage.kind)
    for usage <- Ruby.Usage.values do assertEquals(Ruby(usage = usage).usageKind, usage.kind)
    for usage <- ICU.Usage.values do assertEquals(ICU(usage).usageKind, usage.kind)
    for usage <- BoostRegex.Usage.values do assertEquals(BoostRegex(usage = usage).usageKind, usage.kind)
    assertEquals(Java(Java.Usage.Auto).usageKind, None)
    assertEquals(Java(Java.Usage.FullMatch).usageKind, Some(UsageKind.FullMatch))
