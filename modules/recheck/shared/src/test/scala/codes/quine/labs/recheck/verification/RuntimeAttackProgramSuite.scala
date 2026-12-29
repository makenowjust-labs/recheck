package codes.quine.labs.recheck.verification

import codes.quine.labs.recheck.ReDoS
import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.diagnostics.AttackPattern
import codes.quine.labs.recheck.exec.BoostRegexExecutor
import codes.quine.labs.recheck.exec.BrowserExecutor
import codes.quine.labs.recheck.exec.DotNetExecutor
import codes.quine.labs.recheck.exec.Executor
import codes.quine.labs.recheck.exec.ICUExecutor
import codes.quine.labs.recheck.exec.JavaExecutor
import codes.quine.labs.recheck.exec.NodeExecutor
import codes.quine.labs.recheck.exec.PHPExecutor
import codes.quine.labs.recheck.exec.PerlExecutor
import codes.quine.labs.recheck.exec.PythonExecutor
import codes.quine.labs.recheck.exec.PythonRegexExecutor
import codes.quine.labs.recheck.exec.RubyExecutor
import codes.quine.labs.recheck.exec.SourceFile
import codes.quine.labs.resyntax.charset.UString
import codes.quine.labs.resyntax.charset.UnitMode
import codes.quine.labs.resyntax.dialect.Dialect
import codes.quine.labs.resyntax.dialect.PerlSource
import codes.quine.labs.resyntax.dialect.UsageKind
import codes.quine.labs.resyntax.ir.build.IRBuildResult

class RuntimeAttackProgramSuite extends munit.FunSuite:

  /** The attack string `'x' + 'y'.repeat(2) + 'z'`. */
  val attack: AttackPattern =
    AttackPattern(
      Seq((UnitMode.CodePoint.decode("x"), UnitMode.CodePoint.decode("y"), 0)),
      UnitMode.CodePoint.decode("z"),
      2
    )

  /** The attack string `'é'.repeat(3) + '\0'`. */
  val nonASCII: AttackPattern =
    AttackPattern(Seq((UString.empty, UnitMode.CodePoint.decode("é"), 1)), UString(0), 2)

  given Context = Context()

  /** Returns the unit of the input that the pattern matches. */
  def unitModeOf(source: String, flags: String, dialect: Dialect): UnitMode =
    ReDoS.parse(source, flags, dialect).ir.unitMode

  def generate(source: String, flags: String, dialect: Dialect, attack: AttackPattern = attack): RuntimeAttackProgram =
    val IRBuildResult(ir, usage) = ReDoS.parse(source, flags, dialect)
    RuntimeAttackProgram.generate(source, flags, dialect, ir.unitMode, usage, attack).toOption.get

  /** Returns the program file of the executor of a Java, .NET, ICU or Boost.Regex program. */
  def programFile(program: RuntimeAttackProgram): SourceFile = program.executor match
    case JavaExecutor(file)          => file
    case DotNetExecutor(file)        => file
    case ICUExecutor(file)           => file
    case BoostRegexExecutor(file, _) => file
    case executor                    => fail(s"no program file: $executor")

  /** Returns the line of the script starting with the prefix. */
  def line(program: RuntimeAttackProgram, prefix: String): String =
    program.script.linesIterator.find(_.startsWith(prefix)).getOrElse(fail(s"no line: $prefix\n${program.script}"))

  test("RuntimeAttackProgram.generate: JavaScript"):
    def javascript(executor: Executor): RuntimeAttackProgram =
      val unitMode = unitModeOf("foo", "i", Dialect.JavaScript())
      RuntimeAttackProgram.javascript(
        executor,
        unitMode.decode("foo"),
        "i",
        unitMode,
        UsageKind.Match,
        attack
      )

    assertEquals(generate("foo", "i", Dialect.JavaScript()), javascript(Executor.javascript))
    val browser =
      """|print('recheck:runtime ' + runtime);
         |const re = new RegExp('foo', 'i');
         |const input = 'x' + 'y'.repeat(2) + 'z';
         |print('recheck:start');
         |const start = performance.now();
         |try {
         |  re.exec(input);
         |} catch (e) {
         |  if (!(e instanceof RangeError) && e.name !== 'InternalError') throw e;
         |  print('recheck:engine-error ' + e.message);
         |  return;
         |}
         |print('recheck:time ' + Math.floor(performance.now() - start));
         |""".stripMargin
    val node =
      """|const { writeSync } = require('node:fs');
         |writeSync(1, 'recheck:runtime node ' + process.version + '\n');
         |const re = new RegExp('foo', 'i');
         |const input = 'x' + 'y'.repeat(2) + 'z';
         |writeSync(1, 'recheck:start\n');
         |const start = performance.now();
         |try {
         |  re.exec(input);
         |} catch (e) {
         |  if (!(e instanceof RangeError)) throw e;
         |  writeSync(1, 'recheck:engine-error ' + e.message + '\n');
         |  process.exit(0);
         |}
         |writeSync(1, 'recheck:time ' + Math.floor(performance.now() - start) + '\n');
         |""".stripMargin
    assertEquals(javascript(BrowserExecutor), RuntimeAttackProgram(BrowserExecutor, browser))
    assertEquals(javascript(NodeExecutor), RuntimeAttackProgram(NodeExecutor, node))
    // `matchAll` needs the `g` flag, which the program adds.
    for (flags, expected) <- Seq("i" -> "ig", "gi" -> "gi") do
      val loop = generate("a", flags, Dialect.JavaScript(Dialect.JavaScript.Usage.MatchLoop))
      assertEquals(line(loop, "const re"), s"const re = new RegExp('a', '$expected');")
      assertEquals(line(loop, "  for"), "  for (const _ of input.matchAll(re));")
    // `g` makes the loop of `auto` only.
    assertEquals(line(generate("a", "g", Dialect.JavaScript()), "  for"), "  for (const _ of input.matchAll(re));")
    assert(!generate("a", "g", Dialect.JavaScript(Dialect.JavaScript.Usage.Match)).script.contains("matchAll"))

  test("RuntimeAttackProgram.generate: Python"):
    val program = generate("f'o\\.", "im", Dialect.Python())
    assertEquals(program.executor, PythonExecutor)
    assertEquals(
      program.script,
      """|import locale, platform, re, sys, time
         |locale.setlocale(locale.LC_ALL, 'C')
         |sys.stdout.write('recheck:runtime python ' + platform.python_version() + (' (wasm32-wasi)' if sys.platform == 'wasi' else '') + '\n')
         |regex = re.compile('f\'o\\.', re.I | re.M)
         |string = 'x' + 'y' * 2 + 'z'
         |sys.stdout.write('recheck:start\n')
         |sys.stdout.flush()
         |start = time.perf_counter_ns()
         |try:
         |    regex.search(string)
         |except (RecursionError, MemoryError) as e:
         |    sys.stdout.write('recheck:engine-error ' + type(e).__name__ + '\n')
         |    sys.exit(0)
         |sys.stdout.write('recheck:time ' + str((time.perf_counter_ns() - start) // 1000000) + '\n')
         |""".stripMargin
    )
    assertEquals(line(generate("x", "", Dialect.Python(), nonASCII), "string"), "string = 'é' * 3 + '\\x00'")
    // A bytes pattern is the Latin-1 encoding of the source, and the input is bytes.
    val bytes = generate("éa", "", Dialect.Python(Dialect.Python.Type.Bytes), nonASCII)
    assertEquals(line(bytes, "regex"), "regex = re.compile(b'\\xe9a', 0)")
    assertEquals(line(bytes, "string"), "string = b'\\xe9' * 3 + b'\\x00'")
    // The usages call `match` and `fullmatch`.
    def call(usage: Dialect.Python.Usage): String =
      line(generate("a", "", Dialect.Python(usage = usage)), "    regex.")

    assertEquals(call(Dialect.Python.Usage.PrefixMatch), "    regex.match(string)")
    assertEquals(call(Dialect.Python.Usage.FullMatch), "    regex.fullmatch(string)")
    val loop = generate("a", "", Dialect.Python(usage = Dialect.Python.Usage.MatchLoop))
    assertEquals(line(loop, "    for"), "    for _ in regex.finditer(string): pass")
    val contiguousLoop = generate("a", "", Dialect.Python(usage = Dialect.Python.Usage.ContiguousMatchLoop))
    assert(
      clue(contiguousLoop.script).contains(
        """|try:
           |    pos, match = 0, regex.match(string)
           |    while match and match.end() > pos:
           |        pos = match.end()
           |        match = regex.match(string, pos)
           |except""".stripMargin
      )
    )

  test("RuntimeAttackProgram.generate: python-regex"):
    val program = generate("f'o\\.", "iV1x", Dialect.PythonRegex())
    assertEquals(program.executor, PythonRegexExecutor)
    assertEquals(
      program.script,
      """|import locale, platform, sys, time
         |locale.setlocale(locale.LC_ALL, 'C')
         |try:
         |    import regex
         |except ImportError as e:
         |    sys.stderr.write('The `regex` package is not available for ' + sys.executable + ' (' + str(e) + ')\n')
         |    sys.exit(1)
         |sys.stdout.write('recheck:runtime python-regex ' + regex.__version__ + ' (python ' + platform.python_version() + (', wasm32-wasi' if sys.platform == 'wasi' else '') + ')\n')
         |pattern = regex.compile('f\'o\\.', regex.I | regex.V1 | regex.X)
         |string = 'x' + 'y' * 2 + 'z'
         |sys.stdout.write('recheck:start\n')
         |sys.stdout.flush()
         |start = time.perf_counter_ns()
         |try:
         |    pattern.search(string)
         |except (RecursionError, MemoryError) as e:
         |    sys.stdout.write('recheck:engine-error ' + type(e).__name__ + '\n')
         |    sys.exit(0)
         |sys.stdout.write('recheck:time ' + str((time.perf_counter_ns() - start) // 1000000) + '\n')
         |""".stripMargin
    )
    assertEquals(
      line(generate("a", "abefmprswV0", Dialect.PythonRegex()), "pattern"),
      "pattern = regex.compile('a', regex.A | regex.B | regex.E | regex.F | regex.M | regex.P | regex.R | regex.S | " +
        "regex.W | regex.V0)"
    )
    assertEquals(line(generate("a", "L", Dialect.PythonRegex()), "pattern"), "pattern = regex.compile('a', regex.L)")
    val bytes = generate("éa", "", Dialect.PythonRegex(Dialect.Python.Type.Bytes), nonASCII)
    assertEquals(line(bytes, "pattern"), "pattern = regex.compile(b'\\xe9a', 0)")
    assertEquals(line(bytes, "string"), "string = b'\\xe9' * 3 + b'\\x00'")
    def call(usage: Dialect.Python.Usage, prefix: String = "    pattern."): String =
      line(generate("a", "", Dialect.PythonRegex(usage = usage)), prefix)

    assertEquals(call(Dialect.Python.Usage.PrefixMatch), "    pattern.match(string)")
    assertEquals(call(Dialect.Python.Usage.FullMatch), "    pattern.fullmatch(string)")
    assertEquals(call(Dialect.Python.Usage.MatchLoop, "    for"), "    for _ in pattern.finditer(string): pass")
    assertEquals(call(Dialect.Python.Usage.ContiguousMatchLoop, "    pos"), "    pos, match = 0, pattern.match(string)")
    // `p` is the flag of the compiled pattern, which the function of the usage takes.
    val posixFull = generate("a", "p", Dialect.PythonRegex(usage = Dialect.Python.Usage.FullMatch))
    assertEquals(line(posixFull, "pattern"), "pattern = regex.compile('a', regex.P)")
    assertEquals(line(posixFull, "    pattern."), "    pattern.fullmatch(string)")

  test("RuntimeAttackProgram.generate: Ruby"):
    val program = generate("a#{b}\"", "ix", Dialect.Ruby())
    assertEquals(program.executor, RubyExecutor)
    assertEquals(
      program.script,
      """|$stdout.sync = true
         |Regexp.timeout = nil if Regexp.respond_to?(:timeout=)
         |puts "recheck:runtime ruby #{RUBY_VERSION}#{" (#{RUBY_PLATFORM})" if RUBY_PLATFORM.start_with?('wasm')}"
         |regex = Regexp.new("a\#{b}\"", Regexp::IGNORECASE | Regexp::EXTENDED)
         |string = "x" + "y" * 2 + "z"
         |puts "recheck:start"
         |start = Process.clock_gettime(Process::CLOCK_MONOTONIC, :millisecond)
         |begin
         |  regex.match?(string)
         |rescue RegexpError, NoMemoryError, SystemStackError => e
         |  puts "recheck:engine-error #{e.class}"
         |  exit
         |end
         |puts "recheck:time #{Process.clock_gettime(Process::CLOCK_MONOTONIC, :millisecond) - start}"
         |""".stripMargin
    )
    val utf8 = generate("é", "a", Dialect.Ruby(), nonASCII)
    assertEquals(line(utf8, "regex"), "regex = Regexp.new(\"(?a)\" + \"é\", 0)")
    assertEquals(line(utf8, "string"), "string = \"é\" * 3 + \"\\x00\"")
    // The last character set option wins, as the inline options do.
    assertEquals(
      line(generate("a", "auid", Dialect.Ruby()), "regex"),
      "regex = Regexp.new(\"(?d)\" + \"a\", Regexp::IGNORECASE)"
    )
    assertEquals(line(generate("a", "mm", Dialect.Ruby()), "regex"), "regex = Regexp.new(\"a\", Regexp::MULTILINE)")
    // A pattern of bytes is the UTF-8 encoding of the source.
    val bytes = generate("é", "n", Dialect.Ruby(), nonASCII)
    assertEquals(line(bytes, "regex"), "regex = Regexp.new(\"\\xC3\\xA9\".b, Regexp::NOENCODING)")
    assertEquals(line(bytes, "string"), "string = \"\\xE9\".b * 3 + \"\\x00\".b")
    // A prefix match is `String#start_with?`.
    val prefix = generate("a", "", Dialect.Ruby(usage = Dialect.Ruby.Usage.PrefixMatch))
    assertEquals(line(prefix, "  string."), "  string.start_with?(regex)")
    val loop = generate("a", "", Dialect.Ruby(usage = Dialect.Ruby.Usage.MatchLoop))
    assertEquals(line(loop, "  string."), "  string.scan(regex) {}")
    // `StringScanner` matches at its position.
    val contiguousLoop = generate("a", "", Dialect.Ruby(usage = Dialect.Ruby.Usage.ContiguousMatchLoop))
    assert(clue(contiguousLoop.script).startsWith("require \"strscan\"\n$stdout.sync = true\n"))
    assertEquals(line(contiguousLoop, "  scanner"), "  scanner = StringScanner.new(string, fixed_anchor: true)")
    assertEquals(line(contiguousLoop, "  nil"), "  nil while scanner.skip(regex).to_i > 0")

  test("RuntimeAttackProgram.generate: Java"):
    val program = generate("f\"oo\\d\r", "iU", Dialect.Java())
    assertEquals(program.executor, JavaExecutor(programFile(program)))
    assertEquals(programFile(program).name, "RecheckRuntimeAttack.java")
    assertEquals(program.script, "match\niU\n00660022006f006f005c0064000d\n1:0078\n2:0079\n1:007a\n")
    assert(programFile(program).content.contains("catch (StackOverflowError | OutOfMemoryError e)"))
    assert(generate("", "cdimsuxU", Dialect.Java()).script.startsWith("match\ncdimsuxU\n"))
    assert(programFile(program).content.contains("case 'c' -> Pattern.CANON_EQ;"))
    assert(programFile(program).content.contains("        default -> matcher.find();\n"))
    // The usages share the program, whose data tells the usage.
    def javaProgram(usage: Dialect.Java.Usage): RuntimeAttackProgram = generate("foo", "", Dialect.Java(usage))

    val prefix = javaProgram(Dialect.Java.Usage.PrefixMatch)
    assertEquals(prefix.executor, program.executor)
    assertEquals(prefix.script, "prefix-match\n-\n0066006f006f\n1:0078\n2:0079\n1:007a\n")
    assert(programFile(prefix).content.contains("        case \"prefix-match\" -> matcher.lookingAt();\n"))
    val full = javaProgram(Dialect.Java.Usage.FullMatch)
    assertEquals(full.executor, program.executor)
    assertEquals(full.script, "full-match\n-\n0066006f006f\n1:0078\n2:0079\n1:007a\n")
    assert(programFile(full).content.contains("        case \"full-match\" -> matcher.matches();\n"))
    for usage <- Seq(Dialect.Java.Usage.MatchLoop, Dialect.Java.Usage.ContiguousMatchLoop) do
      val loop = javaProgram(usage)
      assertEquals(loop.executor, program.executor)
      assertEquals(loop.script, s"${usage.name}\n-\n0066006f006f\n1:0078\n2:0079\n1:007a\n")
      assert(programFile(loop).content.contains(s"        case \"${usage.name}\" -> {\n"))

  test("RuntimeAttackProgram.generate: .NET"):
    val program = generate("foo", "in", Dialect.DotNet())
    assertEquals(program.executor, DotNetExecutor(programFile(program)))
    assertEquals(programFile(program).name, "RecheckRuntimeAttack.cs")
    assertEquals(program.script, "match\nin\n0066006f006f\n1:0078\n2:0079\n1:007a\n")
    assert(programFile(program).content.contains("\nCultureInfo.CurrentCulture = CultureInfo.InvariantCulture;\n"))
    assertEquals(generate("", "ilmnsx", Dialect.DotNet()).script.linesIterator.drop(1).next(), "ilmnsx")
    assert(programFile(program).content.contains("'l' => RegexOptions.AnyNewLine,"))
    assertEquals(generate("", "eim", Dialect.DotNet()).script.linesIterator.drop(1).next(), "eim")
    assert(programFile(program).content.contains("'e' => RegexOptions.ECMAScript,"))
    // The usages share the program, whose data tells the usage.
    val loop = generate("foo", "", Dialect.DotNet(Dialect.DotNet.Usage.MatchLoop))
    assertEquals(loop.executor, program.executor)
    assertEquals(loop.script, "match-loop\n-\n0066006f006f\n1:0078\n2:0079\n1:007a\n")
    assert(programFile(loop).content.contains("while (match.Success) match = match.NextMatch();\n"))

  test("RuntimeAttackProgram.generate: ICU"):
    val program = generate("f\"oo\\d\r", "dimswx", Dialect.ICU())
    assertEquals(program.executor, ICUExecutor(programFile(program)))
    assertEquals(programFile(program).name, "RecheckRuntimeAttack.cpp")
    assertEquals(program.script, "match\ndimswx\n00660022006f006f005c0064000d\n1:0078\n2:0079\n1:007a\n")
    assert(
      programFile(program).content
        .contains("std::istringstream lines(std::string(std::istreambuf_iterator<char>(std::cin), {}));")
    )
    assert(programFile(program).content.contains("case 'w': flags |= UREGEX_UWORD; break;"))
    assert(
      programFile(program).content.contains(
        """|  if (usage == "prefix-match") {
           |    uregex_lookingAt(regex, 0, &status);
           |  } else if (usage == "full-match") {
           |    uregex_matches(regex, 0, &status);
           |  } else if (usage == "match-loop") {
           |    while (uregex_findNext(regex, &status)) {
           |    }
           |  } else if (usage == "contiguous-match-loop") {
           |    int32_t length = static_cast<int32_t>(input.size()), pos = 0, end = 0;
           |    uregex_useAnchoringBounds(regex, false, &status);
           |    uregex_useTransparentBounds(regex, true, &status);
           |    do {
           |      pos = end;
           |      uregex_setRegion(regex, pos, length, &status);
           |      if (uregex_lookingAt(regex, -1, &status)) end = uregex_end(regex, 0, &status);
           |    } while (U_SUCCESS(status) && end > pos);
           |  } else {
           |    uregex_find(regex, 0, &status);
           |  }
           |""".stripMargin
      )
    )
    // The usages share the program, whose data tells the usage.
    for usage <- Dialect.ICU.Usage.values do
      val icu = generate("foo", "", Dialect.ICU(usage))
      assertEquals(icu.executor, program.executor)
      val name = if usage == Dialect.ICU.Usage.Auto then "match" else usage.name
      assertEquals(icu.script, s"$name\n-\n0066006f006f\n1:0078\n2:0079\n1:007a\n")

  test("RuntimeAttackProgram.generate: Boost.Regex"):
    // The flags are the syntax options and the match flags, and the units are bytes over `char` and code points in
    // `u32regex`.
    val program = generate("\u00e9\\d", "EILMNSSZcipx", Dialect.BoostRegex())
    assertEquals(program.executor, BoostRegexExecutor(programFile(program), hasICU = false))
    assertEquals(programFile(program).name, "RecheckRuntimeAttack.cpp")
    assertEquals(
      program.script,
      "match\nEILMNSZcipx\n000000c3000000a90000005c00000064\n1:00000078\n2:00000079\n1:0000007a\n"
    )
    val content = programFile(program).content
    assert(content.contains("case 'N': options |= boost::regbase::newline_alt; break;"))
    assert(content.contains("case 'E': flags |= boost::match_not_null; break;"))
    assert(content.contains("case 'I': flags |= boost::regex_constants::match_not_initial_null; break;"))
    assert(content.contains("case 'L': flags |= boost::match_single_line; break;"))
    assert(content.contains("case 'Z': flags |= boost::match_not_dot_null; break;"))
    assert(content.contains("case 'p': flags |= boost::match_posix; break;"))
    assert(content.contains("boost::regex_search(subject, match, regex, flags);"))
    assert(!content.contains("ICU"))
    val u32 = generate("\u00e9\\x{1F600}", "", Dialect.BoostRegex(Dialect.BoostRegex.Type.U32Regex), nonASCII)
    assertEquals(u32.executor, BoostRegexExecutor(programFile(u32), hasICU = true))
    assertEquals(
      u32.script,
      "match\n-\n000000e90000005c000000780000007b00000031000000460000003600000030000000300000007d\n" +
        "3:000000e9\n1:00000000\n"
    )
    val u32Content = programFile(u32).content
    assert(u32Content.contains("#include <boost/regex/icu.hpp>"))
    assert(u32Content.contains("boost::u32regex_search(input.cbegin(), input.cend(), match, regex, flags);"))
    // A prefix match is a search starting with `match_continuous`, and a full match is `regex_match`, which add the
    // match flags (e.g. `match_posix` of `p`).
    val initialFlags = "flags = isAnchored ? boost::match_continuous : boost::match_default;\n"
    assert(content.contains(initialFlags))
    assert(u32Content.contains(initialFlags))
    assert(
      content.contains(
        """|    if (usage == "full-match") {
           |      boost::regex_match(subject, match, regex, flags);
           |    } else if (usage == "match-loop") {
           |      boost::regex_iterator<decltype(subject.cbegin())> it(subject.cbegin(), subject.cend(), regex, flags), end;
           |      while (it != end) ++it;
           |    } else if (usage == "contiguous-match-loop") {
           |      auto begin = subject.cbegin(), pos = begin;
           |      while (boost::regex_search(pos, subject.cend(), match, regex, flags, begin) && match[0].second > pos) {
           |        pos = match[0].second;
           |      }
           |    } else {
           |      boost::regex_search(subject, match, regex, flags);
           |    }
           |""".stripMargin
      )
    )
    assert(u32Content.contains("boost::u32regex_match(input.cbegin(), input.cend(), match, regex, flags);"))
    // The usages share the program of the type, whose data tells the usage.
    for
      (tpe, executor) <- Seq(
        Dialect.BoostRegex.Type.Char -> program.executor,
        Dialect.BoostRegex.Type.U32Regex -> u32.executor
      )
      usage <- Dialect.BoostRegex.Usage.values
    do
      val boost = generate("foo", "p", Dialect.BoostRegex(tpe, usage))
      assertEquals(boost.executor, executor)
      val name = if usage == Dialect.BoostRegex.Usage.Auto then "match" else usage.name
      assert(clue(boost.script).startsWith(s"$name\np\n000000660000006f0000006f\n"))

  test("RuntimeAttackProgram.generate: the data of Java and .NET"):
    val repeat =
      AttackPattern(Seq((UString.empty, UnitMode.CodePoint.decode("a"), 0)), UnitMode.CodePoint.decode("!"), 31)
    assertEquals(generate("^a*$", "i", Dialect.Java(), repeat).script, "match\ni\n005e0061002a0024\n31:0061\n1:0021\n")
    // Java's data has the UTF-16 encoding of the code points, and .NET's has the UTF-16 code units as they are.
    val astral = AttackPattern(Seq((UString.empty, UnitMode.CodePoint.decode("😀"), 0)), UString.empty, 2)
    assertEquals(generate("😀", "", Dialect.Java(), astral).script, "match\n-\nd83dde00\n2:d83dde00\n")
    val utf16 = AttackPattern(Seq((UString.empty, UString(0xd83d, 0xde00), 0)), UString.empty, 2)
    assertEquals(generate("😀", "", Dialect.DotNet(), utf16).script, "match\n-\nd83dde00\n2:d83dde00\n")
    assertEquals(generate("", "", Dialect.Java(), AttackPattern(Seq.empty, UString.empty, 0)).script, "match\n-\n-\n")
    // A negative repeat count is zero.
    val negative = AttackPattern(Seq((UString.empty, UnitMode.CodePoint.decode("a"), -3)), UString.empty, 2)
    assertEquals(generate("a", "i", Dialect.Java(), negative).script, "match\ni\n0061\n0:0061\n")

  test("RuntimeAttackProgram.generate: Perl"):
    val program = generate("f/o$", "ix", Dialect.Perl())
    assertEquals(program.executor, PerlExecutor)
    assertEquals(
      program.script,
      """|use utf8;
         |use POSIX ();
         |use Time::HiRes ();
         |$| = 1;
         |POSIX::setlocale(POSIX::LC_ALL(), "C");
         |print "recheck:runtime perl " . sprintf("%vd", $^V) . "\n";
         |my $regex = qr!f/o$!ix;
         |my $input = "x" . "y" x 2 . "z";
         |utf8::upgrade($input);
         |print "recheck:start\n";
         |my $start = Time::HiRes::clock_gettime(Time::HiRes::CLOCK_MONOTONIC());
         |my $matched = $input =~ $regex;
         |printf "recheck:time %d\n", (Time::HiRes::clock_gettime(Time::HiRes::CLOCK_MONOTONIC()) - $start) * 1000;
         |""".stripMargin
    )
    assertEquals(
      line(generate("a", "", Dialect.Perl(), nonASCII), "my $input"),
      "my $input = \"\\xE9\" x 3 . \"\\x00\";"
    )
    // Modifiers that `qr` does not take are dropped, and the usage tells whether the search is repeated.
    for (flags, usage) <- Seq("gi" -> Dialect.Perl.Usage.Auto, "i" -> Dialect.Perl.Usage.MatchLoop) do
      val loop = generate("a", flags, Dialect.Perl(usage = usage))
      assertEquals(line(loop, "my $regex"), "my $regex = qr/a/i;")
      assertEquals(line(loop, "1 while"), "1 while $input =~ /$regex/g;")
    assertEquals(
      line(generate("a", "g", Dialect.Perl(usage = Dialect.Perl.Usage.Match)), "my $matched"),
      "my $matched = $input =~ $regex;"
    )

  test("RuntimeAttackProgram.generate: Perl unsafe patterns"):
    def generate(source: String): Either[String, RuntimeAttackProgram] =
      val unitMode = unitModeOf(source, "", Dialect.Perl())
      RuntimeAttackProgram.generate(source, "", Dialect.Perl(), unitMode, UsageKind.Match, attack)

    val unsafe = "The pattern cannot be a Perl regex literal, which would interpolate a variable or run code"
    assert(generate("a$|b$").isRight)
    assert(generate("(a$)\\$x\\@x").isRight)
    assertEquals(generate("a$x"), Left(unsafe))
    assertEquals(generate("a@x"), Left(unsafe))
    assertEquals(
      generate("/!,;~%&:=\"|^-"),
      Left("The pattern cannot be a Perl regex literal, since it contains every delimiter")
    )

  test("RuntimeAttackProgram.generate: Perl string patterns"):
    def generate(source: String, flags: String, utf8: Boolean = true): RuntimeAttackProgram =
      this.generate(source, flags, Dialect.Perl(utf8, PerlSource.String))

    // A string pattern is not interpolated again, so any pattern can run.
    val chars = generate("a$x@y/é", "gi")
    assertEquals(
      line(chars, "my $regex"),
      "my $regex = do { my $pattern = \"a\\$x\\@y/\\xE9\"; utf8::upgrade($pattern); qr/$pattern/i };"
    )
    assert(chars.script.startsWith("use utf8;\n"))
    assertEquals(line(chars, "utf8::"), "utf8::upgrade($input);")
    val bytes = generate("é", "", utf8 = false)
    assertEquals(
      line(bytes, "my $regex"),
      "my $regex = do { my $pattern = \"\\xC3\\xA9\"; utf8::downgrade($pattern, 1); qr/$pattern/ };"
    )
    assert(!bytes.script.contains("use utf8"))
    assertEquals(line(bytes, "utf8::"), "utf8::downgrade($input, 1);")

  test("RuntimeAttackProgram.generate: Perl literal patterns"):
    def generate(source: String, utf8: Boolean): RuntimeAttackProgram =
      this.generate(source, "", Dialect.Perl(utf8))

    val chars = generate("é\\w", utf8 = true)
    assertEquals(line(chars, "my $regex"), "my $regex = qr/é\\w/;")
    assert(chars.script.startsWith("use utf8;\n"))
    assertEquals(line(chars, "utf8::"), "utf8::upgrade($input);")
    assert(clue(generate("a\n|b", utf8 = true).script).contains("my $regex = qr/a\n|b/;\nmy $input = "))
    val bytes = generate("\\w", utf8 = false)
    assertEquals(line(bytes, "my $regex"), "my $regex = qr/\\w/;")
    assert(!bytes.script.contains("use utf8"))
    assertEquals(line(bytes, "utf8::"), "utf8::downgrade($input, 1);")

  test("RuntimeAttackProgram.generate: Perl code in patterns"):
    def isGenerated(source: String): Boolean =
      RuntimeAttackProgram.generate(source, "", Dialect.Perl(), UnitMode.CodePoint, UsageKind.Match, attack).isRight

    assert(isGenerated("a$"))
    assert(isGenerated("\\$x"))
    assert(isGenerated("a@-"))
    assert(!isGenerated("${x}"))
    assert(!isGenerated("@{[1]}"))
    assert(!isGenerated("(?{ 1 })"))
    assert(!isGenerated("(??{ 1 })"))
    assert(!isGenerated("(*{ 1 })"))

  test("RuntimeAttackProgram.generate: PCRE"):
    val program = generate("/#é$", "iu", Dialect.PCRE())
    assertEquals(program.executor, PHPExecutor)
    assertEquals(
      program.script,
      """|<?php
         |echo "recheck:runtime php ", PHP_VERSION, " (PCRE2 ", PCRE_VERSION, ", pcre.jit=", ini_get('pcre.jit'), ", pcre.backtrack_limit=", ini_get('pcre.backtrack_limit'), ", pcre.recursion_limit=", ini_get('pcre.recursion_limit'), ")\n";
         |$regex = "~/#é\$~iu";
         |$input = 'x' . str_repeat('y', 2) . 'z';
         |if (@preg_match($regex, '') === false) {
         |  fwrite(STDERR, (error_get_last()['message'] ?? preg_last_error_msg()) . "\n");
         |  exit(1);
         |}
         |echo "recheck:start\n";
         |$start = hrtime(true);
         |$result = preg_match($regex, $input);
         |$time = intdiv(hrtime(true) - $start, 1000000);
         |if ($result === false) {
         |  if (preg_last_error() === PREG_BACKTRACK_LIMIT_ERROR) {
         |    echo "recheck:engine-limit ", preg_last_error_msg(), "\n";
         |    exit(0);
         |  }
         |  if (in_array(preg_last_error(), [PREG_RECURSION_LIMIT_ERROR, PREG_JIT_STACKLIMIT_ERROR], true)) {
         |    echo "recheck:engine-error ", preg_last_error_msg(), "\n";
         |    exit(0);
         |  }
         |  fwrite(STDERR, preg_last_error_msg() . "\n");
         |  exit(1);
         |}
         |echo "recheck:time ", $time, "\n";
         |""".stripMargin
    )
    assertEquals(
      line(generate("é", "u", Dialect.PCRE(), nonASCII), "$input"),
      "$input = str_repeat(\"é\", 3) . \"\\x00\";"
    )
    // Without `u`, the input is bytes.
    assertEquals(
      line(generate("é", "", Dialect.PCRE(), nonASCII), "$input"),
      "$input = str_repeat(\"\\xE9\", 3) . \"\\x00\";"
    )
    // The modifiers pass through.
    assertEquals(line(generate("a", "ADJSUXimnrsux", Dialect.PCRE()), "$regex"), "$regex = '/a/ADJSUXimnrsux';")
    val loop = generate("a", "", Dialect.PCRE(Dialect.PCRE.Usage.MatchLoop))
    assertEquals(line(loop, "$result"), "$result = preg_match_all($regex, $input);")
    // It falls back to a control character for the delimiter.
    assertEquals(line(generate("/#~!%@;,|=:", "", Dialect.PCRE()), "$regex"), "$regex = \"\\x01/#~!%@;,|=:\\x01\";")

  test("RuntimeAttackProgram.generate: the commands of the runtimes"):
    val dialects = Seq(
      Dialect.JavaScript(),
      Dialect.Python(Dialect.Python.Type.Bytes),
      Dialect.PythonRegex(),
      Dialect.Ruby(),
      Dialect.Java(),
      Dialect.DotNet(),
      Dialect.Perl(utf8 = false, source = PerlSource.String),
      Dialect.PCRE(),
      Dialect.ICU(),
      Dialect.BoostRegex()
    )
    assertEquals(
      dialects.map(d => generate("a", "", d).executor.command),
      Seq(Executor.javascript.command, "python3", "python3", "ruby", "java", "dotnet", "perl", "php", "c++", "c++")
    )

  test("RuntimeAttackProgram.generate: empty attack string"):
    val empty = AttackPattern(Seq.empty, UString.empty, 0)
    assertEquals(line(generate("a", "", Dialect.Python(), empty), "string"), "string = ''")
    assertEquals(line(generate("a", "", Dialect.PCRE(), empty), "$input"), "$input = '';")
