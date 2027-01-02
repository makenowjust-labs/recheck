package codes.quine.labs.recheck.verification

import codes.quine.labs.recheck.diagnostics.AttackPattern
import codes.quine.labs.recheck.diagnostics.AttackPatternStyle
import codes.quine.labs.recheck.exec.BoostRegexExecutor
import codes.quine.labs.recheck.exec.BrowserExecutor
import codes.quine.labs.recheck.exec.DotNetExecutor
import codes.quine.labs.recheck.exec.Executor
import codes.quine.labs.recheck.exec.ICUExecutor
import codes.quine.labs.recheck.exec.JavaExecutor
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

/** RuntimeAttackProgram is a script for the runtime of a dialect, which matches the pattern against the attack string
  * once.
  *
  * The script is the input of the executor: the program, or the data of the program file of the executor. The program
  * prints these lines to the standard output:
  *   - [[RuntimeAttackProgram.RuntimeLine]] with the runtime name and version,
  *   - [[RuntimeAttackProgram.StartLine]] just before the matching, from which the timeout counts,
  *   - [[RuntimeAttackProgram.TimeLine]] with the matching time in milliseconds,
  *     [[RuntimeAttackProgram.EngineLimitLine]] with the message if the engine stops on its limit of the matching
  *     steps, or [[RuntimeAttackProgram.EngineErrorLine]] with the message if the engine gives up with an error on the
  *     stack depth or the memory.
  */
final case class RuntimeAttackProgram(executor: Executor, script: String)

object RuntimeAttackProgram:

  val RuntimeLine: String = "recheck:runtime"

  val StartLine: String = "recheck:start"

  val TimeLine: String = "recheck:time"

  val EngineLimitLine: String = "recheck:engine-limit"

  val EngineErrorLine: String = "recheck:engine-error"

  /** Generates the program of the pattern in the dialect for the usage, which matches strings of the mode, or returns
    * why the pattern cannot be put in the program.
    */
  def generate(
      source: String,
      flags: String,
      dialect: Dialect,
      unitMode: UnitMode,
      usage: UsageKind,
      attack: AttackPattern
  ): Either[String, RuntimeAttackProgram] =
    val pattern = encodeSource(source, dialect, unitMode)
    dialect match
      case _: Dialect.JavaScript     => Right(javascript(Executor.javascript, pattern, flags, unitMode, usage, attack))
      case _: Dialect.Python         => Right(python(pattern, flags, unitMode, usage, attack))
      case _: Dialect.PythonRegex    => Right(pythonRegex(pattern, flags, unitMode, usage, attack))
      case _: Dialect.Ruby           => Right(ruby(pattern, flags, unitMode, usage, attack))
      case _: Dialect.Java           => Right(java(pattern, flags, unitMode, usage, attack))
      case _: Dialect.DotNet         => Right(dotnet(pattern, flags, unitMode, usage, attack))
      case perlDialect: Dialect.Perl => perl(source, pattern, flags, perlDialect, unitMode, usage, attack)
      case _: Dialect.PCRE           => php(source, pattern, flags, unitMode, usage, attack)
      case _: Dialect.ICU            => Right(icu(pattern, flags, unitMode, usage, attack))
      case boost: Dialect.BoostRegex => Right(boostRegex(pattern, flags, boost, usage, attack))

  /** Returns the units of the mode that the engine of the dialect reads from the source.
    *
    * A Python bytes pattern takes each character as a byte, and another pattern matching bytes takes the UTF-8 bytes.
    */
  private[verification] def encodeSource(source: String, dialect: Dialect, unitMode: UnitMode): UString = dialect match
    case _: Dialect.Python | _: Dialect.PythonRegex if unitMode == UnitMode.Byte => UnitMode.Byte.decode(source)
    // A source may have a lone surrogate even in `ScalarValue` mode, so the code points stay as they are.
    case _ if unitMode.isCodePoint => UnitMode.UTF16CodePoint.decode(source)
    case _ => unitMode.fromCodePoints(IArray.from(UnitMode.UTF16CodePoint.decode(source).iterator))

  /** Returns the JavaScript program for the executor, which is `node` or [[BrowserExecutor]], using `RegExp#exec` for
    * `Match` and `String#matchAll` for `MatchLoop`.
    */
  private[verification] def javascript(
      executor: Executor,
      pattern: UString,
      flags: String,
      unitMode: UnitMode,
      usage: UsageKind,
      attack: AttackPattern
  ): RuntimeAttackProgram =
    val style = AttackPatternStyle.JavaScript(unicode = unitMode == UnitMode.UTF16CodePoint)
    val sourceString = style.literal(pattern)
    val (call, allFlags) = javascriptCall(flags, usage)
    val flagsString = style.literal(unitMode.decode(allFlags))
    val script =
      if executor == BrowserExecutor then
        // Firefox throws `InternalError` on too much recursion.
        s"""|print('$RuntimeLine ' + runtime);
            |const re = new RegExp($sourceString, $flagsString);
            |const input = ${attack.toString(style)};
            |print('$StartLine');
            |const start = performance.now();
            |try {
            |  $call
            |} catch (e) {
            |  if (!(e instanceof RangeError) && e.name !== 'InternalError') throw e;
            |  print('$EngineErrorLine ' + e.message);
            |  return;
            |}
            |print('$TimeLine ' + Math.floor(performance.now() - start));
            |""".stripMargin
      else
        // `process.stdout` may write to a pipe asynchronously, so it uses `writeSync`.
        s"""|const { writeSync } = require('node:fs');
            |writeSync(1, '$RuntimeLine node ' + process.version + '\\n');
            |const re = new RegExp($sourceString, $flagsString);
            |const input = ${attack.toString(style)};
            |writeSync(1, '$StartLine\\n');
            |const start = performance.now();
            |try {
            |  $call
            |} catch (e) {
            |  if (!(e instanceof RangeError)) throw e;
            |  writeSync(1, '$EngineErrorLine ' + e.message + '\\n');
            |  process.exit(0);
            |}
            |writeSync(1, '$TimeLine ' + Math.floor(performance.now() - start) + '\\n');
            |""".stripMargin
    RuntimeAttackProgram(executor, script)

  /** Returns the statement matching `input` with the JavaScript regex `re` for the usage, and the flags of `re`. */
  private def javascriptCall(flags: String, usage: UsageKind): (String, String) = usage match
    case UsageKind.Match => ("re.exec(input);", flags)
    // `matchAll` throws an error without the `g` flag.
    case UsageKind.MatchLoop =>
      ("for (const _ of input.matchAll(re));", if flags.contains('g') then flags else s"${flags}g")
    // JavaScript has only the usages above.
    // $COVERAGE-OFF$
    case UsageKind.PrefixMatch | UsageKind.FullMatch | UsageKind.ContiguousMatchLoop => sys.error("unreachable")
    // $COVERAGE-ON$

  /** Returns the Python program for `python3`, using the method of `re` that the usage tells (e.g. `search`) in the C
    * locale.
    */
  private def python(
      pattern: UString,
      flags: String,
      unitMode: UnitMode,
      usage: UsageKind,
      attack: AttackPattern
  ): RuntimeAttackProgram =
    val style = AttackPatternStyle.Python(bytes = unitMode == UnitMode.Byte)
    val options = flags.distinct.collect:
      case c @ ('i' | 'm' | 's' | 'x' | 'a' | 'u' | 'L') => s"re.${c.toUpper}"
    val input = attack.toString(style)
    val script =
      s"""|import locale, platform, re, sys, time
          |locale.setlocale(locale.LC_ALL, 'C')
          |sys.stdout.write('$RuntimeLine python ' + platform.python_version() + (' (wasm32-wasi)' if sys.platform == 'wasi' else '') + '\\n')
          |regex = re.compile(${style.literal(pattern)}, ${union(options, "0")})
          |string = $input
          |sys.stdout.write('$StartLine\\n')
          |sys.stdout.flush()
          |start = time.perf_counter_ns()
          |try:
          |${pythonCall("regex", usage)}
          |except (RecursionError, MemoryError) as e:
          |    sys.stdout.write('$EngineErrorLine ' + type(e).__name__ + '\\n')
          |    sys.exit(0)
          |sys.stdout.write('$TimeLine ' + str((time.perf_counter_ns() - start) // 1000000) + '\\n')
          |""".stripMargin
    RuntimeAttackProgram(PythonExecutor, script)

  /** Returns the Python program using the `regex` package for `python3`, using the method that the usage tells (e.g.
    * `search`) in the C locale.
    *
    * The program writes why to the standard error and exits with `1` when it cannot import the package.
    */
  private def pythonRegex(
      pattern: UString,
      flags: String,
      unitMode: UnitMode,
      usage: UsageKind,
      attack: AttackPattern
  ): RuntimeAttackProgram =
    val style = AttackPatternStyle.Python(bytes = unitMode == UnitMode.Byte)
    // The version flags `V0` and `V1` are the letter `V` and a digit.
    val options = flags
      .replace("V0", "0")
      .replace("V1", "1")
      .distinct
      .collect:
        case c @ ('a' | 'b' | 'e' | 'f' | 'i' | 'm' | 'p' | 'r' | 's' | 'u' | 'w' | 'x' | 'L') => s"regex.${c.toUpper}"
        case '0'                                                                               => "regex.V0"
        case '1'                                                                               => "regex.V1"
    val input = attack.toString(style)
    val script =
      s"""|import locale, platform, sys, time
          |locale.setlocale(locale.LC_ALL, 'C')
          |try:
          |    import regex
          |except ImportError as e:
          |    sys.stderr.write('The `regex` package is not available for ' + sys.executable + ' (' + str(e) + ')\\n')
          |    sys.exit(1)
          |sys.stdout.write('$RuntimeLine python-regex ' + regex.__version__ + ' (python ' + platform.python_version() + (', wasm32-wasi' if sys.platform == 'wasi' else '') + ')\\n')
          |pattern = regex.compile(${style.literal(pattern)}, ${union(options, "0")})
          |string = $input
          |sys.stdout.write('$StartLine\\n')
          |sys.stdout.flush()
          |start = time.perf_counter_ns()
          |try:
          |${pythonCall("pattern", usage)}
          |except (RecursionError, MemoryError) as e:
          |    sys.stdout.write('$EngineErrorLine ' + type(e).__name__ + '\\n')
          |    sys.exit(0)
          |sys.stdout.write('$TimeLine ' + str((time.perf_counter_ns() - start) // 1000000) + '\\n')
          |""".stripMargin
    RuntimeAttackProgram(PythonRegexExecutor, script)

  /** Returns the indented lines matching `string` with the compiled Python pattern of the variable for the usage, whose
    * methods `re` and `regex` share.
    */
  private def pythonCall(pattern: String, usage: UsageKind): String =
    val lines = usage match
      case UsageKind.Match               => Seq(s"$pattern.search(string)")
      case UsageKind.PrefixMatch         => Seq(s"$pattern.match(string)")
      case UsageKind.FullMatch           => Seq(s"$pattern.fullmatch(string)")
      case UsageKind.MatchLoop           => Seq(s"for _ in $pattern.finditer(string): pass")
      case UsageKind.ContiguousMatchLoop =>
        Seq(
          s"pos, match = 0, $pattern.match(string)",
          "while match and match.end() > pos:",
          "    pos = match.end()",
          s"    match = $pattern.match(string, pos)"
        )
    lines.map("    " + _).mkString("\n")

  /** Returns the Ruby program for `ruby` without `Regexp.timeout`, using the method that the usage tells (e.g.
    * `Regexp#match?`).
    *
    * `StringScanner` of `ContiguousMatchLoop` has `fixed_anchor`, without which `^` and `\A` match at each position.
    */
  private def ruby(
      pattern: UString,
      flags: String,
      unitMode: UnitMode,
      usage: UsageKind,
      attack: AttackPattern
  ): RuntimeAttackProgram =
    val style = AttackPatternStyle.Ruby(bytes = unitMode == UnitMode.Byte)
    // The character set options `a`, `d` and `u` have no `Regexp` option, but have the inline options, the last of
    // which wins.
    val prefix = flags.findLast(c => "adu".contains(c)).fold("")(c => s"(?$c)")
    val options = flags.distinct.collect:
      case 'i' => "Regexp::IGNORECASE"
      case 'm' => "Regexp::MULTILINE"
      case 'x' => "Regexp::EXTENDED"
      case 'n' => "Regexp::NOENCODING"
    val regex =
      if prefix.isEmpty then style.literal(pattern)
      else s"${style.literal(unitMode.decode(prefix))} + ${style.literal(pattern)}"
    val input = attack.toString(style)
    val (library, call) = usage match
      case UsageKind.Match               => ("", "regex.match?(string)")
      case UsageKind.PrefixMatch         => ("", "string.start_with?(regex)")
      case UsageKind.MatchLoop           => ("", "string.scan(regex) {}")
      case UsageKind.ContiguousMatchLoop =>
        (
          "require \"strscan\"\n",
          "scanner = StringScanner.new(string, fixed_anchor: true)\n  nil while scanner.skip(regex).to_i > 0"
        )
      // Ruby has no full match.
      // $COVERAGE-OFF$
      case UsageKind.FullMatch => sys.error("unreachable")
      // $COVERAGE-ON$
    val script =
      s"""|$library$$stdout.sync = true
          |Regexp.timeout = nil if Regexp.respond_to?(:timeout=)
          |puts "$RuntimeLine ruby #{RUBY_VERSION}#{" (#{RUBY_PLATFORM})" if RUBY_PLATFORM.start_with?('wasm')}"
          |regex = Regexp.new($regex, ${union(options, "0")})
          |string = $input
          |puts "$StartLine"
          |start = Process.clock_gettime(Process::CLOCK_MONOTONIC, :millisecond)
          |begin
          |  $call
          |rescue RegexpError, NoMemoryError, SystemStackError => e
          |  puts "$EngineErrorLine #{e.class}"
          |  exit
          |end
          |puts "$TimeLine #{Process.clock_gettime(Process::CLOCK_MONOTONIC, :millisecond) - start}"
          |""".stripMargin
    RuntimeAttackProgram(RubyExecutor, script)

  /** Returns the data for the Java program for `java`, using the method of `Matcher` that the usage tells (e.g.
    * `find`).
    */
  private def java(
      pattern: UString,
      flags: String,
      unitMode: UnitMode,
      usage: UsageKind,
      attack: AttackPattern
  ): RuntimeAttackProgram =
    val options = flags.distinct.filter(c => "cdimsuxU".contains(c))
    val data = encodeData(usage.name, options, pattern, attack, utf16Units(unitMode))
    RuntimeAttackProgram(JavaExecutor(JavaSource), data)

  /** The Java program, which reads the data of [[encodeData]] from the standard input. */
  private val JavaProgram: String =
    s"""|import java.nio.charset.StandardCharsets;
        |import java.util.regex.Matcher;
        |import java.util.regex.Pattern;
        |
        |class RecheckRuntimeAttack {
        |  static String decode(String hex) {
        |    StringBuilder s = new StringBuilder(hex.length() / 4);
        |    for (int i = 0; i < hex.length(); i += 4) s.append((char) Integer.parseInt(hex.substring(i, i + 4), 16));
        |    return s.toString();
        |  }
        |
        |  public static void main(String[] args) throws Exception {
        |    System.out.println("$RuntimeLine java " + Runtime.version());
        |    String[] lines = new String(System.in.readAllBytes(), StandardCharsets.US_ASCII).split("\\n");
        |    int flags = 0;
        |    for (char c : lines[1].toCharArray()) {
        |      flags |= switch (c) {
        |        case 'c' -> Pattern.CANON_EQ;
        |        case 'd' -> Pattern.UNIX_LINES;
        |        case 'i' -> Pattern.CASE_INSENSITIVE;
        |        case 'm' -> Pattern.MULTILINE;
        |        case 's' -> Pattern.DOTALL;
        |        case 'u' -> Pattern.UNICODE_CASE;
        |        case 'x' -> Pattern.COMMENTS;
        |        case 'U' -> Pattern.UNICODE_CHARACTER_CLASS;
        |        default -> 0;
        |      };
        |    }
        |    Pattern pattern = Pattern.compile(lines[2].equals("-") ? "" : decode(lines[2]), flags);
        |    StringBuilder builder = new StringBuilder();
        |    for (int i = 3; i < lines.length; i++) {
        |      int colon = lines[i].indexOf(':');
        |      builder.append(decode(lines[i].substring(colon + 1)).repeat(Integer.parseInt(lines[i].substring(0, colon))));
        |    }
        |    String input = builder.toString();
        |    System.out.println("$StartLine");
        |    System.out.flush();
        |    long start = System.nanoTime();
        |    try {
        |      Matcher matcher = pattern.matcher(input);
        |      switch (lines[0]) {
        |        case "prefix-match" -> matcher.lookingAt();
        |        case "full-match" -> matcher.matches();
        |        case "match-loop" -> {
        |          while (matcher.find());
        |        }
        |        case "contiguous-match-loop" -> {
        |          matcher.useAnchoringBounds(false).useTransparentBounds(true);
        |          int pos = 0;
        |          while (matcher.region(pos, input.length()).lookingAt() && matcher.end() > pos) pos = matcher.end();
        |        }
        |        default -> matcher.find();
        |      }
        |    } catch (StackOverflowError | OutOfMemoryError e) {
        |      System.out.println("$EngineErrorLine " + e.getClass().getSimpleName());
        |      return;
        |    }
        |    System.out.println("$TimeLine " + (System.nanoTime() - start) / 1000000);
        |  }
        |}
        |""".stripMargin

  private val JavaSource: SourceFile = SourceFile("RecheckRuntimeAttack.java", JavaProgram)

  /** Returns the data for the C# program for `dotnet` (.NET 11 SDK or later), using `Regex.Match`, and
    * `Match.NextMatch` for `MatchLoop`, in the invariant culture.
    */
  private def dotnet(
      pattern: UString,
      flags: String,
      unitMode: UnitMode,
      usage: UsageKind,
      attack: AttackPattern
  ): RuntimeAttackProgram =
    val options = flags.distinct.filter(c => "eilmnsx".contains(c))
    val data = encodeData(usage.name, options, pattern, attack, utf16Units(unitMode))
    RuntimeAttackProgram(DotNetExecutor(DotNetSource), data)

  /** The C# program, which reads the data of [[encodeData]] from the standard input. */
  private val DotNetProgram: String =
    s"""|using System;
        |using System.Diagnostics;
        |using System.Globalization;
        |using System.Text;
        |using System.Text.RegularExpressions;
        |
        |static string Decode(string hex)
        |{
        |    var s = new StringBuilder(hex.Length / 4);
        |    for (var i = 0; i < hex.Length; i += 4) s.Append((char)Convert.ToUInt16(hex.Substring(i, 4), 16));
        |    return s.ToString();
        |}
        |
        |CultureInfo.CurrentCulture = CultureInfo.InvariantCulture;
        |Console.WriteLine("$RuntimeLine .NET " + Environment.Version);
        |var lines = Console.In.ReadToEnd().Split('\\n', StringSplitOptions.RemoveEmptyEntries);
        |var options = RegexOptions.None;
        |foreach (var c in lines[1] == "-" ? "" : lines[1])
        |{
        |    options |= c switch
        |    {
        |        'e' => RegexOptions.ECMAScript,
        |        'i' => RegexOptions.IgnoreCase,
        |        'l' => RegexOptions.AnyNewLine,
        |        'm' => RegexOptions.Multiline,
        |        'n' => RegexOptions.ExplicitCapture,
        |        's' => RegexOptions.Singleline,
        |        'x' => RegexOptions.IgnorePatternWhitespace,
        |        _ => RegexOptions.None,
        |    };
        |}
        |var regex = new Regex(Decode(lines[2] == "-" ? "" : lines[2]), options);
        |var builder = new StringBuilder();
        |for (var i = 3; i < lines.Length; i++)
        |{
        |    var colon = lines[i].IndexOf(':');
        |    builder.Insert(builder.Length, Decode(lines[i].Substring(colon + 1)), int.Parse(lines[i].Substring(0, colon)));
        |}
        |var input = builder.ToString();
        |Console.WriteLine("$StartLine");
        |var stopwatch = Stopwatch.StartNew();
        |try
        |{
        |    var match = regex.Match(input);
        |    if (lines[0] == "match-loop")
        |    {
        |        while (match.Success) match = match.NextMatch();
        |    }
        |}
        |catch (Exception e) when (e is OutOfMemoryException or InsufficientExecutionStackException)
        |{
        |    Console.WriteLine("$EngineErrorLine " + e.GetType().Name);
        |    return;
        |}
        |Console.WriteLine("$TimeLine " + stopwatch.ElapsedMilliseconds);
        |""".stripMargin

  private val DotNetSource: SourceFile = SourceFile("RecheckRuntimeAttack.cs", DotNetProgram)

  /** Returns the data for the C++ program using ICU4C's function that the usage tells (e.g. `uregex_find`), with ICU's
    * default limits: no time limit and a backtrack stack of 8,000,000 bytes.
    */
  private def icu(
      pattern: UString,
      flags: String,
      unitMode: UnitMode,
      usage: UsageKind,
      attack: AttackPattern
  ): RuntimeAttackProgram =
    val options = flags.distinct.filter(c => "dimswx".contains(c))
    val data = encodeData(usage.name, options, pattern, attack, utf16Units(unitMode))
    RuntimeAttackProgram(ICUExecutor(ICUSource), data)

  /** The C++ program, which reads the data of [[encodeData]] from the standard input.
    *
    * It hides ICU's C++ API, which needs C++17, so that a compiler of an older standard by default compiles it.
    */
  private val ICUProgram: String =
    s"""|#define U_SHOW_CPLUSPLUS_API 0
        |#define U_SHOW_CPLUSPLUS_HEADER_API 0
        |#include <unicode/uchar.h>
        |#include <unicode/uregex.h>
        |#include <unicode/uversion.h>
        |
        |#include <chrono>
        |#include <cstdio>
        |#include <cstdlib>
        |#include <iostream>
        |#include <iterator>
        |#include <sstream>
        |#include <string>
        |#include <vector>
        |
        |static std::vector<UChar> decode(const std::string &hex) {
        |  std::vector<UChar> s;
        |  if (hex == "-") return s;
        |  for (size_t i = 0; i + 4 <= hex.size(); i += 4) {
        |    s.push_back(static_cast<UChar>(std::strtoul(hex.substr(i, 4).c_str(), nullptr, 16)));
        |  }
        |  return s;
        |}
        |
        |int main() {
        |  UVersionInfo version, unicode;
        |  char versionString[U_MAX_VERSION_STRING_LENGTH], unicodeString[U_MAX_VERSION_STRING_LENGTH];
        |  u_getVersion(version);
        |  u_versionToString(version, versionString);
        |  u_getUnicodeVersion(unicode);
        |  u_versionToString(unicode, unicodeString);
        |  std::printf("$RuntimeLine icu %s (Unicode %s)\\n", versionString, unicodeString);
        |  std::fflush(stdout);
        |  std::istringstream lines(std::string(std::istreambuf_iterator<char>(std::cin), {}));
        |  std::string usage, flagsLine, patternLine, line;
        |  std::getline(lines, usage);
        |  std::getline(lines, flagsLine);
        |  std::getline(lines, patternLine);
        |  uint32_t flags = 0;
        |  for (char c : flagsLine) {
        |    switch (c) {
        |      case 'd': flags |= UREGEX_UNIX_LINES; break;
        |      case 'i': flags |= UREGEX_CASE_INSENSITIVE; break;
        |      case 'm': flags |= UREGEX_MULTILINE; break;
        |      case 's': flags |= UREGEX_DOTALL; break;
        |      case 'w': flags |= UREGEX_UWORD; break;
        |      case 'x': flags |= UREGEX_COMMENTS; break;
        |      default: break;
        |    }
        |  }
        |  std::vector<UChar> pattern = decode(patternLine);
        |  std::vector<UChar> input;
        |  while (std::getline(lines, line)) {
        |    size_t colon = line.find(':');
        |    long count = std::atol(line.substr(0, colon).c_str());
        |    std::vector<UChar> part = decode(line.substr(colon + 1));
        |    for (long i = 0; i < count; i++) input.insert(input.end(), part.begin(), part.end());
        |  }
        |  UErrorCode status = U_ZERO_ERROR;
        |  UParseError parseError;
        |  static const UChar empty[1] = {0};
        |  // `uregex_open` rejects the length 0, but takes -1 for a NUL-terminated pattern.
        |  URegularExpression *regex = uregex_open(pattern.empty() ? empty : pattern.data(),
        |                                         pattern.empty() ? -1 : static_cast<int32_t>(pattern.size()), flags,
        |                                         &parseError, &status);
        |  if (U_FAILURE(status)) {
        |    std::fprintf(stderr, "%s at %d\\n", u_errorName(status), parseError.offset);
        |    return 1;
        |  }
        |  uregex_setText(regex, input.empty() ? empty : input.data(), static_cast<int32_t>(input.size()), &status);
        |  std::printf("$StartLine\\n");
        |  std::fflush(stdout);
        |  auto start = std::chrono::steady_clock::now();
        |  if (usage == "prefix-match") {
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
        |  auto time = std::chrono::duration_cast<std::chrono::milliseconds>(std::chrono::steady_clock::now() - start);
        |  if (status == U_REGEX_TIME_OUT) {
        |    std::printf("$EngineLimitLine %s\\n", u_errorName(status));
        |  } else if (status == U_REGEX_STACK_OVERFLOW || status == U_MEMORY_ALLOCATION_ERROR) {
        |    std::printf("$EngineErrorLine %s\\n", u_errorName(status));
        |  } else if (U_FAILURE(status)) {
        |    std::fprintf(stderr, "%s\\n", u_errorName(status));
        |    return 1;
        |  } else {
        |    std::printf("$TimeLine %lld\\n", static_cast<long long>(time.count()));
        |  }
        |  uregex_close(regex);
        |  return 0;
        |}
        |""".stripMargin

  private val ICUSource: SourceFile = SourceFile("RecheckRuntimeAttack.cpp", ICUProgram)

  /** Returns the data for the C++ program using Boost.Regex's function that the usage tells (e.g. `regex_search`) with
    * `match_results` and the match flags, or its function of `u32regex` (e.g. `u32regex_search`), with Boost.Regex's
    * default limits: the complexity limit gives an engine limit, and the stack limit and the memory give engine errors.
    */
  private def boostRegex(
      pattern: UString,
      flags: String,
      dialect: Dialect.BoostRegex,
      usage: UsageKind,
      attack: AttackPattern
  ): RuntimeAttackProgram =
    val options = flags.distinct.filter(c => "EILMNSZcipx".contains(c))
    val executor =
      if hasICU(dialect) then BoostRegexExecutor(BoostRegexICUSource, hasICU = true)
      else BoostRegexExecutor(BoostRegexSource, hasICU = false)
    RuntimeAttackProgram(executor, encodeData(usage.name, options, pattern, attack, wideUnits))

  private def hasICU(dialect: Dialect.BoostRegex): Boolean = dialect.`type` == Dialect.BoostRegex.Type.U32Regex

  private val BoostRegexSource: SourceFile =
    SourceFile("RecheckRuntimeAttack.cpp", boostRegexProgram(hasICU = false))

  private val BoostRegexICUSource: SourceFile =
    SourceFile("RecheckRuntimeAttack.cpp", boostRegexProgram(hasICU = true))

  /** Returns the C++ program of Boost.Regex reading the data of [[encodeData]] from the standard input, which uses
    * `u32regex` with `hasICU`.
    *
    * A prefix match and a contiguous match loop start the match flags with `match_continuous`, and the flag letters add
    * the others.
    */
  private def boostRegexProgram(hasICU: Boolean): String =
    val headers = if hasICU then "#include <boost/regex/icu.hpp>\n#include <unicode/uversion.h>\n" else ""
    val icuVersion = if hasICU then "  std::printf(\" (ICU %s)\", U_ICU_VERSION);\n" else ""
    val subject = if hasICU then "" else "  std::string subject(input.begin(), input.end());\n"
    val regex = if hasICU then "boost::u32regex" else "boost::regex"
    val compile =
      if hasICU then "regex = boost::make_u32regex(pattern.begin(), pattern.end(), options);"
      else "regex.assign(std::string(pattern.begin(), pattern.end()), options);"
    val matchResults =
      if hasICU then "boost::match_results<std::vector<std::uint32_t>::const_iterator>" else "boost::smatch"
    def call(function: String): String =
      if hasICU then s"boost::u32$function(input.cbegin(), input.cend(), match, regex, flags);"
      else s"boost::$function(subject, match, regex, flags);"
    val (string, prefix) = if hasICU then ("input", "u32") else ("subject", "")
    s"""|#include <boost/regex.hpp>
        |#include <boost/version.hpp>
        |$headers
        |#include <chrono>
        |#include <cstdint>
        |#include <cstdio>
        |#include <cstdlib>
        |#include <iostream>
        |#include <iterator>
        |#include <new>
        |#include <sstream>
        |#include <string>
        |#include <vector>
        |
        |static std::vector<std::uint32_t> decode(const std::string &hex) {
        |  std::vector<std::uint32_t> s;
        |  if (hex == "-") return s;
        |  for (std::size_t i = 0; i + 8 <= hex.size(); i += 8) {
        |    s.push_back(static_cast<std::uint32_t>(std::strtoul(hex.substr(i, 8).c_str(), nullptr, 16)));
        |  }
        |  return s;
        |}
        |
        |int main() {
        |  std::printf("$RuntimeLine boost-regex %d.%d.%d", BOOST_VERSION / 100000, BOOST_VERSION / 100 % 1000,
        |              BOOST_VERSION % 100);
        |$icuVersion  std::printf("\\n");
        |  std::fflush(stdout);
        |  std::istringstream lines(std::string(std::istreambuf_iterator<char>(std::cin), {}));
        |  std::string usage, flagsLine, patternLine, line;
        |  std::getline(lines, usage);
        |  std::getline(lines, flagsLine);
        |  std::getline(lines, patternLine);
        |  boost::regbase::flag_type options = boost::regbase::perl;
        |  bool isAnchored = usage == "prefix-match" || usage == "contiguous-match-loop";
        |  boost::match_flag_type flags = isAnchored ? boost::match_continuous : boost::match_default;
        |  for (char c : flagsLine) {
        |    switch (c) {
        |      case 'E': flags |= boost::match_not_null; break;
        |      case 'I': flags |= boost::regex_constants::match_not_initial_null; break;
        |      case 'L': flags |= boost::match_single_line; break;
        |      case 'M': options |= boost::regbase::no_mod_m; break;
        |      case 'N': options |= boost::regbase::newline_alt; break;
        |      case 'S': options |= boost::regbase::no_mod_s; break;
        |      case 'Z': flags |= boost::match_not_dot_null; break;
        |      case 'c': options |= boost::regbase::collate; break;
        |      case 'i': options |= boost::regbase::icase; break;
        |      case 'p': flags |= boost::match_posix; break;
        |      case 'x': options |= boost::regbase::mod_x; break;
        |      default: break;
        |    }
        |  }
        |  std::vector<std::uint32_t> pattern = decode(patternLine);
        |  std::vector<std::uint32_t> input;
        |  while (std::getline(lines, line)) {
        |    std::size_t colon = line.find(':');
        |    long count = std::atol(line.substr(0, colon).c_str());
        |    std::vector<std::uint32_t> part = decode(line.substr(colon + 1));
        |    for (long i = 0; i < count; i++) input.insert(input.end(), part.begin(), part.end());
        |  }
        |$subject  $regex regex;
        |  try {
        |    $compile
        |  } catch (const boost::regex_error &e) {
        |    std::fprintf(stderr, "%s\\n", e.what());
        |    return 1;
        |  }
        |  $matchResults match;
        |  std::printf("$StartLine\\n");
        |  std::fflush(stdout);
        |  auto start = std::chrono::steady_clock::now();
        |  try {
        |    if (usage == "full-match") {
        |      ${call("regex_match")}
        |    } else if (usage == "match-loop") {
        |      boost::${prefix}regex_iterator<decltype($string.cbegin())> it($string.cbegin(), $string.cend(), regex, flags), end;
        |      while (it != end) ++it;
        |    } else if (usage == "contiguous-match-loop") {
        |      auto begin = $string.cbegin(), pos = begin;
        |      while (boost::${prefix}regex_search(pos, $string.cend(), match, regex, flags, begin) && match[0].second > pos) {
        |        pos = match[0].second;
        |      }
        |    } else {
        |      ${call("regex_search")}
        |    }
        |  } catch (const boost::regex_error &e) {
        |    if (e.code() == boost::regex_constants::error_complexity) {
        |      std::printf("$EngineLimitLine %s\\n", e.what());
        |      return 0;
        |    }
        |    if (e.code() != boost::regex_constants::error_stack) {
        |      std::fprintf(stderr, "%s\\n", e.what());
        |      return 1;
        |    }
        |    std::printf("$EngineErrorLine %s\\n", e.what());
        |    return 0;
        |  } catch (const std::bad_alloc &e) {
        |    std::printf("$EngineErrorLine %s\\n", e.what());
        |    return 0;
        |  }
        |  auto time = std::chrono::duration_cast<std::chrono::milliseconds>(std::chrono::steady_clock::now() - start);
        |  std::printf("$TimeLine %lld\\n", static_cast<long long>(time.count()));
        |  return 0;
        |}
        |""".stripMargin

  /** Returns the data of the name of the usage, a pattern and an attack string for the programs reading it from the
    * standard input, whose strings are the units of `units`.
    *
    * The usages share a compiled program. For example, the data of `/^a*$/i` and `'a'.repeat(31) + '!'` in UTF-16 units
    * is the following.
    *
    * {{{
    * match
    * i
    * 005e0061002a0024
    * 31:0061
    * 1:0021
    * }}}
    */
  private def encodeData(
      usage: String,
      flags: String,
      pattern: UString,
      attack: AttackPattern,
      units: UString => String
  ): String =
    val lines = Seq.newBuilder[String]
    lines.addOne(usage)
    lines.addOne(if flags.isEmpty then "-" else flags)
    lines.addOne(if pattern.isEmpty then "-" else units(pattern))
    for (s, t, m) <- attack.pumps do
      if s.nonEmpty then lines.addOne(s"1:${units(s)}")
      lines.addOne(s"${math.max(0, attack.n + m)}:${units(t)}")
    if attack.suffix.nonEmpty then lines.addOne(s"1:${units(attack.suffix)}")
    lines.result().mkString("", "\n", "\n")

  /** Returns the UTF-16 units of the string of the mode in four hexadecimal digits each (e.g. `0061` of `a`). */
  private def utf16Units(unitMode: UnitMode)(s: UString): String = unitMode.encode(s).map(c => hex(c, 4)).mkString

  /** Returns the units of the string in eight hexadecimal digits each (e.g. `00000061` of `a`), which are the bytes or
    * the code points of the string.
    */
  private def wideUnits(s: UString): String = s.iterator.map(c => hex(c, 8)).mkString

  /** Returns the Perl program for `perl` in the C locale, or why the pattern cannot be put in the program as the
    * dialect tells.
    *
    * A regex literal (the default of recheck's Perl dialect) is put in the program, and a string is interpolated into
    * `qr` at runtime. For `MatchLoop`, the program repeats the search until it finds no match.
    */
  private def perl(
      source: String,
      pattern: UString,
      flags: String,
      dialect: Dialect.Perl,
      unitMode: UnitMode,
      usage: UsageKind,
      attack: AttackPattern
  ): Either[String, RuntimeAttackProgram] =
    // `qr` takes only these modifiers, and the others do not change a match.
    val modifiers = flags.filter(c => "msixpodualn".contains(c))
    val bytes = unitMode == UnitMode.Byte
    // Character strings are UTF-8 and byte strings are not, which decides Perl's `/d` rules.
    def flag(name: String): String = if bytes then s"utf8::downgrade($$$name, 1)" else s"utf8::upgrade($$$name)"

    val regex =
      if dialect.source == PerlSource.Literal then
        for
          _ <- Either.cond(
            isPerlSafe(source),
            (),
            "The pattern cannot be a Perl regex literal, which would interpolate a variable or run code"
          )
          delimiter <- PerlDelimiters
            .find(c => !source.contains(c))
            .toRight("The pattern cannot be a Perl regex literal, since it contains every delimiter")
        yield s"qr$delimiter$source$delimiter$modifiers"
      else
        val string = AttackPatternStyle.Perl.literal(pattern)
        Right(s"do { my $$pattern = $string; ${flag("pattern")}; qr/$$pattern/$modifiers }")
    regex.map: regex =>
      val input = attack.toString(AttackPatternStyle.Perl)
      val pragma = if bytes then "" else "use utf8;\n"
      val call = usage match
        case UsageKind.Match     => "my $matched = $input =~ $regex;"
        case UsageKind.MatchLoop => "1 while $input =~ /$regex/g;"
        // Perl has only the usages above.
        // $COVERAGE-OFF$
        case UsageKind.PrefixMatch | UsageKind.FullMatch | UsageKind.ContiguousMatchLoop => sys.error("unreachable")
        // $COVERAGE-ON$
      // `stripMargin` does not take the regex literal, whose lines may start with `|`.
      val script =
        s"""|${pragma}use POSIX ();
            |use Time::HiRes ();
            |$$| = 1;
            |POSIX::setlocale(POSIX::LC_ALL(), "C");
            |print "$RuntimeLine perl " . sprintf("%vd", $$^V) . "\\n";
            |my $$regex = """.stripMargin + regex + s""";
            |my $$input = $input;
            |${flag("input")};
            |print "$StartLine\\n";
            |my $$start = Time::HiRes::clock_gettime(Time::HiRes::CLOCK_MONOTONIC());
            |$call
            |printf "$TimeLine %d\\n", (Time::HiRes::clock_gettime(Time::HiRes::CLOCK_MONOTONIC()) - $$start) * 1000;
            |""".stripMargin
      RuntimeAttackProgram(PerlExecutor, script)

  /** The delimiters of a Perl regex literal, which do not pair and keep interpolation. */
  private val PerlDelimiters: Seq[Char] = "/!,;~%&:=\"|^-".toSeq

  /** Checks whether the Perl regex literal neither interpolates variables nor runs code. */
  private def isPerlSafe(source: String): Boolean =
    val code = Seq("(?{", "(??{", "(*{").exists(source.contains)
    var i = 0
    var safe = !code
    while safe && i < source.length do
      val next = if i + 1 < source.length then Some(source.charAt(i + 1)) else None
      source.charAt(i) match
        case '\\' => i += 1
        // `$` interpolates a variable unless it is followed by `)`, `|` or the end.
        case '$' => safe = next.forall(c => c == ')' || c == '|')
        // `@` interpolates an array when it is followed by a name or a block.
        case '@' => safe = !next.exists(c => c.isLetterOrDigit || "_{$:^".contains(c))
        case _   => ()
      i += 1
    safe

  /** Returns the PHP program for `php` with the default settings of `pcre.*`, using the function that the usage tells
    * (e.g. `preg_match`), or why the pattern cannot be put in the program.
    *
    * The backtrack limit gives an engine limit, and the recursion limit (PCRE2's depth limit) and the JIT stack limit
    * give engine errors.
    */
  private def php(
      source: String,
      pattern: UString,
      flags: String,
      unitMode: UnitMode,
      usage: UsageKind,
      attack: AttackPattern
  ): Either[String, RuntimeAttackProgram] =
    val function = usage match
      case UsageKind.Match     => "preg_match"
      case UsageKind.MatchLoop => "preg_match_all"
      // PHP has only the usages above.
      // $COVERAGE-OFF$
      case UsageKind.PrefixMatch | UsageKind.FullMatch | UsageKind.ContiguousMatchLoop => sys.error("unreachable")
      // $COVERAGE-ON$
    PHPDelimiters
      .find(c => !source.contains(c))
      .toRight("The pattern cannot be a PHP regex, since it contains every delimiter")
      .map: delimiter =>
        val style = AttackPatternStyle.PHP(bytes = unitMode == UnitMode.Byte)
        val regex = style.literal(unitMode.decode(s"$delimiter") ++ pattern ++ unitMode.decode(s"$delimiter$flags"))
        val input = attack.toString(style)
        val script =
          s"""|<?php
              |echo "$RuntimeLine php ", PHP_VERSION, " (PCRE2 ", PCRE_VERSION, ", pcre.jit=", ini_get('pcre.jit'), ", pcre.backtrack_limit=", ini_get('pcre.backtrack_limit'), ", pcre.recursion_limit=", ini_get('pcre.recursion_limit'), ")\\n";
              |$$regex = $regex;
              |$$input = $input;
              |if (@preg_match($$regex, '') === false) {
              |  fwrite(STDERR, (error_get_last()['message'] ?? preg_last_error_msg()) . "\\n");
              |  exit(1);
              |}
              |echo "$StartLine\\n";
              |$$start = hrtime(true);
              |$$result = $function($$regex, $$input);
              |$$time = intdiv(hrtime(true) - $$start, 1000000);
              |if ($$result === false) {
              |  if (preg_last_error() === PREG_BACKTRACK_LIMIT_ERROR) {
              |    echo "$EngineLimitLine ", preg_last_error_msg(), "\\n";
              |    exit(0);
              |  }
              |  if (in_array(preg_last_error(), [PREG_RECURSION_LIMIT_ERROR, PREG_JIT_STACKLIMIT_ERROR], true)) {
              |    echo "$EngineErrorLine ", preg_last_error_msg(), "\\n";
              |    exit(0);
              |  }
              |  fwrite(STDERR, preg_last_error_msg() . "\\n");
              |  exit(1);
              |}
              |echo "$TimeLine ", $$time, "\\n";
              |""".stripMargin
        RuntimeAttackProgram(PHPExecutor, script)

  /** The delimiters of a PHP regex, preferring printable ones. */
  private val PHPDelimiters: Seq[Char] = "/#~!%@;,|=:".toSeq ++ ((1 to 8) ++ (14 to 31)).map(_.toChar)

  /** Returns an expression of the union of the flags, or the default for no flags. */
  private def union(flags: Seq[String], none: String): String = if flags.isEmpty then none else flags.mkString(" | ")

  private def hex(c: Int, width: Int): String =
    val s = Integer.toHexString(c)
    "0" * (width - s.length) + s
