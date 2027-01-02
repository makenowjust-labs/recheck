package codes.quine.labs.resyntax.ir

import codes.quine.labs.resyntax.ast.BacktrackStrategy.Greedy
import codes.quine.labs.resyntax.ast.BacktrackStrategy.Lazy
import codes.quine.labs.resyntax.ast.FlagSet
import codes.quine.labs.resyntax.ast.SourceLocation
import codes.quine.labs.resyntax.charset.CharSet
import codes.quine.labs.resyntax.charset.UString
import codes.quine.labs.resyntax.charset.UTF16Encoding
import codes.quine.labs.resyntax.charset.UnitMode
import codes.quine.labs.resyntax.dialect.Dialect
import codes.quine.labs.resyntax.dialect.LineTerminatorSet
import codes.quine.labs.resyntax.ir.IRQuantifier.Bounded
import codes.quine.labs.resyntax.ir.IRQuantifier.Exact
import codes.quine.labs.resyntax.ir.IRQuantifier.Unbounded
import codes.quine.labs.resyntax.ir.IRRequiredLiterals.Run
import codes.quine.labs.resyntax.ir.build.IRBuilder
import codes.quine.labs.resyntax.parser.Parser

class IRPatternSuite extends munit.FunSuite:

  def parse(source: String, flags: String = "", dialect: Dialect = Dialect.JavaScript()): IRPattern =
    val flagSet = FlagSet.parse(flags, dialect)
    IRBuilder.build(Parser.parse(source, flagSet, dialect), flagSet, dialect).ir

  /** Checks a property of patterns, given as pairs of a source and the expected value. */
  def check[A](name: String, flags: String = "", dialect: Dialect = Dialect.JavaScript())(f: IRPattern => A)(
      cases: (String, A)*
  )(using loc: munit.Location): Unit =
    test(s"$name${if flags.isEmpty then "" else s" /$flags"}${
        if dialect == Dialect.JavaScript() then "" else s" in $dialect"
      }"):
      for (source, expected) <- cases do assertEquals(f(parse(source, flags, dialect)), expected, source)

  check("IRPattern#existsLineAssertion")(_.existsLineAssertion)(
    ".|^" -> true,
    "^|." -> true,
    ".|." -> false,
    ".^" -> true,
    "^." -> true,
    ".." -> false,
    "(^)" -> true,
    "(.)" -> false,
    "(?<foo>^)" -> true,
    "(?:^)" -> true,
    "(?:^)*" -> true,
    ".*" -> false,
    "(?:^)+" -> true,
    "(?:^)?" -> true,
    "(?:^){2}" -> true,
    "(?=^)" -> true,
    "(?=.)" -> false,
    "(?<=^)" -> true,
    "(?<=.)" -> false,
    "^" -> true,
    "$" -> true,
    "\\B" -> false,
    "\\b" -> false,
    "." -> false
  )

  check("IRPattern#existsLineAssertion", dialect = Dialect.Python())(_.existsLineAssertion)(
    "\\A" -> true,
    "\\Z" -> true,
    "$" -> true,
    "(?>^)" -> true
  )

  check("IRPattern#existsLineAssertionInMiddle")(_.existsLineAssertionInMiddle)(
    ".|^" -> false,
    "^|." -> false,
    ".|$" -> false,
    "$|." -> false,
    ".|." -> false,
    ".^" -> true,
    "^." -> false,
    ".$" -> false,
    "$." -> true,
    ".." -> false,
    "(^)" -> false,
    "($)" -> false,
    "(?<foo>^)" -> false,
    "(?:$)" -> false,
    "(?:^)*" -> true,
    "(?:$)*" -> true,
    ".*" -> false,
    "(?:^)+" -> true,
    "(?=^)" -> true,
    "(?=$)" -> true,
    "(?=.)" -> false,
    "(?<=^)" -> true,
    "(?<=$)" -> true,
    "^" -> false,
    "$" -> false,
    "\\b" -> false,
    "." -> false
  )

  check("IRPattern#existsLineAssertionInMiddle", dialect = Dialect.Java())(_.existsLineAssertionInMiddle)(
    "(?>^a)" -> false,
    "a(?>^)" -> true,
    "(?>a$)" -> true,
    "a\\Z" -> false,
    "\\Za" -> true
  )

  check("IRPattern#everyBeginPointIsLineBegin")(_.everyBeginPointIsLineBegin)(
    "^|^" -> true,
    ".|^" -> false,
    "^|." -> false,
    ".|." -> false,
    ".^" -> false,
    "^." -> true,
    ".." -> false,
    "(^)" -> true,
    "(.)" -> false,
    "(?<foo>^)" -> true,
    "(?:^)" -> true,
    "^" -> true,
    "$" -> false,
    "." -> false
  )

  check("IRPattern#everyBeginPointIsNotLineBegin")(_.everyBeginPointIsNotLineBegin)(
    "^|^" -> false,
    ".|^" -> false,
    "^|." -> false,
    ".|." -> true,
    ".^" -> true,
    "^." -> false,
    ".." -> true,
    "(^)" -> false,
    "(.)" -> true,
    "(?<foo>^)" -> false,
    "(?:.)" -> true,
    "^" -> false,
    "$" -> true,
    "." -> true
  )

  check("IRPattern#everyEndPointIsLineEnd")(_.everyEndPointIsLineEnd)(
    "$|$" -> true,
    ".|$" -> false,
    "$|." -> false,
    ".|." -> false,
    ".$" -> true,
    "$." -> false,
    ".." -> false,
    "($)" -> true,
    "(.)" -> false,
    "(?<foo>$)" -> true,
    "(?:$)" -> true,
    "^" -> false,
    "$" -> true,
    "." -> false
  )

  check("IRPattern#everyEndPointIsLineEnd", dialect = Dialect.Java())(_.everyEndPointIsLineEnd)(
    "(?>a$)" -> false,
    "(?>a)$" -> true,
    "(?>a)" -> false
  )

  check("IRPattern#everyEndPointIsNotLineEnd")(_.everyEndPointIsNotLineEnd)(
    "$|$" -> false,
    ".|$" -> false,
    "$|." -> false,
    ".|." -> true,
    ".$" -> false,
    "$." -> true,
    ".." -> true,
    "($)" -> false,
    "(.)" -> true,
    "(?<foo>$)" -> false,
    "(?:.)" -> true,
    "^" -> true,
    "$" -> false,
    "." -> true
  )

  check("IRPattern#isBounded")(_.isBounded)(
    ".|." -> true,
    ".*|." -> false,
    ".|.*" -> false,
    ".." -> true,
    ".*." -> false,
    "..*" -> false,
    "(.)" -> true,
    "(.*)" -> false,
    "(?<x>.)" -> true,
    "(?<x>.*)" -> false,
    "(?:.)" -> true,
    "(?:.*)" -> false,
    ".*" -> false,
    ".+" -> false,
    ".?" -> true,
    ".{1}" -> true,
    ".{1,}" -> false,
    ".{1,2}" -> true,
    "(?=.)" -> true,
    "(?=.*)" -> false,
    "(?<=.)" -> true,
    "(?<=.*)" -> false,
    "(.)\\1" -> true
  )

  check("IRPattern#isBounded", dialect = Dialect.Ruby())(_.isBounded)(
    "(?>a)" -> true,
    "(?>a+)" -> false,
    "a++" -> false,
    // An unsupported node may repeat infinitely (e.g. a recursion).
    "(?~a)" -> false
  )

  check("IRPattern#isStepBounded")(_.isStepBounded)(
    "^a{2}" -> true,
    "^a*" -> false,
    // The matching starts at each position.
    "a{2}" -> false
  )

  check("IRPattern#size")(_.size)(
    ".|." -> 3,
    ".." -> 2,
    "(.)" -> 1,
    "(?<x>.)" -> 1,
    "(?:.)" -> 1,
    "" -> 0,
    ".*" -> 2,
    ".+" -> 2,
    ".?" -> 2,
    ".{2}" -> 2,
    ".{0,}" -> 2,
    ".{1,}" -> 2,
    ".{2,}" -> 3,
    ".{0,1}" -> 2,
    ".{2,3}" -> 4,
    "(?=.)" -> 2,
    "(?<=.)" -> 2,
    "." -> 1
  )

  check("IRPattern#size", dialect = Dialect.PCRE())(_.size)(
    "(*napla:.)" -> 2,
    "(?<*.)" -> 2
  )

  check("IRPattern#size", dialect = Dialect.Java())(_.size)(
    "(?>..)" -> 2,
    ".*+" -> 2,
    ".{1,}+" -> 2,
    ".++" -> 2
  )

  check("IRPattern#repeatCount")(_.repeatCount)(
    ".*" -> 0,
    ".+" -> 0,
    ".?" -> 0,
    ".{2}" -> 2,
    ".{2,2}" -> 2,
    ".{0,}" -> 0,
    ".{1,}" -> 0,
    ".{2,}" -> 2,
    ".{0,1}" -> 0,
    ".{2,3}" -> 3,
    "(?:.{2}){3}" -> 5,
    "(?=.{2})|.{3}" -> 5,
    "(?:.{5,})*" -> 5,
    "(?:.{5,}){10}" -> 15,
    "(?<x>.{5,})?" -> 5,
    "(?<=.{4,6})" -> 6,
    "\\{2}" -> 0
  )

  check("IRPattern#stepCount")(_.stepCount)(
    "^" -> 0.0,
    "^abc" -> 3.0,
    "^(?:a|b)c" -> 4.0,
    "^(?:a|a){3}$" -> 14.0,
    "^(?:a|a|a){3}$" -> 39.0,
    "^a{0,2}a" -> 5.0,
    "^(?:a?){3}a" -> 15.0,
    // An unbounded repetition iterates the least times, or once.
    "^a*b{3,}" -> 4.0,
    // The matching starts at each position.
    "ab" -> 6.0,
    // A look-around has the only path to go on.
    "^(?=(?:a|a){2})b" -> 7.0,
    "^(?<=(?:a|a){2})b" -> 7.0,
    // A look-behind reads its sequence from the last.
    "^(?=(?:a|a)b{3})" -> 8.0,
    "^(?<=(?:a|a)b{3})" -> 5.0,
    "^(?<=b{3}(?:a|a))" -> 8.0,
    "^(?<=(?=(?:a|a)b{3}))" -> 8.0,
    // A back-reference compares the characters of the group.
    "^(a{3})\\1" -> 6.0,
    "^(a)(\\1\\1)\\2" -> 5.0,
    "^(a\\1)" -> Double.MaxValue,
    "^(?:a|a){2000}" -> Double.MaxValue,
    "^(?:){2000}" -> 0.0
  )

  check("IRPattern#stepCount", flags = "v")(_.stepCount)(
    "^[\\q{abc|de}f]g" -> 9.0,
    "[\\q{abc|de}f]g" -> 45.0
  )

  check("IRPattern#stepCount", dialect = Dialect.PCRE())(_.stepCount)(
    "^(?>a|a)b" -> 3.0,
    "^(*napla:a|a)b" -> 4.0,
    "^(*naplb:(?:a|a))b" -> 4.0,
    // The branch of more steps counts.
    "^(a)(?(1)b|cd)" -> 3.0,
    "^(?(?=ab)c|d)" -> 3.0,
    "^(?(?<=ab)c|d)" -> 3.0,
    // So does the width of the branch for a reference.
    "^(a)((?(1)b|cd))\\2" -> 5.0,
    "^((?(?=ab)c|d))\\1" -> 6.0,
    "^((?(?<=ab)c|d))\\1" -> 6.0,
    // A reference to groups of the same index takes the widest one.
    "^(?|(a)|(bc))\\1" -> 7.0
  )

  check("IRPattern#stepCount", dialect = Dialect.Ruby())(_.stepCount)(
    // A reference compares every capture of the name until one matches.
    "\\A(?<x>aa)(?<x>ab)\\k<x>" -> 8.0,
    "\\A(?<x>aa)(?<x>ab)(?<y>\\k<x>)\\k<y>" -> 10.0,
    "\\A(.)\\1" -> 2.0
  )

  check("IRPattern#stepCount", dialect = Dialect.Ruby(), flags = "i")(_.stepCount)(
    // A character folds to three characters at most (e.g. `ΐ`).
    "\\A(.)\\1" -> 4.0,
    "\\A(.)(\\1)\\2" -> 7.0,
    "\\A(.)(?:\\1|\\1){2}" -> 19.0,
    // `ß` is `(?:ss|ß)`, whose foldings are of two characters.
    "\\A(ß)\\1" -> 7.0,
    "\\A([a-z])\\1" -> 2.0
  )

  check("IRPattern#stepCount", dialect = Dialect.Java())(_.stepCount)(
    // The look-behind starts from one to three characters before.
    "^(?<=a{1,3})b" -> 10.0,
    // It reads its sequence from the first.
    "^(?<=(?:a|a)b{3})" -> 8.0,
    "^(?<=b{3}(?:a|a))" -> 5.0
  )

  /** Returns the step counts of the look-behinds in the pre-order. */
  def lookBehindStepCounts(ir: IRPattern): Seq[Double] =
    val lookBehinds = ir.node.collect { case data: IRNodeData.LookBehind => IRNode(data) }
    lookBehinds.map(ir.lookBehindStepCount)

  check("IRPattern#lookBehindStepCount")(lookBehindStepCounts)(
    "(?<=a)b(?<!b{3}(?:a|a))" -> Seq(1.0, 8.0),
    "(?<=(?<=a)b)" -> Seq(2.0, 1.0),
    "(?<=a*)" -> Seq(Double.PositiveInfinity),
    "(a*)(?<=\\1)" -> Seq(Double.PositiveInfinity)
  )

  check("IRPattern#lookBehindStepCount", dialect = Dialect.Java())(lookBehindStepCounts)("(?<=a{1,3})b" -> Seq(9.0))

  /** Returns the quantifiers in the pre-order after approximating the repetitions to the sum of counts below `5`. */
  def approximated(ir: IRPattern): Seq[IRQuantifier] =
    ir.approximateRepeats(5).node.collect { case IRNodeData.Repeat(_, q) => q }

  check("IRPattern#approximateRepeats")(approximated)(
    "a{2}b{2}" -> Seq(Exact(2), Exact(2)),
    "a{3}b{4}" -> Seq(Exact(3), Unbounded(1, Greedy)),
    "a{4}b{3}" -> Seq(Unbounded(1, Greedy), Exact(3)),
    // On a tie, the later one is approximated first.
    "a{3}b{3}" -> Seq(Exact(3), Unbounded(1, Greedy)),
    "(?:a{2}){3}" -> Seq(Unbounded(1, Greedy), Exact(2)),
    "a{0,6}?" -> Seq(Unbounded(0, Lazy)),
    "a{2,6}" -> Seq(Unbounded(1, Greedy)),
    "a{6,}" -> Seq(Unbounded(1, Greedy)),
    "a*b+c?d{6}" -> Seq(Unbounded(0, Greedy), Unbounded(1, Greedy), Bounded(0, 1, Greedy), Unbounded(1, Greedy)),
    "(?:a?){6}" -> Seq(Exact(6), Bounded(0, 1, Greedy)),
    "(?<=a{4})b{3}" -> Seq(Exact(4), Unbounded(1, Greedy)),
    "(?=a{6})(b{6})|c{6}" -> Seq(Unbounded(1, Greedy), Unbounded(1, Greedy), Unbounded(1, Greedy))
  )

  check("IRPattern#approximateRepeats", dialect = Dialect.PCRE())(approximated)(
    "(?>a{6})(?*b{6})(?<*c{4})d{3}" -> Seq(Unbounded(1, Greedy), Unbounded(1, Greedy), Exact(4), Unbounded(1, Greedy)),
    "(?(?=a{6})b{6}|c)(?(?<=d{4})e{3})(f)(?(1)g{6})" ->
      Seq(Unbounded(1, Greedy), Unbounded(1, Greedy), Exact(4), Unbounded(1, Greedy), Unbounded(1, Greedy))
  )

  /** Returns the quantifiers in the pre-order after flattening the repetitions to the sum of counts below `5`. */
  def flattened(ir: IRPattern): Seq[IRQuantifier] =
    ir.flattenRepeats(5).node.collect { case IRNodeData.Repeat(_, q) => q }

  check("IRPattern#flattenRepeats")(flattened)(
    "a{2}b{2}" -> Seq(Exact(2), Exact(2)),
    "a{3}b{4}" -> Seq(Exact(3), Exact(1)),
    "(?:a{2}){3}" -> Seq(Exact(1), Exact(2)),
    "a{0,6}?" -> Seq(Bounded(0, 1, Lazy)),
    "a{2,6}" -> Seq(Exact(1)),
    "a{6,}" -> Seq(Unbounded(1, Greedy)),
    // A repetition whose body loops, or refers to a capture, is approximated.
    "(?:a*b){6}" -> Seq(Unbounded(1, Greedy), Unbounded(0, Greedy)),
    "(a)(?:b\\1){6}" -> Seq(Unbounded(1, Greedy)),
    // So is a repetition in an unbounded repetition, which enters it again and again.
    "(?:a{2,6}b)*" -> Seq(Unbounded(0, Greedy), Unbounded(1, Greedy)),
    "(?:(?=a{6})b)+" -> Seq(Unbounded(1, Greedy), Unbounded(1, Greedy))
  )

  // A repetition whose body has an unsupported node, which may be a recursion, is approximated too.
  check("IRPattern#flattenRepeats", dialect = Dialect.Ruby())(flattened)(
    "(?:(?~a)b){6}" -> Seq(Unbounded(1, Greedy))
  )

  /** Returns the quantifiers in the pre-order and whether an assertion is left, after dropping the universal tail. */
  def tailDropped(ir: IRPattern): (Seq[IRQuantifier], Boolean) =
    val node = ir.dropUniversalTail.node
    (node.collect { case IRNodeData.Repeat(_, q) => q }, node.exists(_.isInstanceOf[IRNodeData.Assert]))

  check("IRPattern#dropUniversalTail", "s")(tailDropped)(
    "a*b.*" -> (Seq(Unbounded(0, Greedy)), false),
    "a*b.*$" -> (Seq(Unbounded(0, Greedy)), false),
    "a*b(.*?)$" -> (Seq(Unbounded(0, Greedy)), false),
    "(?:a.*|b.*)$" -> (Seq.empty, false),
    // `.+` fails at the end of the string, and so does `$` after `a`.
    "a.+$" -> (Seq(Unbounded(1, Greedy)), true),
    "(?:a|b.*)$" -> (Seq(Unbounded(0, Greedy)), true),
    "a.*b" -> (Seq(Unbounded(0, Greedy)), false)
  )

  // Without `s`, `.` does not match a line terminator.
  check("IRPattern#dropUniversalTail")(tailDropped)(
    "a.*$" -> (Seq(Unbounded(0, Greedy)), true)
  )

  // A longest-match pattern keeps its tail.
  check("IRPattern#dropUniversalTail", "sp", Dialect.PythonRegex())(tailDropped)(
    "a*b.*" -> (Seq(Unbounded(0, Greedy), Unbounded(0, Greedy)), false)
  )

  check("IRPattern#needsLineTerminatorDistinction", "m")(_.needsLineTerminatorDistinction)(
    ".|^" -> true,
    "^|." -> true,
    ".|." -> false,
    ".^" -> true,
    "(^)" -> true,
    "(.)" -> false,
    "(?<foo>^)" -> true,
    "(?:^)*" -> true,
    "(?:^){2}" -> true,
    "(?=^)" -> true,
    "(?<=^)" -> true,
    "(?<=.)" -> false,
    "^" -> true,
    "$" -> true,
    "\\B" -> false,
    "\\b" -> false,
    "." -> false
  )

  check("IRPattern#needsLineTerminatorDistinction")(_.needsLineTerminatorDistinction)("^" -> false)

  check("IRPattern#needsInputTerminatorDistinction", "m")(_.needsInputTerminatorDistinction)(
    "^" -> true,
    "$" -> true,
    "." -> false
  )

  check("IRPattern#needsInputTerminatorDistinction")(_.needsInputTerminatorDistinction)(
    "." -> false,
    ".^" -> true,
    "^.$" -> false,
    "^." -> false,
    ".$" -> false,
    "^|." -> true,
    ".|$" -> true
  )

  check("IRPattern#needsSigmaStarAtBegin", "m")(_.needsSigmaStarAtBegin)("." -> true, "^" -> true)
  check("IRPattern#needsSigmaStarAtBegin")(_.needsSigmaStarAtBegin)("." -> true, "^" -> false)
  check("IRPattern#needsSigmaStarAtBegin", "y")(_.needsSigmaStarAtBegin)("." -> false)
  check("IRPattern#needsSigmaStarAtBegin", "A", Dialect.PCRE())(_.needsSigmaStarAtBegin)("." -> false)
  check("IRPattern#needsSigmaStarAtBegin", dialect = Dialect.Ruby())(_.needsSigmaStarAtBegin)(
    "^" -> true,
    "\\A" -> false
  )

  check("IRPattern#needsSigmaStarAtEnd", "m")(_.needsSigmaStarAtEnd)("." -> true, "$" -> true)
  check("IRPattern#needsSigmaStarAtEnd")(_.needsSigmaStarAtEnd)("." -> true, "$" -> false)
  check("IRPattern#needsSigmaStarAtEnd", "y")(_.needsSigmaStarAtEnd)("." -> true, "$" -> false)
  check("IRPattern#needsSigmaStarAtEnd", dialect = Dialect.Python())(_.needsSigmaStarAtEnd)(
    "a$" -> false,
    "a\\Z" -> false,
    "a" -> true
  )

  // The searches after the first one of a loop start in the middle of the input, and only the last one reaches the end.
  locally:
    val matchLoop = Dialect.Java(Dialect.Java.Usage.MatchLoop)
    val contiguousMatchLoop = Dialect.Java(Dialect.Java.Usage.ContiguousMatchLoop)
    check("IRPattern#needsInputTerminatorDistinction", dialect = matchLoop)(_.needsInputTerminatorDistinction)(
      "." -> false,
      "^.$" -> true,
      "^." -> true,
      ".$" -> true
    )
    check("IRPattern#needsSigmaStarAtBegin", dialect = matchLoop)(_.needsSigmaStarAtBegin)(
      "." -> true,
      "\\A." -> false,
      "\\G." -> false,
      "\\A.|\\G." -> false
    )
    check("IRPattern#needsSigmaStarAtBegin", dialect = contiguousMatchLoop)(_.needsSigmaStarAtBegin)("." -> false)
    for dialect <- Seq(matchLoop, contiguousMatchLoop) do
      check("IRPattern#startsAfterInputBegin", dialect = dialect)(_.startsAfterInputBegin)(
        "." -> true,
        "\\A." -> false,
        "\\G." -> true
      )
      check("IRPattern#needsSigmaStarAtEnd", dialect = dialect)(_.needsSigmaStarAtEnd)("." -> true, ".\\z" -> true)
      check("IRPattern#chompTextEndsInMiddle", dialect = dialect)(_.chompTextEndsInMiddle.size)(".\\Z" -> 1)
    check("IRPattern#startsAfterInputBegin", dialect = Dialect.Java())(_.startsAfterInputBegin)(
      "." -> true,
      "\\A." -> false,
      "\\G." -> false
    )
    check("IRPattern#chompTextEndsInMiddle", dialect = Dialect.Java())(_.chompTextEndsInMiddle.size)(
      ".\\Z" -> 0,
      "(?>.\\Z)" -> 1
    )

  test("IRPattern#universe"):
    assertEquals(parse("a").universe, UnitMode.UTF16.universe)
    assertEquals(parse("a", "u").universe, UnitMode.CodePoint.universe)
    assertEquals(parse("a", "", Dialect.Python()).universe, UnitMode.CodePoint.universe)
    assertEquals(parse("a", "", Dialect.Ruby()).universe, UnitMode.CodePoint.universe.diff(UTF16Encoding.Surrogates))
    assertEquals(parse("a", "u", Dialect.PCRE()).universe, UnitMode.CodePoint.universe.diff(UTF16Encoding.Surrogates))
    assertEquals(parse("a", "", Dialect.PCRE()).universe, UnitMode.Byte.universe)

  test("IRPattern#assertionLineTerminators"):
    assertEquals(parse("^a$|\\b", "m").assertionLineTerminators, Seq(LineTerminatorSet.JavaScript))
    assertEquals(parse("^a$", "").assertionLineTerminators, Seq.empty)
    assertEquals(parse("(?m:^)a$", "", Dialect.Java()).assertionLineTerminators, Seq(LineTerminatorSet.Java))

  check("IRPattern#parts")(_.parts)(
    "xyz.0" -> Set(UnitMode.UTF16.decode("xyz")),
    "(?:xyz)" -> Set(UnitMode.UTF16.decode("xyz")),
    "xyz|." -> Set(UnitMode.UTF16.decode("xyz")),
    "(xyz)" -> Set(UnitMode.UTF16.decode("xyz")),
    "(?<x>xyz)" -> Set(UnitMode.UTF16.decode("xyz")),
    "(?:xyz)*" -> Set(UnitMode.UTF16.decode("xyz")),
    "(?:xyz)+" -> Set(UnitMode.UTF16.decode("xyz")),
    "(?:xyz)?" -> Set(UnitMode.UTF16.decode("xyz")),
    "(?:xyz){2}" -> Set(UnitMode.UTF16.decode("xyz")),
    "(?=xyz)" -> Set(UnitMode.UTF16.decode("xyz")),
    "(?<=xyz)" -> Set(UnitMode.UTF16.decode("xyz")),
    "." -> Set.empty[UString],
    "x" -> Set.empty[UString],
    // A set of one character is a literal however it is written.
    "x[y]z\\d" -> Set(UnitMode.UTF16.decode("xyz")),
    "x[yz]" -> Set.empty[UString],
    "\\x41\\n" -> Set(UnitMode.UTF16.decode("A\n")),
    "😀" -> Set(UnitMode.UTF16.decode("😀"))
  )

  check("IRPattern#parts", "i")(_.parts)(
    "xyz.0" -> Set(UnitMode.UTF16.decode("XYZ")),
    "a\\n\\\\b" -> Set(UnitMode.UTF16.decode("A\n\\B"))
  )

  check("IRPattern#parts", "iu")(_.parts)(
    "a😀" -> Set(UnitMode.CodePoint.decode("A😀")),
    "XYZ" -> Set(UnitMode.UTF16.decode("XYZ")),
    "😀" -> Set.empty[UString]
  )

  check("IRPattern#parts", "i", Dialect.Python())(_.parts)("xyz" -> Set(UnitMode.UTF16.decode("XYZ")))

  check("IRPattern#readStartLocations")(_.readStartLocations(1))(
    "xyz.0" -> Set(SourceLocation(0, 1), SourceLocation(3, 4), SourceLocation(4, 5)),
    "x.yz" -> Set(SourceLocation(0, 1), SourceLocation(1, 2), SourceLocation(2, 3)),
    "(?:xy)*" -> Set(SourceLocation(3, 4)),
    "x" -> Set(SourceLocation(0, 1)),
    "x|yz" -> Set(SourceLocation(0, 1), SourceLocation(2, 3)),
    "(a)\\1[bc]" -> Set(SourceLocation(1, 2), SourceLocation(3, 5), SourceLocation(5, 9)),
    // A look-behind reads backward, and a look-ahead in it reads forward.
    "(?<=xyz)" -> Set(SourceLocation(6, 7)),
    "(?<!xy(?=ab))" -> Set(SourceLocation(5, 6), SourceLocation(9, 10))
  )

  // A look-behind of Java is matched forward.
  check("IRPattern#readStartLocations", "", Dialect.Java())(_.readStartLocations(1))(
    "(?<=xyz)" -> Set(SourceLocation(4, 5))
  )

  // A part has the characters read first up to the size.
  check("IRPattern#readStartLocations: two characters of a part")(_.readStartLocations(2))(
    "wxyz.0" -> Set(SourceLocation(0, 1), SourceLocation(1, 2), SourceLocation(4, 5), SourceLocation(5, 6)),
    "(?<=xyz)" -> Set(SourceLocation(5, 6), SourceLocation(6, 7)),
    "x" -> Set(SourceLocation(0, 1))
  )

  // A look-around of a condition reads as one outside a condition does, and the branches read as the outside does.
  check("IRPattern#readStartLocations", "", Dialect.DotNet())(_.readStartLocations(1))(
    "(?(?=ab)cd|ef)" -> Set(SourceLocation(5, 6), SourceLocation(8, 9), SourceLocation(11, 12)),
    "(?<=(?(?<=ab)cd|ef))" -> Set(SourceLocation(11, 12), SourceLocation(14, 15), SourceLocation(17, 18)),
    // A condition on a capture group reads no character.
    "(a)?(?(1)bc|de)" -> Set(SourceLocation(1, 2), SourceLocation(9, 10), SourceLocation(12, 13))
  )

  // A non-atomic look-around reads as an atomic one does.
  check("IRPattern#readStartLocations", "", Dialect.PCRE())(_.readStartLocations(1))(
    "(?*xy)" -> Set(SourceLocation(3, 4)),
    "(?<*xy)" -> Set(SourceLocation(4, 5))
  )

  check("IRPattern#nestedRepeatLocations")(_.nestedRepeatLocations)(
    "(?:a*b)*c*" -> Set(SourceLocation(3, 4)),
    "(a+|[bc])+" -> Set(SourceLocation(1, 2)),
    "(?:(a)(?:\\1b)*)*" -> Set(SourceLocation(9, 11), SourceLocation(11, 12)),
    // A bounded repeat is not one of the nested repeats, but the nodes in it are in the outer ones.
    "(?:a{1,9}b)*" -> Set.empty,
    "(?:(?:ab?)*c)*" -> Set(SourceLocation(6, 7), SourceLocation(7, 8)),
    "(?:a|a)*" -> Set.empty
  )

  check("IRPattern#literalSets")(_.literalSets)(
    "ab[cd]." -> Set(CharSet.single('a'), CharSet.single('b')),
    "[a]\\d" -> Set(CharSet.single('a')),
    "\\d" -> Set.empty
  )

  // A literal character of a case-insensitive pattern has its case variants.
  check("IRPattern#literalSets", "i")(_.literalSets)("a[bc]" -> Set(CharSet.of('A', 'a')))

  /** Returns the required literals of the runs, each after the number of other characters, and the number of the ones
    * after them.
    */
  def literals(runs: (Int, String)*)(rest: Int): IRRequiredLiterals =
    IRRequiredLiterals(runs.map((before, str) => Run(before, str.map(c => CharSet.single(c)))), rest)

  check("IRPattern#requiredLiterals")(_.requiredLiterals)(
    "ab.c" -> literals(0 -> "ab", 1 -> "c")(0),
    "\\d{2,}a.+" -> literals(2 -> "a")(1),
    "a(bc)(?:d)" -> literals(0 -> "a", 0 -> "bc", 0 -> "d")(0),
    "(?:ab)+c{2}d{2,3}" -> literals(0 -> "ab", 0 -> "c", 1 -> "d")(1),
    "a*b?c{0}d{0,2}" -> IRRequiredLiterals.empty,
    "(?:ab|c)(?:d|)" -> literals()(1),
    "(a)\\1b" -> literals(0 -> "a", 0 -> "b")(0),
    // The characters that a look-around reads are not of the match.
    "(?=a)(?<!b)[cd]" -> literals()(1)
  )

  check("IRPattern#requiredLiterals", "v")(_.requiredLiterals)(
    "[\\q{abc|de}]" -> literals()(2),
    "[\\q{abc}\\d]" -> literals()(1)
  )

  check("IRPattern#requiredLiterals", "i")(_.requiredLiterals)(
    "a\\d" -> IRRequiredLiterals(Seq(Run(0, Seq(CharSet.of('A', 'a')))), 1)
  )

  check("IRPattern#requiredLiterals", "", Dialect.PCRE())(_.requiredLiterals)(
    "(?>a)b" -> literals(0 -> "a", 0 -> "b")(0),
    "(a)?(?(1)bc|d)" -> literals()(1),
    // The match may end before the rest.
    "a(?:b|(*ACCEPT))c" -> IRRequiredLiterals.empty
  )

  check("IRPattern#captureCount")(_.captureCount)(
    "(.)|(.)" -> 2,
    "(.)(.)" -> 2,
    "(.)" -> 1,
    "((.))" -> 2,
    "(?<x>.)" -> 1,
    "(?<x>(.))" -> 2,
    "(?:.)" -> 0,
    ".*" -> 0,
    "(?=.)" -> 0,
    "." -> 0
  )
