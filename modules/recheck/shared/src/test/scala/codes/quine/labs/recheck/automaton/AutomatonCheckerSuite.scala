package codes.quine.labs.recheck
package automaton

import scala.language.implicitConversions
import scala.util.Success
import scala.util.Try

import codes.quine.labs.recheck.automaton.Complexity.*
import codes.quine.labs.recheck.context.CancellationTokenSource
import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.diagnostics.Hotspot
import codes.quine.labs.recheck.diagnostics.Hotspot.*
import codes.quine.labs.recheck.exception.CancelException
import codes.quine.labs.recheck.exception.UnsupportedException
import codes.quine.labs.recheck.parameters.Parameters
import codes.quine.labs.resyntax.charset.CharSet
import codes.quine.labs.resyntax.charset.UnitMode
import codes.quine.labs.resyntax.dialect.Dialect

class AutomatonCheckerSuite extends munit.FunSuite:

  /** A default context. */
  given ctx: Context = Context()

  /** Runs a checker against the RegExp. */
  def check(
      source: String,
      flags: String,
      dialect: Dialect = Dialect.JavaScript(),
      isUpperBound: Boolean = false
  ): Try[Complexity[CharSet]] =
    for
      ir <- Try(ReDoS.parse(source, flags, dialect).ir)
      nfa =
        if isUpperBound then EpsNFABuilder.buildSimplified(ir, false, Int.MaxValue).orderedNFA
        else
          EpsNFABuilder
            .build(
              ir,
              Set.empty,
              maxBackReferenceStrings = Parameters.DefaultMaxBackReferenceStrings,
              maxNFASize = Int.MaxValue
            )
            .toOrderedNFA(false, maxDFASize = Int.MaxValue, maxNFASize = Int.MaxValue)
            .rename
      result <- Try(
        AutomatonChecker
          .check(nfa, isUpperBound, Int.MaxValue, Int.MaxValue)
          .nextOption()
          .getOrElse(Complexity.Constant)
      )
    yield result

  /** Returns the degree of the complexity, where an exponential one is the largest. */
  def degree(c: Complexity[?]): Int = c match
    case Constant          => 0
    case Linear            => 1
    case p: Polynomial[?]  => p.degree
    case _: Exponential[?] => Int.MaxValue

  test("AutomatonChecker.checkStateCount"):
    // The products pack three numbers of states into a `Long`.
    AutomatonChecker.checkStateCount(1 << AutomatonChecker.StateBits)
    interceptMessage[UnsupportedException]("NFAwLA has too many states"):
      AutomatonChecker.checkStateCount((1 << AutomatonChecker.StateBits) + 1)

  test("AutomatonChecker.check: constant"):
    assertEquals(check("^$", ""), Success(Constant))
    assertEquals(check("^foo$", ""), Success(Constant))
    assertEquals(check("^((fi|bu)z{2}){1,2}$", ""), Success(Constant))

  test("AutomatonChecker.check: linear"):
    assertEquals(check("a*", ""), Success(Linear))
    assertEquals(check("(a*)*", ""), Success(Linear))
    assertEquals(check("^([a:]|\\b)*$", ""), Success(Linear))
    assertEquals(check("^(\\w|\\W)*$", "i"), Success(Linear))
    assertEquals(check("^(a()*a)*$", ""), Success(Linear))
    assertEquals(check("^(a(\\b)*:)*$", ""), Success(Linear))
    assertEquals(check("^(?:(?=a)a)*$", ""), Success(Linear))
    assertEquals(check("^(?:(?!ab).)*$", ""), Success(Linear))
    assertEquals(check("^(?=.*a)(?=.*b).*$", ""), Success(Linear))
    assertEquals(check("^(?:a|b)*(?=c)", ""), Success(Linear))
    assertEquals(check("^(?:(?<=a)b|a)*$", ""), Success(Linear))
    assertEquals(check("^a*$(?<=a*)", ""), Success(Linear))
    assertEquals(check("^(?:(?<=^|\\s)\\w+\\s*)*$", ""), Success(Linear))
    // .NET's `\Z` holds only before the final `\n`, so the look-behind is explored once though `\n` repeats.
    assertEquals(check("\\A(?:[a\\n]|\\Z(?<=[a\\n]*))*x", "", Dialect.DotNet()), Success(Linear))
    assertEquals(check("^(?>(?:a|a)*)b", "", Dialect.PCRE()), Success(Linear))
    assertEquals(check("^(?>a*)a*b", "", Dialect.PCRE()), Success(Linear))
    // A back-reference just after a look-ahead of its capture is an atomic group.
    assertEquals(check("^(?=(a*))\\1a*b", ""), Success(Linear))
    // The capture is marked for the back-reference, which is not built.
    assertEquals(check("^(a)(?:\\1){0}b*$", ""), Success(Linear))

  test("AutomatonChecker.check: polynomial"):
    val a = CharSet.single('a')
    val b = CharSet.single('b')
    val at = CharSet.single('@')
    val other1 = a.complement(UnitMode.UTF16)
    val word =
      CharSet.union(Seq(CharSet.range('0', '9'), CharSet.range('A', 'Z'), CharSet.single('_'), CharSet.range('a', 'z')))
    val other2 = word.union(at).complement(UnitMode.UTF16)
    // The loops are hot, `a` between them is warm, and `a` after them up to the failure is cold.
    assertEquals(
      check("^.*a.*a$", "s"),
      Success(
        Polynomial(
          2,
          Witness(Seq((Seq.empty, Seq(a))), Seq(other1)),
          Hotspot(Seq(Spot(1, 2, Hot), Spot(3, 4, Warm), Spot(4, 5, Hot), Spot(6, 7, Cold)))
        )
      )
    )
    assertEquals(
      check("^(.a)*a(.a)*a$", "s"),
      Success(
        Polynomial(
          2,
          Witness(Seq((Seq.empty, Seq(a, a))), Seq(a, a, a)),
          Hotspot(Seq(Spot(2, 4, Hot), Spot(6, 7, Warm), Spot(8, 10, Hot), Spot(12, 13, Cold)))
        )
      )
    )
    assertEquals(
      check("^.*a.*a.*a$", "s"),
      Success(
        Polynomial(
          3,
          Witness(Seq((Seq.empty, Seq(a)), (Seq.empty, Seq(a))), Seq(other1)),
          Hotspot:
            Seq(
              Spot(1, 2, Hot),
              Spot(3, 4, Warm),
              Spot(4, 5, Hot),
              Spot(6, 7, Warm),
              Spot(7, 8, Hot),
              Spot(9, 10, Cold)
            )
        )
      )
    )
    assertEquals(
      check("^(.+?)aa\\b[^@]*@", "s"),
      Success(
        Polynomial(
          2,
          Witness(Seq((Seq(word.diff(a)), Seq(a, a, other2, word.diff(a)))), Seq.empty),
          Hotspot(Seq(Spot(2, 3, Hot), Spot(6, 8, Warm), Spot(10, 14, Hot)))
        )
      )
    )
    assertEquals(
      check("^a+(?!a*b)", ""),
      Success(
        Polynomial(
          2,
          Witness(Seq((Seq(a), Seq(a))), Seq(b)),
          Hotspot(Seq(Spot(1, 2, Hot), Spot(6, 7, Hot), Spot(8, 9, Cold)))
        )
      )
    )
    assertEquals(
      check("^a*(?<=a)a*$", ""),
      Success(
        Polynomial(2, Witness(Seq((Seq(a), Seq(a))), Seq(other1)), Hotspot(Seq(Spot(1, 2, Hot), Spot(9, 10, Hot))))
      )
    )
    assertEquals(
      check("^(?:a(?<=^a*))*$", ""),
      Success(
        Polynomial(
          2,
          Witness(Seq((Seq(a), Seq(a)), (Seq.empty, Seq(a))), Seq(other1)),
          Hotspot(Seq(Spot(4, 5, Hot), Spot(10, 11, Hot)))
        )
      )
    )
    assertEquals(
      check("c?a+(?<=ba*)$", ""),
      Success(
        Polynomial(
          3,
          Witness(Seq((Seq.empty, Seq(a)), (Seq.empty, Seq(a)), (Seq.empty, Seq(a))), Seq(a)),
          Hotspot(Seq(Spot(2, 3, Hot), Spot(9, 10, Hot)))
        )
      )
    )
    // The chain ends before `bc` of the inner expression, which the witness reads to the accepting state.
    val notABCOrLine =
      CharSet
        .union(Seq(CharSet.range('a', 'c'), CharSet.single('\n'), CharSet.single('\r'), CharSet.range(0x2028, 0x2029)))
        .complement(UnitMode.UTF16)
    assertEquals(
      check("^.*$(?<=^a*a*bc)", ""),
      Success(
        Polynomial(
          2,
          Witness(Seq((Seq(notABCOrLine), Seq(a)), (Seq.empty, Seq(a))), Seq(b, CharSet.single('c'))),
          Hotspot(Seq(Spot(1, 2, Hot), Spot(9, 10, Hot), Spot(11, 12, Hot), Spot(13, 15, Cold)))
        )
      )
    )
    // The search tries the atomic `a*` from each start, which backtracking does not enter again.
    assertEquals(
      check("(?>a*)a*b", "", Dialect.PCRE()),
      Success(
        Polynomial(
          2,
          Witness(Seq((Seq.empty, Seq(a))), Seq(CharSet.range(0x00, 0xff).diff(CharSet.of('a', 'b')), b)),
          Hotspot(Seq(Spot(3, 4, Hot), Spot(8, 9, Cold)))
        )
      )
    )
    assertEquals(
      check("^a*(?=a*$)", ""),
      Success(
        Polynomial(2, Witness(Seq((Seq(a), Seq(a))), Seq(other1)), Hotspot(Seq(Spot(1, 2, Hot), Spot(6, 7, Hot))))
      )
    )

  test("AutomatonChecker.check: temperatures"):
    def hotspot(source: String, isUpperBound: Boolean = false): Hotspot =
      check(source, "", isUpperBound = isUpperBound).get match
        case vulnerable: Vulnerable[CharSet] => vulnerable.hotspot
        case _: Safe                         => Hotspot.empty

    // The part before the loops, which the witness goes through once, is cold.
    assertEquals(hotspot("^x(?:a|a)*y$"), Hotspot(Seq(Spot(1, 2, Cold), Spot(5, 6, Hot), Spot(7, 8, Hot))))
    // `{{` is between the loop of the search and the one of the pattern, and the first `}` is after them.
    assertEquals(hotspot("{{([\\s\\S]+?)}}"), Hotspot(Seq(Spot(0, 2, Warm), Spot(3, 9, Hot), Spot(12, 13, Cold))))
    // `a` between the loops is warm, and the last `a` up to the failure is cold, with an upper bound too.
    val spots = Seq(Spot(1, 2, Cold), Spot(2, 5, Hot), Spot(6, 7, Warm), Spot(7, 10, Hot), Spot(11, 12, Cold))
    assertEquals(hotspot("^x[^]*a[^]*a$"), Hotspot(spots))
    assertEquals(hotspot("^x[^]*a[^]*a$", isUpperBound = true), Hotspot(spots))

  test("AutomatonChecker.check: cancel on building the hotspot"):
    val source = new CancellationTokenSource
    val logger: Context.Logger = message => if message == "automaton: build the hotspot" then source.cancel()
    given ctx: Context = Context(token = Some(source.token), logger = Some(logger))
    val nfa = EpsNFABuilder
      .build(
        ReDoS.parse("^(?:a|a)*$", "", Dialect.JavaScript()).ir,
        Set.empty,
        maxBackReferenceStrings = Parameters.DefaultMaxBackReferenceStrings,
        maxNFASize = Int.MaxValue
      )
      .toOrderedNFA(false, maxDFASize = Int.MaxValue, maxNFASize = Int.MaxValue)
    intercept[CancelException](AutomatonChecker.check(nfa, false, Int.MaxValue, Int.MaxValue).nextOption())

  test("AutomatonChecker.check: complexities of look-behinds"):
    // The complexities of the inner expressions of the look-behinds merge into the others, from the worst.
    def degrees(source: String): Seq[Int] =
      val ir = ReDoS.parse(source, "", Dialect.JavaScript()).ir
      val nfa = EpsNFABuilder
        .build(
          ir,
          Set.empty,
          maxBackReferenceStrings = Parameters.DefaultMaxBackReferenceStrings,
          maxNFASize = Int.MaxValue
        )
        .toOrderedNFA(false, maxDFASize = Int.MaxValue, maxNFASize = Int.MaxValue)
        .rename
      AutomatonChecker.check(nfa, false, Int.MaxValue, Int.MaxValue).map(degree).toSeq

    assertEquals(degrees("^(?:b|b)*a+(?<=a*)$"), Seq(Int.MaxValue, Int.MaxValue, 2, 1, 0))
    assertEquals(degrees("c?a+(?<=ba*)$"), Seq(3, 3) ++ Seq.fill(9)(2) ++ Seq(1, 0))
    assertEquals(degrees("^a*$(?<=a*)"), Seq(1, 0))
    // An inner expression without a cycle costs at most a constant on each attempt, so it adds no complexity, unlike
    // `a*` above.
    assertEquals(degrees("^(?:b|b)*a+(?<=ba)$"), Seq(Int.MaxValue, 1, 0))

  test("AutomatonChecker.find"):
    // It finds what `check` gives, with the locations that are hot in it.
    for source <- Seq("^(?:a|a)*$", "^x[^]*a[^]*a$", "c?a+(?<=ba*)$", "^a*$") do
      val ir = ReDoS.parse(source, "", Dialect.JavaScript()).ir
      val nfa = EpsNFABuilder
        .build(
          ir,
          Set.empty,
          maxBackReferenceStrings = Parameters.DefaultMaxBackReferenceStrings,
          maxNFASize = Int.MaxValue
        )
        .toOrderedNFA(false, maxDFASize = Int.MaxValue, maxNFASize = Int.MaxValue)
        .rename
      val found = AutomatonChecker.find(nfa, false, Int.MaxValue, Int.MaxValue).toSeq
      val checked = AutomatonChecker.check(nfa, false, Int.MaxValue, Int.MaxValue).toSeq
      assertEquals(found.map(_.toComplexity).distinct, checked, source)
      for finding <- found do
        finding.toComplexity match
          case vul: Vulnerable[?] =>
            val hot = Hotspot(finding.hot.map(loc => Spot(loc.start, loc.end, Hot))).spots
            assertEquals(finding.complexity, vul.toAttackComplexity, source)
            assert(hot.nonEmpty, source)
            assert(
              hot.forall(spot => vul.hotspot.spots.exists(s => s.start <= spot.start && spot.end <= s.end)),
              source
            )
          case safe: Safe => assertEquals(finding.complexity, safe.toAttackComplexity, source)

  test("AutomatonChecker.check: exponential"):
    val a = CharSet.single('a')
    val b = CharSet.single('b')
    val other1 = CharSet.single('a').complement(UnitMode.UTF16)
    val other2 = CharSet.union(Seq(a, b)).complement(UnitMode.UTF16)
    assertEquals(
      check("^(a|a)*$", ""),
      Success(
        Exponential(Witness(Seq((Seq.empty, Seq(a))), Seq(other1)), Hotspot(Seq(Spot(2, 3, Hot), Spot(4, 5, Hot))))
      )
    )
    // The pump ends before `bc` of the inner expression, which the witness reads to the accepting state.
    val c = CharSet.single('c')
    val d = CharSet.single('d')
    assertEquals(
      check("^.*(?<=^(?:a|a)*bc)d", ""),
      Success(
        Exponential(
          Witness(Seq((Seq(d, a), Seq(a))), Seq(b, c, d)),
          Hotspot(Seq(Spot(1, 2, Hot), Spot(11, 12, Hot), Spot(13, 14, Hot), Spot(16, 18, Cold)))
        )
      )
    )
    assertEquals(
      check("^((a)*)*$", ""),
      Success(Exponential(Witness(Seq((Seq(a), Seq(a))), Seq(other1)), Hotspot(Seq(Spot(3, 4, Hot)))))
    )
    assertEquals(
      check("^(a|b|ab)*$", ""),
      Success(
        Exponential(
          Witness(Seq((Seq(a), Seq(b, a, b, a))), Seq(other2)),
          Hotspot(Seq(Spot(2, 3, Hot), Spot(4, 5, Hot), Spot(6, 8, Hot)))
        )
      )
    )
    assertEquals(
      check("^(aa|b|aab)*$", ""),
      Success(
        Exponential(
          Witness(Seq((Seq(a), Seq(a, a, a, b, a))), Seq(other2)),
          Hotspot(Seq(Spot(2, 4, Hot), Spot(5, 6, Hot), Spot(7, 10, Hot)))
        )
      )
    )
    assertEquals(
      check("^(?=(?:a|a)*$)", ""),
      Success(
        Exponential(Witness(Seq((Seq(a), Seq(a))), Seq(other1)), Hotspot(Seq(Spot(7, 8, Hot), Spot(9, 10, Hot))))
      )
    )
    assertEquals(
      check("^(?:a|(?<=a)a)*$", ""),
      Success(
        Exponential(Witness(Seq((Seq(a), Seq(a))), Seq(other1)), Hotspot(Seq(Spot(4, 5, Hot), Spot(12, 13, Hot))))
      )
    )
    assertEquals(
      check("^(?!(?:a|a)*b)", ""),
      Success(Exponential(Witness(Seq((Seq(a), Seq(a))), Seq.empty), Hotspot(Seq(Spot(7, 8, Hot), Spot(9, 10, Hot)))))
    )
    assertEquals(
      check("^(?:(?>a)|a)*b", "", Dialect.PCRE()),
      Success(
        Exponential(Witness(Seq((Seq.empty, Seq(a))), Seq.empty), Hotspot(Seq(Spot(7, 8, Hot), Spot(10, 11, Hot))))
      )
    )
    // The group backtracks within itself until its first success, though not after it.
    assertEquals(
      check("^(?>(?:a|a)*b)", "", Dialect.PCRE()),
      Success(
        Exponential(Witness(Seq((Seq.empty, Seq(a))), Seq.empty), Hotspot(Seq(Spot(7, 8, Hot), Spot(9, 10, Hot))))
      )
    )

  test("AutomatonChecker.check: longest match"):
    // python-regex's `p` explores every path at a start position, even after a match, and the search retries at the
    // next position only if the pattern does not match there.
    val pr = Dialect.PythonRegex()
    def degrees(source: String): (Int, Int) =
      (degree(check(source, "", pr).get), degree(check(source, "p", pr).get))

    assertEquals(degrees("a*"), (1, 1))
    assertEquals(degrees("a*b"), (2, 2))
    assertEquals(degrees("a*a*"), (1, 2))
    assertEquals(degrees("(a|a)*"), (1, Int.MaxValue))
    assertEquals(degrees("^(a|a)*$"), (Int.MaxValue, Int.MaxValue))
    assertEquals(degrees("(a)(?:\\1|a)*"), (1, Int.MaxValue))
    assertEquals(degrees("(?:a|(?<=a)a)*"), (1, Int.MaxValue))
    // A look-ahead and an atomic group still stop at their first success.
    assertEquals(degrees("(?=(a|a)*)"), (1, 1))
    assertEquals(degrees("(?:a(?=b)|a)*"), (1, 1))
    assertEquals(degrees("(?:a(?=a)|a)*"), (1, Int.MaxValue))
    assertEquals(degrees("(?>(a|a)*)"), (1, 1))
    assertEquals(degrees("(?>a|a)*"), (1, 1))
    // The upper bound explores every path, so it bounds them from above.
    for source <- Seq("a*a*", "(a|a)*", "(a)(?:\\1|a)*", "(?:a|(?<=a)a)*", "(?:a(?=a)|a)*") do
      assert(degree(check(source, "p", pr, true).get) >= degree(check(source, "p", pr).get), source)
    // The pattern succeeds where it ends, whatever follows, so the search does not retry after a match of a prefix.
    // The match explores every path anyway, so the witness needs no suffix.
    val a = CharSet.single('a')
    assertEquals(
      check("(a|a)*", "p", pr),
      Success(
        Exponential(Witness(Seq((Seq(a), Seq(a))), Seq.empty), Hotspot(Seq(Spot(1, 2, Hot), Spot(3, 4, Hot))))
      )
    )
    assertEquals(
      check("a*a*", "p", pr),
      Success(
        Polynomial(2, Witness(Seq((Seq(a), Seq(a))), Seq.empty), Hotspot(Seq(Spot(0, 1, Hot), Spot(2, 3, Hot))))
      )
    )
    assertEquals(degrees("a*b?"), (1, 1))
    assertEquals(degrees("(?:a|b)*c?"), (1, 1))

  test("AutomatonChecker.check: repeated search"):
    /** Returns the degrees of a search, a match loop, and a contiguous match loop. */
    def degrees(source: String): (Int, Int, Int) =
      import Dialect.Java.Usage.*
      def degreeOf(usage: Dialect.Java.Usage): Int =
        val exact = degree(check(source, "", Dialect.Java(usage)).get)
        // The upper bound tries every position once, which bounds the loop from above.
        assert(degree(check(source, "", Dialect.Java(usage), true).get) >= exact, s"$source in $usage")
        exact

      (degreeOf(Match), degreeOf(MatchLoop), degreeOf(ContiguousMatchLoop))

    assertEquals(degrees("a+"), (1, 1, 1))
    // The search succeeds with `a` soon, but each of the next ones tries `a*b` again.
    assertEquals(degrees("a*b|a"), (1, 2, 2))
    assertEquals(degrees("a*a*b|a"), (2, 3, 3))
    assertEquals(degrees("(?=a*b)|a"), (1, 2, 2))
    // The search tries the next positions after a failure, but a contiguous match does not.
    assertEquals(degrees("a*b"), (2, 2, 1))
    assertEquals(degrees("[^;=]*=[^;]*;"), (2, 2, 1))
    // The loop does not backtrack into the last matches.
    assertEquals(degrees("(?:a|a)*b?"), (1, 1, 1))
    assertEquals(degrees("(?:a|a)*b|a"), (Int.MaxValue, Int.MaxValue, Int.MaxValue))
    // `\A` fails in the next searches, and `\G` matches at each of their begins.
    assertEquals(degrees("\\Aa*b|\\Aa"), (1, 1, 1))
    assertEquals(degrees("\\Ga*b"), (1, 1, 1))
    assertEquals(degrees("\\Ga*b|a"), (1, 2, 2))
    // The empty match ends a contiguous match loop.
    assertEquals(degrees("a*b|"), (1, 2, 1))

  test("AutomatonChecker.check: repeated search after an empty match"):
    import Dialect.*
    // Each dialect goes on after an empty match, where `a*b` is tried again.
    val matchLoops = Seq(
      JavaScript(JavaScript.Usage.MatchLoop) -> "",
      Java(Java.Usage.MatchLoop) -> "",
      DotNet(DotNet.Usage.MatchLoop) -> "",
      PCRE(PCRE.Usage.MatchLoop) -> "",
      Python(usage = Python.Usage.MatchLoop) -> "",
      Perl(usage = Perl.Usage.MatchLoop) -> ""
    )
    for (dialect, flags) <- matchLoops do
      assertEquals(degree(check("a*b|", flags, dialect).get), 2, s"$dialect")
      assertEquals(degree(check("|a*b", flags, dialect).get), if retries(dialect) then 2 else 1, s"$dialect")
      assertEquals(degree(check("a*?", flags, dialect).get), 1, s"$dialect")
      assertEquals(degree(check("(a)|b", flags, dialect).get), 1, s"$dialect")

    // `\K` empties the match, after which PCRE tries to match at the same position again.
    val pcre = PCRE(PCRE.Usage.MatchLoop)
    assertEquals(degree(check("a\\K|b", "", pcre).get), 1)
    assertEquals(degree(check("(?>a\\K|b)a*c|a", "", pcre).get), 2)
    // The copy of the pattern rejecting an empty match has `\G` and `\K` too.
    assertEquals(degree(check("(*NOTEMPTY)\\Ga*b|\\Ga\\K|a", "", pcre).get), 2)
    // Ruby moves `\G` to the next character after an empty match, and Java does not.
    assertEquals(degree(check("\\G(?:a*b|)", "", Ruby(usage = Ruby.Usage.MatchLoop)).get), 2)
    assertEquals(degree(check("\\G(?:a*b|)", "", Java(Java.Usage.MatchLoop)).get), 1)

  /** Checks whether the dialect searches for a match that is not empty from the position of an empty match. */
  def retries(dialect: Dialect): Boolean = dialect match
    case _: Dialect.PCRE | _: Dialect.Python | _: Dialect.Perl => true
    case _                                                     => false

  test("AutomatonChecker.check: upper bound"):
    // The upper bound explores every path, even after the first success of a look-ahead or an atomic group.
    assert(clue(check("^(?=(?:a|a)*)c", "", isUpperBound = true)).get.isInstanceOf[Exponential[?]])
    assert(clue(check("^(?>(?:a|a)*)b", "", Dialect.PCRE(), isUpperBound = true)).get.isInstanceOf[Exponential[?]])
    assertEquals(check("^(?:(?<=a)b|a)*$", "", isUpperBound = true), Success(Linear))
    // A back-reference is a choice of the group's body and the empty string.
    assertEquals(check("^([a-z]+)=\\1$", "", isUpperBound = true), Success(Linear))
    assert(clue(check("^(a+)\\1*$", "", isUpperBound = true)).get.isInstanceOf[Exponential[?]])
    // It bounds the exact complexity from above.
    for (source, dialect) <- Seq(
        ("^(?:(?=a)a)*$", Dialect.JavaScript()),
        ("^a+(?!a*b)", Dialect.JavaScript()),
        ("^(?=(?:a|a)*$)", Dialect.JavaScript()),
        ("^(?:a|(?<=a)a)*$", Dialect.JavaScript()),
        ("c?a+(?<=ba*)$", Dialect.JavaScript()),
        ("^(?:a(?<=^a*))*$", Dialect.JavaScript()),
        ("^a*$(?<=a*)", Dialect.JavaScript()),
        ("a*$(?<=ba*)", Dialect.JavaScript()),
        ("(?>a*)a*b", Dialect.PCRE()),
        ("^(?:(?>a)|a)*b", Dialect.PCRE()),
        ("^(?(?=a)a*|b*)a*$", Dialect.PCRE()),
        ("^(a)?(?(1)a*|b*)a*$", Dialect.PCRE())
      )
    do assert(degree(check(source, "", dialect, true).get) >= degree(check(source, "", dialect).get), source)
