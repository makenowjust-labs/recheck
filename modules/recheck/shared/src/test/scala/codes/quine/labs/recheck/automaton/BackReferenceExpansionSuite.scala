package codes.quine.labs.recheck
package automaton

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.resyntax.charset.CharSet
import codes.quine.labs.resyntax.dialect.Dialect

class BackReferenceExpansionSuite extends munit.FunSuite:

  given ctx: Context = Context()

  test("BackReferenceExpansion.groups"):
    def groups(source: String, flags: String = "", dialect: Dialect = Dialect.JavaScript()): Option[Set[Int]] =
      BackReferenceExpansion.groups(ReDoS.parse(source, flags, dialect).ir, 100)

    assertEquals(groups("^(a|b)\\1$"), Some(Set(1)))
    assertEquals(groups("^([\\q{ab}c])\\1$", "v"), Some(Set(1)))
    assertEquals(groups("^((a)b)\\1\\2$"), Some(Set(1, 2)))
    assertEquals(groups("^(a{2}b{0,2})\\1$"), Some(Set(1)))
    // An unset group is counted too, so the groups match 100 strings and 101 ones.
    assertEquals(groups("^(a{0,98})\\1$"), Some(Set(1)))
    assertEquals(groups("^(a{0,99})\\1$"), None)
    assertEquals(groups("^([abc]{2,4}){0}\\1$"), None)
    assertEquals(groups("^([ab]{2,5})\\1$"), Some(Set(1)))
    assertEquals(groups("^([ab]{2,6})\\1$"), None)
    assertEquals(groups("^([]{0,2147483647})\\1$"), Some(Set(1)))
    assertEquals(groups("^(a{0,2147483647})\\1$"), None)
    assertEquals(groups("^([ab]{0,2147483647})\\1$"), None)
    // The groups match too many strings, have a construct that the expansion does not handle, or an atomic group holds
    // them.
    assertEquals(groups("^([a-z]{2})\\1$"), None)
    assertEquals(groups("^(a+)\\1$"), None)
    assertEquals(groups("^(a(?=b))\\1$"), None)
    assertEquals(groups("^(a)(?(?<=a)b|c)\\1$", "", Dialect.PCRE()), None)
    assertEquals(groups("^(?>(a))\\1$", "", Dialect.PCRE()), None)
    assertEquals(groups("^(?|(a)|(?>([bc])))\\1$", "", Dialect.PCRE()), None)
    assertEquals(groups("^(?|(a)|([bc]))\\1$", "", Dialect.PCRE()), Some(Set(1)))
    // python-regex's iteration changing the group is not empty, if the repetition is bounded or has a back-reference.
    assertEquals(groups("^(?:(a|)\\1)*$", "", Dialect.PythonRegex()), None)
    assertEquals(groups("^(?:(a|)){0,2}\\1$", "", Dialect.PythonRegex()), None)
    assertEquals(groups("^(?:(a|))*\\1$", "", Dialect.PythonRegex()), Some(Set(1)))
    assertEquals(groups("^(?:(a|)\\1)+$", "", Dialect.PCRE()), Some(Set(1)))
    assertEquals(groups("^(a|)\\1(?:b|)*$", "", Dialect.PythonRegex()), Some(Set(1)))
    // Whether Ruby's iteration is empty depends on the group too, unless it is the only one.
    assertEquals(groups("^(?:(?:\\1b)?())*$", "", Dialect.Ruby()), None)
    assertEquals(groups("^(?:(a)|)?\\1$", "", Dialect.Ruby()), Some(Set(1)))
    // Java holds the capture after an iteration, unless nothing is tried after it.
    for source <- Seq("^(?:(a)b)*ab\\1$", "^(?:(a)b)+ab\\1$", "^(?:\\1b|(?:(a)b)*c)*$", "(?:(a)b){2}\\1") do
      assertEquals(groups(source, "", Dialect.Java()), None)
      assertEquals(groups(source, "", Dialect.PCRE()), Some(Set(1)))
    for source <- Seq("^(a)*\\1$", "^(?:(a)b)?ab\\1$", "^(?:(a)b){2}\\1$", "^(?:(a)(?:b|c))*\\1$", "^(b)(?:(a)b)*\\1$")
    do assertEquals(groups(source, "", Dialect.Java()), Some(Set(1)))

  test("BackReferenceExpansion.testedGroups"):
    def testedGroups(source: String, dialect: Dialect = Dialect.PCRE()): Option[Set[Int]] =
      BackReferenceExpansion.testedGroups(ReDoS.parse(source, "", dialect).ir)

    assertEquals(testedGroups("^(a)(b)\\1$"), Some(Set.empty))
    assertEquals(testedGroups("^(a+)?(b)?(?(1)c|d)$"), Some(Set(1)))
    assertEquals(testedGroups("^(a)?(?(1)(b)?|c)(?(2)d|e)$"), Some(Set(1, 2)))
    assertEquals(testedGroups("^(a)?(?=(?(1)b|c))(?>(?(1)b|c))(?<=(b))$"), Some(Set(1)))
    // A look-around or an atomic group holds the tested group, or a look-behind holds the conditional.
    assertEquals(testedGroups("^(?=(a)?)(?(1)b|c)$"), None)
    assertEquals(testedGroups("^(?>(a)?)(?(1)b|c)$"), None)
    assertEquals(testedGroups("^(?(?=(a))b|c)(?(1)b|c)$"), None)
    assertEquals(testedGroups("^(?|(a)|(?>(b)))(?(1)b|c)$"), None)
    assertEquals(testedGroups("^(a)?(?<=(?(1)a|b))$"), None)
    assertEquals(testedGroups("^(a)?(?(?<=(?(1)a|b))c|d)$"), None)
    assertEquals(testedGroups("^(a)?(?<*(?(1)a|b))$"), None)
    // Perl does not restore the captures on backtracking.
    assertEquals(testedGroups("^(a)?(?(1)b|c)$", Dialect.Perl()), None)
    // A test in the tested group or before it, and an empty iteration with the group are approximate in Ruby.
    val approximates = Seq(
      "^(?:(a(?(1)b|c))x)+$",
      "^(a(?=(?(1)b|c)).)+$",
      "^(?:|(?(1)a|x))(a|b)c$",
      "^(?:(?(1)a|b(a))c)+$",
      "^(?:(?(1)a)())*b$",
      "^(?:(a)|)*(?(1)b|c)$"
    )
    for source <- approximates do
      assertEquals(testedGroups(source, Dialect.Ruby()), None)
      assertEquals(testedGroups(source, Dialect.Python()), Some(Set(1)))
    assertEquals(testedGroups("^(a)?(b(?(1)b|c))+$", Dialect.Ruby()), Some(Set(1)))
    assertEquals(testedGroups("^(?:(a)|)?(?(1)b|c)$", Dialect.Ruby()), Some(Set(1)))
    // A test in the tested group out of repetitions is approximate in Python.
    assertEquals(testedGroups("^((a|(?(1)ab|c)))$", Dialect.Python()), None)
    assertEquals(testedGroups("^(?:((a|(?(1)ab|c))))?$", Dialect.Python()), Some(Set(1)))
    assertEquals(testedGroups("^((a|(?(1)ab|c)))$", Dialect.PCRE()), Some(Set(1)))

  test("BackReferenceExpansion.expiringGroups"):
    def expiringGroups(source: String, dialect: Dialect): Set[Int] =
      BackReferenceExpansion.expiringGroups(ReDoS.parse(source, "", dialect).ir)

    // Only a conditional in the group that it tests sees the group expired in Python.
    assertEquals(expiringGroups("^(?:(a(?(1)b|c))(b(?(1)b|c)))+$", Dialect.Python()), Set(1))
    assertEquals(expiringGroups("^(?:(a(?(1)b|c))(b(?(1)b|c)))+$", Dialect.PCRE()), Set.empty[Int])

  test("BackReferenceExpansion.refinements"):
    val ir = ReDoS.parse("^([\\q{ab}c])\\1$", "v", Dialect.JavaScript()).ir
    val sets = BackReferenceExpansion.refinements(ir, Set(1))
    assertEquals(sets.toSet, Set(CharSet.single('a'), CharSet.single('b'), CharSet.single('c')))
