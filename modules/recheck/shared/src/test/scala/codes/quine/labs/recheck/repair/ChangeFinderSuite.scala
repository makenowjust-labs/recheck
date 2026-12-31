package codes.quine.labs.recheck
package repair

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.resyntax.ast.SourceLocation
import codes.quine.labs.resyntax.dialect.Dialect
import codes.quine.labs.resyntax.printer.Printer

class ChangeFinderSuite extends munit.FunSuite:

  given ctx: Context = Context()

  /** Returns the changes of the candidate around any atom of the source that makes the edited source. */
  def find(source: String, edited: String, dialect: Dialect = Dialect.JavaScript()): Seq[(Int, Int, String)] =
    val pattern = Repair.Pattern.parse(source, "", dialect)
    val candidates = pattern.candidates(Set(SourceLocation(0, source.length)), Set.empty)
    val sources = candidates.map(candidate => Printer.print(candidate.node))
    assert(clue(sources).contains(clue(edited)))
    val edit = ChangeFinder.find(pattern.parsed.root.green, candidates(sources.indexOf(edited)).node)
    edit.changes.map(change => (change.start, change.end, change.text))

  test("ChangeFinder.find: a removed alternative"):
    assertEquals(find("^(a|a)*$", "^(a)*$"), Seq((3, 5, "")))

  test("ChangeFinder.find: a removed group"):
    assertEquals(find("^(?:a+)+$", "^a+$"), Seq((1, 4, ""), (6, 8, "")))

  test("ChangeFinder.find: a possessive quantifier"):
    assertEquals(find("a*b", "a*+b", Dialect.Java()), Seq((2, 2, "+")))

  test("ChangeFinder.find: another quantifier of the same strategy"):
    assertEquals(find("a*?b", "a??b"), Seq((1, 2, "?")))

  test("ChangeFinder.find: copies in a look-around"):
    // `bar` in the look-ahead is a copy, and the one after the repetition stays.
    assertEquals(find("foo.*bar", "foo(?:(?!bar).)*bar"), Seq((3, 3, "(?:(?!bar)"), (4, 4, ")")))
