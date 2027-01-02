package codes.quine.labs.recheck
package repair

import scala.collection.mutable

import codes.quine.labs.recheck.context.Context
import codes.quine.labs.recheck.parameters.Parameters
import codes.quine.labs.recheck.repair.ExampleSet.Extraction
import codes.quine.labs.recheck.repair.ExampleSet.Extractor
import codes.quine.labs.resyntax.charset.UString
import codes.quine.labs.resyntax.dialect.Dialect
import codes.quine.labs.resyntax.ir.IRPattern

class ExampleSetSuite extends munit.FunSuite:

  given ctx: Context = Context()

  def parse(source: String, dialect: Dialect = Dialect.Java()): IRPattern = ReDoS.parse(source, "", dialect).ir

  def input(string: String): UString = UString.from(string.map(_.toInt))

  def examplesOf(ir: IRPattern, repeated: Option[IRPattern] = None): Seq[ExampleSet.Example] =
    ExampleSet.of(
      ir,
      repeated,
      maxBackReferenceStrings = Parameters.DefaultMaxBackReferenceStrings,
      maxDFASize = 25000,
      maxNFASize = 35000
    )

  /** Tests whether the repaired pattern keeps the examples of the original one, with every capture by default. */
  def areKept(original: String, repaired: String, captures: Option[Seq[Int]] = None): Boolean =
    val ir = parse(original)
    val kept = captures.getOrElse(0 to ir.captureCount)
    def repeated(source: String): Option[IRPattern] = Some(parse(source, Dialect.Java().withMatchLoop))
    val examples = ExampleSet(kept, examplesOf(ir, repeated(original)))
    val extractor = Extractor(parse(repaired), repeated(repaired))
    examples.areKept(extractor, kept) && examples.areKeptAfterMatch(extractor, kept)

  test("ExampleSet#areKept: a repair changing ordinary inputs"):
    // A part of a version has two digits or more (e.g. `10.6.8`).
    assert(!areKept("^(\\d+).(\\d+).(\\d+)$", "^(\\d).(\\d++).(\\d++)$"))
    // A repetition iterates more than once, by different alternatives (e.g. `<![CDATA[a]b]]>`).
    assert(!areKept("^\\[([^\\]]+|\\][^\\]]|\\]\\][^>])*\\]\\]>$", "^\\[([^\\]]+|\\][^\\]]|\\]\\][^>])?\\]\\]>$"))
    assert(!areKept("^\\{(?:[^}]|\\{[^}]*\\})*\\}$", "^\\{(?:[^}]|\\{[^}]\\})*\\}$"))
    assert(!areKept("^(?:\"[^\"]*\"|\\S+)$", "^(?:\"[^\"]\"|\\S++)$"))
    // The repetition before `.+` does not read all of it (e.g. `rv:11.0) like Gecko`).
    assert(!areKept("^rv:([\\w.]+).+like$", "^rv:([\\w.]+).like$"))
    assert(!areKept("^rv:([\\w.]+).+like$", "^rv:([\\w.]+).(?:(?!like).)?like$"))
    // A name has spaces (e.g. `; Galaxy Nexus Build`), and a title has the first character of the delimiter.
    assert(!areKept("^; *([^;]+) Build$", "^; *([^;][^ ;]*) Build$"))
    assert(!areKept("^.+? (-|\\*) .*$", "^.[^ ]* (-|\\*) .*$"))
    // The repetition reads one of the characters after it (e.g. `<!Entity x 'y'>`).
    assert(!areKept("^<!Entity \\w+ [\"'][^\"]+[\"']>$", "^<!Entity \\w+ [\"'][^\"]++[\"']>$"))
    assert(!areKept("^<!Entity \\w+ (?:\"|')[^\"]+(?:\"|')>$", "^<!Entity \\w+ (?:\"|')[^\"]++(?:\"|')>$"))
    // The repetition reads the usual characters after it (e.g. `https://www.example.com/`).
    assert(!areKept("^https://[0-9a-z.]+.[0-9a-z.]+.[a-z]+/$", "^https://[0-9a-z.]++.[0-9a-z.]++.[a-z]+/$"))
    // The delimiter is in the content after it (e.g. `a/b/c`).
    assert(!areKept("^([^;]+)\\s*/\\s*([^;]+)$", "^([^;/]+)\\s*/\\s*([^;]+)$"))
    // The optional items are absent.
    assert(!areKept("^([/ab]+)(\\s*?[ab]+){1,2}$", "^([/ab]++)(\\s*?[ab]++){1,2}$"))
    assert(!areKept("^([^\\s/?.#]+\\.?)+(/\\S*)?[^\\s.,]$", "^([^\\s/?.#]++\\.?)+(/\\S*)?[^\\s.,]$"))
    // A character that is not of a word is before the word boundary.
    assert(!areKept("^MSIE.*\\bXbox$", "^MSIE.\\bXbox$"))
    assert(!areKept("CriOS(?=.*\\bMobile\\b)", "CriOS(?=.\\bMobile\\b)"))
    assert(!areKept("(?=.*\\bAndroid\\b)(?=.*\\bKFOT\\b)", "(?=.\\bAndroid\\b)(?=.*\\bKFOT\\b)"))
    // A label has words (e.g. `[http://a b c]`).
    assert(!areKept("\\[http[^\\s\\]]+(?:\\s+[^\\]]*[^\\s])?\\]", "\\[http[^\\s\\]]+(?:\\s\\s*[^\\s])?\\]"))
    // A title has three words or more (e.g. `{a b c}`).
    assert(!areKept("^\\{\\s*([^;]+?)\\s*\\}$", "^\\{\\s*([^\\s;]+(?:\\s+[^\\s;]+)?)\\s*\\}$"))
    // A repetition has no maximum.
    assert(!areKept("^.*$", "^.{0,5}$"))
    // The repaired pattern matches more.
    assert(!areKept("^[a-z]+;$", "^[a-z]*;$"))
    assert(!areKept("^a{2,3}$", "^a{2,}$"))

  test("ExampleSet#areKept: a repair changing unusual inputs"):
    // A digit is in the place of the delimiter (e.g. `111`).
    assert(areKept("^(\\d+).(\\d+)$", "^(\\d++).(\\d+)$"))
    // The content is only spaces.
    assert(areKept("^; *(.+?) Build$", "^; *+(.+?) Build$"))
    assert(areKept("^rgb\\([ \\n\\r\\t]*(.+?)\\)$", "^rgb\\([ \\n\\r\\t]*+(.+?)\\)$"))
    assert(areKept("^\\{\\s*([^;]+?)\\s*\\}$", "^\\{\\s*([^\\s;]+(?:\\s+[^\\s;]+)*)\\s*\\}$"))
    // The delimiter is in the content.
    assert(areKept("^<([^;]*)>", "^<([^;>]*)>"))
    assert(areKept("^\\(([^;]+)\\s*,\\s*([a-z]+)$", "^\\(([^;,]+)\\s*,\\s*([a-z]+)$"))
    assert(areKept("^.*Mobile.*Safari$", "^(?:(?!Mobile).)*Mobile.*Safari$"))

  test("ExampleSet#areKept: captures"):
    // The last iteration is shorter.
    assert(!areKept("^(\\w+\\s?)+\\d$", "^(\\w\\s?)+\\d$"))
    assert(areKept("^(\\w+\\s?)+\\d$", "^(\\w\\s?)+\\d$", Some(Seq(0))))
    val pattern = parse("^(a)(b+)$")
    assert(ExampleSet(Seq(0, 2), examplesOf(pattern)).areKept(Extractor(parse("^a(b+)$"), None), Seq(0, 1)))
    assert(!ExampleSet(Seq(0, 2), examplesOf(pattern)).areKept(Extractor(parse("^(a)b+$"), None), Seq(0, 1)))
    // The captures are the ones of the first match of a repeated search.
    assert(areKept("(a|b)\\d", "(a|b)\\d(?:)"))
    assert(!areKept("(a|b)\\d", "(?:(a)|b)\\d"))

  test("ExampleSet#areKept: after a match"):
    // The look-ahead reads over the end of the match (e.g. `abacb`).
    assert(!areKept("a[a-z]*?b[a-z]*?c", "a[ac-z]*b(?:(?!a[c-z]*b)[a-z])*?c", Some(Seq.empty)))
    assert(areKept("a[a-z]*?b[a-z]*?c", "a[ac-z]*b[a-z]*?c", Some(Seq.empty)))
    assert(areKept("foo.*bar", "foo(?:(?!foo).)*bar", Some(Seq.empty)))
    // It is unclear where the match ends if it goes on (e.g. `<aa>>`).
    assert(areKept("<([^;]*)>", "<([^;>]*)>"))

  test("ExampleSet#areKept: words again"):
    // The repetition reads the word before it again, which ends in what is after the repetition (e.g. `foo foo bar`).
    assert(!areKept("foo (.*?)(?: bar|;)", "foo ((?:(?!foo ).)*?)(?: bar|;)", Some(Seq.empty)))
    assert(areKept("foo (.*?)(?: bar|;)", "(?<!.)(?:(?!foo ).)*foo (.*?)(?: bar|;)", Some(Seq.empty)))
    assert(areKept("foo(.*?)bar", "foo((?:(?!foo).)*?)bar", Some(Seq.empty)))
    // Which `foo` the capture is after is unclear there, and the character that ends the repetition is not in it.
    assert(areKept("^a.*foo(\\d).*b$", "^a(?:(?!foo).)*foo(\\d).*b$"))
    assert(!areKept("^a.*foo(\\d).*b$", "^a(?:(?!foo).)*foo(\\d)(?:(?!foo).)*b$", Some(Seq.empty)))
    assert(areKept("^\\w+( \".+?\")+$", "^\\w+( \".+?\")++$"))
    // The words of look-aheads are in any order.
    assert(!areKept("(?=.*\\bfoo\\b)(?=.*\\bbar\\b)", "(?=.?\\bfoo\\b)(?=.*\\bbar\\b)", Some(Seq.empty)))
    assert(areKept("(?=.*\\bfoo\\b)(?=.*\\bbar\\b)", "(?<!.)(?=.*\\bfoo\\b)(?=.*\\bbar\\b)", Some(Seq.empty)))

  test("ExampleSet#areKept: repeated searches"):
    // The empty match after the spaces.
    assert(!areKept("\\s*$", "(?<!\\s)\\s*$"))
    assert(areKept("\\s*$", "(?:(?<!\\s)\\s+)?$"))
    assert(areKept("\\s*$", "(?<!\\s)\\s*$", Some(Seq.empty)))
    // The match right after another one (e.g. `~ ~ `).
    assert(!areKept("(\\s*)~\\s+", "(?<!\\s)(\\s*)~\\s+"))
    assert(areKept("(\\s*)~\\s+", "((?:(?<!\\s)\\s+)?)~\\s+"))
    // The usage that matches only once at a position has no other matches.
    val prefix = Dialect.Java(Dialect.Java.Usage.PrefixMatch)
    val examples = ExampleSet(Seq(0), examplesOf(parse("\\s*$", prefix)))
    assert(examples.areKept(Extractor(parse("(?<!\\s)\\s*$", prefix), None), Seq(0)))

  test("ExampleSet#areKept: over the steps"):
    val examples = ExampleSet(Seq(0), Seq(ExampleSet.Example(input("a" * 30 + "b"), Extraction(Seq.empty, None))))
    assert(examples.areKept(Extractor(parse("^a*$"), None), Seq(0)))
    assert(!examples.areKept(Extractor(parse("^(?:a|a)*$"), None), Seq(0)))

  test("ExampleSet.Extractor: shared extractions"):
    val extractions: ExampleSet.ExtractionCache = mutable.Map.empty
    val repeated = Some(parse("\\w", Dialect.Java().withMatchLoop))
    val extractor = Extractor(parse("\\w"), repeated, extractions)
    assertEquals(extractor.first(input("ab")).map(_.matches), Some(Seq((0, 1))))
    assertEquals(extractor.all(input("ab")).map(_.matches), Some(Seq((0, 1), (1, 2))))
    // What the pattern has extracted is not what another one would.
    val another = Extractor(parse("\\d"), None, extractions)
    assertEquals(another.first(input("ab")).map(_.matches), Some(Seq((0, 1))))
    assertEquals(another.all(input("ab")).map(_.matches), Some(Seq((0, 1), (1, 2))))

  test("ExampleSet.Extraction#isSame"):
    val none = Extraction(Seq.empty, None)
    val a = Extraction(Seq((0, 2)), Some(Seq(0, 2, 0, 1, -1, -1)))
    val b = Extraction(Seq((0, 2)), Some(Seq(0, 2, -1, -1, 0, 1)))
    val c = Extraction(Seq((0, 1), (1, 2)), Some(Seq(1, 2, -1, -1, -1, -1)))
    assert(none.isSame(none, Seq((0, 0), (1, 1))))
    assert(!a.isSame(none, Seq.empty))
    assert(a.isSame(c, Seq.empty))
    assert(!a.isSame(c, Seq((0, 0))))
    assert(a.isSame(b, Seq((0, 0), (1, 2), (2, 1))))
    assert(!a.isSame(b, Seq((0, 0), (1, 1))))
    // The range of the match may differ without its pair.
    assert(a.isSame(c, Seq((2, 2))))
    assert(!a.isSame(c, Seq((1, 1))))
    assert(!a.isSame(none, Seq((2, 2))))

  test("ExampleSet#areKept: look-behinds"):
    // What a look-behind reads is before the match at the start, and the item before it may read it otherwise.
    assert(!areKept("(?<=x)a+b?a+$", "(?<=x)ab?a+$"))
    assert(!areKept("(?<=x|yz)a+b?a+$", "(?<=x|yz)ab?a+$"))
    assert(!areKept("\\b(?<=(-))a+b?a+$", "\\b(?<=(-))ab?a+$"))
    assert(!areKept("a(?<=a)a+b?a+$", "a(?<=a)ab?a+$"))
    assert(areKept("(?<=x)a+b?a+$", "(?<=x)a+(?:ba+|a)$"))

  test("ExampleSet#areKept: no match in the inputs following the structure"):
    // The look-ahead and the items after it read the same characters.
    assert(!areKept("^(?=ab)\\w\\w$", "^(?=ab)\\w$"))
    assert(areKept("^(?=ab)\\w\\w$", "^ab$"))
    // An input matching by another alternative or without an optional part tells nothing of the part.
    val part = "(?=ab)\\w\\wc+d?c+"
    val patterns = Seq("^P$|^z$", "^(?:P|z)$", "^((?:z|P))$", "^(?>z|P)$", "^(?:P)?$", "^(?:P)*$", "^x(?:P){0,3}$") ++
      Seq("^(?:z|P){2}$", "^(?=(?:z|P)$)\\w+$", "^(?:P)??$", "^(?:P)?+$") ++
      // The other alternative matches a part of what the part does, or the same.
      Seq("Xabcd?c$|P$", "^(?:abcd?c|P)$")
    for pattern <- patterns do
      def withPart(part: String): String = pattern.replace("P", part)
      assert(!areKept(withPart(part), withPart("(?=ab)\\w\\wcd?c+")), clue(pattern))
      assert(areKept(withPart(part), withPart("(?=ab)\\w\\wc+(?:dc+|c)")), clue(pattern))
    // The optional part never matches.
    for pattern <- Seq("^P$", "^(?:P|z)$", "^(?:P)?$") do
      def withPart(part: String): String = pattern.replace("P", part)
      val original = withPart("(?=ab)(?!.*d)\\w\\w(c+)d?c+")
      assert(!areKept(original, withPart("(?=ab)(?!.*d)\\w\\w(c)d?c+")), clue(pattern))
      assert(areKept(original, withPart("(?=ab)(?!.*d)\\w\\w(c+)(?:dc+|c)")), clue(pattern))
    // Many alternatives and optional parts never match before the part.
    val words = ('k' to 't').flatMap(a => ('a' to 'j').map(b => s"$a$b"))
    val unreachable = s"[k-t]\\w*|${words.mkString("|")}"
    val dead = words.take(10).map(word => s"(?!.*x)${word}x?").mkString("|")
    for before <- Seq("[0-9]+|0|1|2|3|4|5|6|7|8|9", unreachable, dead) do
      val original = s"^(?:$before|$part)$$"
      assert(!areKept(original, s"^(?:$before|(?=ab)\\w\\wcd?c+)$$"), clue(before))
      assert(areKept(original, s"^(?:$before|(?=ab)\\w\\wc+(?:dc+|c))$$"), clue(before))

  test("ExampleSet#areKept: no match in the inputs in other dialects"):
    def areKept(original: String, repaired: String, dialect: Dialect = Dialect.JavaScript()): Boolean =
      val pattern = parse(original, dialect)
      ExampleSet(Seq(0), examplesOf(pattern)).areKept(Extractor(parse(repaired, dialect), None), Seq(0))
    // The back-references have no DFA.
    val references =
      Seq("^(?=(x|y))\\w(?:z|P)\\1$" -> Dialect.JavaScript(), "^(?:z|P)(?>(x|y)z?)\\1$" -> Dialect.Java()) ++
        Seq("^(?:z|P)([xy]+)\\1$" -> Dialect.Java(), "^(?:z|P)(x|y){2}\\1$" -> Dialect.Perl()) ++
        // The group is not set.
        Seq("^(?=(x+)?)(?:z|P)\\1$" -> Dialect.JavaScript())
    for (pattern, dialect) <- references do
      def withPart(part: String): String = pattern.replace("P", part)
      val original = withPart("(?=ab)\\w\\wc+d?c+")
      assert(!areKept(original, withPart("(?=ab)\\w\\wcd?c+"), dialect), clue(pattern))
      assert(areKept(original, withPart("(?=ab)\\w\\wc+(?:dc+|c)"), dialect), clue(pattern))
    // The structure of a pattern does not tell which branch of a conditional an input matches by.
    val conditionals = for
      pattern <- Seq("^(x)?(?(1)P|z)$", "^(x)?(?(1)z|P)$", "^(x)?(?:z|P)(?(1)y|w)$", "^(?(?=a)P|z)$", "^(?(?!a)z|P)$")
      dialect <- Seq(Dialect.PCRE(), Dialect.Perl())
    yield (pattern, dialect)
    // The back-reference has no DFA, though the conditional has one.
    val both = Seq(
      "^(x)?([yw]+)\\2(?(1)P|z)$",
      "^(x)?([yw]+)\\2(?:z|P)(?(1)y|w)$",
      "^(?=(x|y))\\w(?(?=a)P|z)\\1$"
    ).map(_ -> Dialect.PCRE())
    // The part is in the condition.
    val condition = "^(?(?=P$)\\w+|z)$" -> Dialect.PCRE()
    assert(!areKept("^\\w+(?(?<=abc+d?c+)y|z)$", "^\\w+(?(?<=abcd?c+)y|z)$", Dialect.DotNet()))
    assert(areKept("^\\w+(?(?<=abc+d?c+)y|z)$", "^\\w+(?(?<=abc+(?:dc+|c))y|z)$", Dialect.DotNet()))
    for (pattern, dialect) <- conditionals ++ both :+ condition do
      def withPart(part: String): String = pattern.replace("P", part)
      val original = withPart("(?=ab)\\w\\wc+d?c+")
      assert(!areKept(original, withPart("(?=ab)\\w\\wcd?c+"), dialect), clue((pattern, dialect)))
      assert(areKept(original, withPart("(?=ab)\\w\\wc+(?:dc+|c)"), dialect), clue((pattern, dialect)))
    // An iteration resets the captures, and is not empty.
    val patterns = Seq("^(?:P|z)*$", "^(?:P|z){2}$", "^(?:x*?|P)*$", "^(?:(?:P|x*?)??z?)*$") ++
      Seq("^(?:z|P)(x|y){2}\\1$", "^(?:(z)|P){2}(x|y)\\2$")
    for pattern <- patterns do
      def withPart(part: String): String = pattern.replace("P", part)
      val original = withPart("(?=ab)\\w\\wc+d?c+")
      assert(!areKept(original, withPart("(?=ab)\\w\\wcd?c+")), clue(pattern))
      assert(areKept(original, withPart("(?=ab)\\w\\wc+(?:dc+|c)")), clue(pattern))

  test("ExampleSet.of"):
    val examples = examplesOf(parse("^<(.*)>$"))
    assertEquals(examples.distinct, examples)
    assert(examples.contains(ExampleSet.Example(input("<aa>"), Extraction(Seq((0, 4)), Some(Seq(0, 4, 1, 3))))))
    // A repeated search has every match.
    val matchLoop = Dialect.JavaScript(Dialect.JavaScript.Usage.MatchLoop)
    assert(examplesOf(parse("\\w", matchLoop)).exists(_.expected.matches == Seq((0, 1), (1, 2))))
