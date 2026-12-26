package codes.quine.labs.resyntax.ast

import codes.quine.labs.resyntax.ast.ExpectedNodes.*

class NodeDataSuite extends munit.FunSuite:

  test("NodeData#withText"):
    val a = Literal('a')
    val nodes = Seq(
      Disjunction(a, a),
      Sequence(a, a),
      Repeat(a, Quantifier.Star(BacktrackStrategy.Greedy)),
      Flagged(a, Seq(a)),
      Group(GroupKind.NonCapture, a),
      Command(CommandKind.RCall),
      Caret(),
      Dollar(),
      Dot(),
      Backslash(BackslashKind.Unknown('a')),
      Class(false, ClassLiteral('a')),
      ExtendedClass(Operand(ClassNest(false, ClassLiteral('a')))),
      a,
      ByteLiteral(0xc2),
      UnicodeList(Seq(a, a)),
      Expansion(Seq(a, a)),
      NamedSequence(a, a)
    )
    val text = Text(Seq(TextElement.Piece("x")))
    for node <- nodes do
      assertEquals(node.withText(text), node)
      assertEquals(node.withText(text).text, text)
