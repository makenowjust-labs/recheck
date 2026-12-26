package codes.quine.labs.resyntax.ast

/** ExpectedNodes makes the nodes that the tests expect, whose texts are empty, since the equality of nodes does not
  * compare their texts.
  */
object ExpectedNodes:

  private val NoText: Text = Text(Seq.empty)

  def Disjunction(nodes: Seq[NodeData]): NodeData.Disjunction = NodeData.Disjunction(nodes.toIndexedSeq)(NoText)

  def Disjunction(nodes: NodeData*)(using DummyImplicit): NodeData.Disjunction =
    NodeData.Disjunction(nodes.toIndexedSeq)(NoText)

  def Sequence(nodes: Seq[NodeData]): NodeData.Sequence = NodeData.Sequence(nodes.toIndexedSeq)(NoText)

  def Sequence(nodes: NodeData*)(using DummyImplicit): NodeData.Sequence =
    NodeData.Sequence(nodes.toIndexedSeq)(NoText)

  def Repeat(node: NodeData, quantifier: Quantifier): NodeData.Repeat = NodeData.Repeat(node, quantifier)(NoText)

  def Flagged(node: NodeData, flags: Seq[NodeData]): NodeData.Flagged =
    NodeData.Flagged(node, flags.toIndexedSeq)(NoText)

  def Group(kind: GroupKind, node: NodeData): NodeData.Group = NodeData.Group(kind, node)(NoText)

  def Command(kind: CommandKind): NodeData.Command = NodeData.Command(kind)(NoText)

  def Caret(): NodeData.Caret = NodeData.Caret()(NoText)

  def Dollar(): NodeData.Dollar = NodeData.Dollar()(NoText)

  def Dot(): NodeData.Dot = NodeData.Dot()(NoText)

  def Backslash(kind: BackslashKind): NodeData.Backslash = NodeData.Backslash(kind)(NoText)

  def Class(invert: Boolean, item: ClassItemData): NodeData.Class = NodeData.Class(invert, item)(NoText)

  def ExtendedClass(item: ExtendedClassItem): NodeData.ExtendedClass = NodeData.ExtendedClass(item)(NoText)

  def Operand(item: ClassItemData): ExtendedClassItem.Operand = ExtendedClassItem.Operand(item)(NoText)

  def Interpolation(node: NodeData): ExtendedClassItem.Interpolation = ExtendedClassItem.Interpolation(node)(NoText)

  def Operation(
      kind: ExtendedClassOperatorKind,
      left: ExtendedClassItem,
      right: ExtendedClassItem
  ): ExtendedClassItem.Operation = ExtendedClassItem.Operation(kind, left, right)(NoText)

  def Complement(item: ExtendedClassItem): ExtendedClassItem.Complement = ExtendedClassItem.Complement(item)(NoText)

  def Paren(item: ExtendedClassItem): ExtendedClassItem.Paren = ExtendedClassItem.Paren(item)(NoText)

  def Literal(value: Int): NodeData.Literal = NodeData.Literal(value)(NoText)

  def ByteLiteral(bytes: Int*): NodeData.ByteLiteral = NodeData.ByteLiteral(bytes.toIndexedSeq)(NoText)

  def UnicodeList(nodes: Seq[NodeData]): NodeData.UnicodeList = NodeData.UnicodeList(nodes.toIndexedSeq)(NoText)

  def Expansion(nodes: Seq[NodeData]): NodeData.Expansion = NodeData.Expansion(nodes.toIndexedSeq)(NoText)

  def NamedSequence(nodes: NodeData*): NodeData.NamedSequence = NodeData.NamedSequence(nodes.toIndexedSeq)(NoText)

  def ClassUnion(items: Seq[ClassItemData]): ClassItemData.ClassUnion =
    ClassItemData.ClassUnion(items.toIndexedSeq)(NoText)

  def ClassUnion(items: ClassItemData*)(using DummyImplicit): ClassItemData.ClassUnion =
    ClassItemData.ClassUnion(items.toIndexedSeq)(NoText)

  def ClassIntersection(left: ClassItemData, right: ClassItemData): ClassItemData.ClassIntersection =
    ClassItemData.ClassIntersection(left, right)(NoText)

  def ClassDiff(left: ClassItemData, right: ClassItemData): ClassItemData.ClassDiff =
    ClassItemData.ClassDiff(left, right)(NoText)

  def ClassNestIntersection(left: ClassItemData, right: ClassItemData): ClassItemData.ClassNestIntersection =
    ClassItemData.ClassNestIntersection(left, right)(NoText)

  def ClassNestDiff(left: ClassItemData, right: ClassItemData): ClassItemData.ClassNestDiff =
    ClassItemData.ClassNestDiff(left, right)(NoText)

  def ClassSymmetricDiff(left: ClassItemData, right: ClassItemData): ClassItemData.ClassSymmetricDiff =
    ClassItemData.ClassSymmetricDiff(left, right)(NoText)

  def ClassExplicitUnion(left: ClassItemData, right: ClassItemData): ClassItemData.ClassExplicitUnion =
    ClassItemData.ClassExplicitUnion(left, right)(NoText)

  def ClassNest(invert: Boolean, item: ClassItemData): ClassItemData.ClassNest =
    ClassItemData.ClassNest(invert, item)(NoText)

  def ClassPOSIX(invert: Boolean, name: String): ClassItemData.ClassPOSIX =
    ClassItemData.ClassPOSIX(invert, name)(NoText)

  def ClassCollatingElement(name: String): ClassItemData.ClassCollatingElement =
    ClassItemData.ClassCollatingElement(name)(NoText)

  def ClassEquivalence(name: String): ClassItemData.ClassEquivalence = ClassItemData.ClassEquivalence(name)(NoText)

  def ClassRange(begin: ClassItemData.ClassValue, end: ClassItemData.ClassValue): ClassItemData.ClassRange =
    ClassItemData.ClassRange(begin, end)(NoText)

  def ClassBackslashClass(klass: EscapeClassKind): ClassItemData.ClassBackslashClass =
    ClassItemData.ClassBackslashClass(klass)(NoText)

  def ClassUnicodeList(items: Seq[ClassItemData]): ClassItemData.ClassUnicodeList =
    ClassItemData.ClassUnicodeList(items.toIndexedSeq)(NoText)

  def ClassExpansion(items: Seq[ClassItemData]): ClassItemData.ClassExpansion =
    ClassItemData.ClassExpansion(items.toIndexedSeq)(NoText)

  def ClassNamedSequence(values: ClassItemData.ClassValue*): ClassItemData.ClassNamedSequence =
    ClassItemData.ClassNamedSequence(values.toIndexedSeq)(NoText)

  def ClassRangeChain(values: ClassItemData.ClassValue*): ClassItemData.ClassRangeChain =
    ClassItemData.ClassRangeChain(values.toIndexedSeq)(NoText)

  def ClassBackslashValue(kind: BackslashKind.BackslashValue): ClassItemData.ClassBackslashValue =
    ClassItemData.ClassBackslashValue(kind)(NoText)

  def ClassLiteral(value: Int): ClassItemData.ClassLiteral = ClassItemData.ClassLiteral(value)(NoText)
