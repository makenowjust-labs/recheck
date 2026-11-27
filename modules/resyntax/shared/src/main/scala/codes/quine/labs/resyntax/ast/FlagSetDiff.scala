package codes.quine.labs.resyntax.ast

/** FlagSetDiff is a flag set character diff in inline flag. */
final case class FlagSetDiff(added: FlagSet, removed: Option[FlagSet]):

  /** Returns the plain text of the diff (e.g. `im-s`). */
  def plainText: String = added.letters + removed.fold("")(removed => s"-${removed.letters}")
