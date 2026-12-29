package codes.quine.labs.resyntax.ir

import codes.quine.labs.resyntax.ast.SourceLocation

/** IRCaptureGroup is a group in the source that captures, with its index in the dialect. */
final case class IRCaptureGroup(index: Int, name: Option[String], loc: SourceLocation)
