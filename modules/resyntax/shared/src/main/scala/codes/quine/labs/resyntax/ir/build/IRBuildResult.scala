package codes.quine.labs.resyntax.ir
package build

import codes.quine.labs.resyntax.dialect.UsageKind

/** IRBuildResult is the IR of a pattern, with the usage that the IR is built for. */
final case class IRBuildResult(
    pattern: IRPattern,
    /** The kind of the `usage` setting of the dialect, or the one that `auto` stands for. */
    usage: UsageKind
)
