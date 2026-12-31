package codes.quine.labs.recheck
package diagnostics

/** Warning is what a checking could not do as the parameters tell, though it finished. */
enum Warning:

  /** RuntimeAttackUnsupported is a runtime attack that is not run, since the pattern cannot be put in its program. */
  case RuntimeAttackUnsupported(message: String)

  /** AttackStringTooLong is an attack that is left out, since its string is longer than `maxRuntimeAttackStringSize`.
    */
  case AttackStringTooLong(message: String)

  override def toString: String = this match
    case RuntimeAttackUnsupported(message) => s"runtime attack unsupported ($message)"
    case AttackStringTooLong(message)      => s"attack string too long ($message)"
