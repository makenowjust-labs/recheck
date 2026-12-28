package codes.quine.labs.recheck.cli

import java.time.LocalDateTime

/** Platform has what the command needs from the platform. */
private[cli] object Platform:

  /** Returns the current local date and time for the log. */
  def now(): String = LocalDateTime.now().toString

  /** Returns the arguments of the command from the ones of `main`. */
  def arguments(args: Array[String]): Array[String] = args
