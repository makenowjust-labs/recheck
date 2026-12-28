package codes.quine.labs.recheck

import scala.scalanative.unsafe.*

/** LoggerCall is the function of `logger.c`, which calls a logger of C. */
@extern
private[recheck] object LoggerCall:

  // The garbage collection of another thread would wait for the logger without `@blocking`.
  @blocking
  def recheck_call_logger(logger: CVoidPtr, message: CString, length: CSize, data: CVoidPtr): Unit = extern
