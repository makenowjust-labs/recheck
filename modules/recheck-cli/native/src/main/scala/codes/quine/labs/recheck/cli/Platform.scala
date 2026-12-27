package codes.quine.labs.recheck.cli

import scala.scalanative.meta.LinktimeInfo.isWindows
import scala.scalanative.unsafe.*
import scala.scalanative.unsigned.*

/** Platform has what the command needs from the platform. */
private[cli] object Platform:

  /** Returns the current local date and time for the log. */
  def now(): String =
    val millis = System.currentTimeMillis()
    val time = stackalloc[CLongLong]()
    !time = millis / 1000
    val buffer = stackalloc[CChar](32)
    // The result of `localtime` is shared by the threads.
    synchronized(CTime.strftime(buffer, 32.toCSize, c"%Y-%m-%dT%H:%M:%S", CTime.localtime(time)))
    f"${fromCString(buffer)}.${millis % 1000}%03d"

  /** Returns the arguments of the command from the ones of `main`, which are not in UTF-8 on Windows. */
  def arguments(args: Array[String]): Array[String] =
    if isWindows then
      val count = stackalloc[CInt]()
      val values = Shell32.CommandLineToArgvW(Kernel32.GetCommandLineW(), count)
      Array.tabulate(!count - 1): i =>
        val value = values(i + 1)
        Iterator.from(0).map(value(_).toInt.toChar).takeWhile(_ != '\u0000').mkString
    else args

  @extern
  private object CTime:
    def localtime(time: Ptr[CLongLong]): CVoidPtr = extern
    def strftime(buffer: CString, size: CSize, format: CString, time: CVoidPtr): CSize = extern

  @extern
  private object Kernel32:
    def GetCommandLineW(): Ptr[CChar16] = extern

  @link("shell32")
  @extern
  private object Shell32:
    def CommandLineToArgvW(commandLine: Ptr[CChar16], count: Ptr[CInt]): Ptr[Ptr[CChar16]] = extern
