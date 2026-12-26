package codes.quine.labs.recheck.exec

/** BrowserExecutor runs a JavaScript program on the engine of the browser running this library.
  *
  * The program is the body of a function of `print`, which prints a line, and `runtime`, the name and the version of
  * the browser.
  */
object BrowserExecutor extends Executor.Stdin("browser", stdin = Seq.empty)
