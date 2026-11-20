package codes.quine.labs.recheck.exec

import scala.scalajs.js

/** Runner runs the commands of the executors, which the JavaScript side implements.
  *
  * It runs `browser` on the engine of the browser, and another command as the WASI command at the URL of its
  * replacement.
  */
trait Runner extends js.Object:

  /** Returns whether the command with the replacement runs here. */
  def isAvailable(command: String, replacement: js.UndefOr[String]): Boolean

  /** Loads the command with the replacement within the timeout in milliseconds so that a run starts soon, and returns
    * the error of a failed loading, or `null`.
    */
  def load(command: String, replacement: js.UndefOr[String], timeout: js.UndefOr[Double]): String | Null

  /** Runs the command with the arguments on the input, and returns after it exits or a timeout passes.
    *
    * `limit` limits the time of the whole run, and `timeout` the time after the command prints the marker as a line,
    * both in milliseconds.
    */
  def run(
      command: String,
      args: js.Array[String],
      replacement: js.UndefOr[String],
      input: String,
      marker: String,
      limit: js.UndefOr[Double],
      timeout: js.UndefOr[Double]
  ): Runner.Result

object Runner:

  /** Result is the result of a run, whose exit code is `null` on a timeout. */
  trait Result extends js.Object:

    val code: Int | Null

    val out: String

    val err: String
