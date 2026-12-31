package codes.quine.labs.recheck
package diagnostics

import codes.quine.labs.resyntax.charset.UTF16Encoding

/** LoneSurrogate is a surrogate out of a surrogate pair, which UTF-8 cannot write. */
private[recheck] object LoneSurrogate:

  /** Returns the text with the lone surrogates escaped (e.g. `\uDE00`), where one after a backslash is a part of its
    * escape.
    */
  def escape(s: String): String =
    val sb = new java.lang.StringBuilder(s.length)
    val rest = escapesOf(s).foldLeft(0):
      case (start, (i, escape)) =>
        sb.append(s, start, i).append(escape)
        i + 1
    sb.append(s, rest, s.length).toString

  /** Returns the index of each lone surrogate in the text with what [[escape]] replaces it by. */
  def escapesOf(s: String): Seq[(Int, String)] =
    val escapes = Seq.newBuilder[(Int, String)]
    var isEscaped = false
    var i = 0
    while i < s.length do
      val c = s.codePointAt(i)
      if UTF16Encoding.isSurrogate(c) then escapes += ((i, (if isEscaped then "" else "\\") + f"u$c%04X"))
      isEscaped = c == '\\' && !isEscaped
      i += Character.charCount(c)
    escapes.result()
