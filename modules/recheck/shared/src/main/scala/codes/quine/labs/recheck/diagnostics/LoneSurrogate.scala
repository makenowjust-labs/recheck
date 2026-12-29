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
    var isEscaped = false
    var i = 0
    while i < s.length do
      val c = s.codePointAt(i)
      if UTF16Encoding.isSurrogate(c) then sb.append(if isEscaped then "" else "\\").append(f"u$c%04X")
      else sb.appendCodePoint(c)
      isEscaped = c == '\\' && !isEscaped
      i += Character.charCount(c)
    sb.toString
