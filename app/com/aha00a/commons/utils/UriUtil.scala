package com.aha00a.commons.utils

object UriUtil {
  /**
   * A path a browser will read as one on the host it is on: it starts with a single slash. Two
   * slashes start another host's address, and some browsers read a slash and a backslash as two
   * slashes. What a redirect is given has to pass this when any part of it came from a request.
   */
  def isLocalPath(path: String): Boolean =
    path.startsWith("/") && !path.startsWith("//") && !path.startsWith("/\\")

  /**
   * An address as a reader reads it: the escaped bytes of letters outside ASCII -- a Korean or a
   * Japanese title -- written as those letters, and every other escape left as it is. `%3F` stays,
   * or `What If...?` would gain a query; `%20` stays, being no letter. Bytes that are not a whole
   * UTF-8 letter stay escaped, so nothing is lost or changed but the letters.
   * `encodeNonAscii` takes the result back to the address it was.
   */
  def decodeNonAscii(s: String): String =
    regexEscapes.replaceAllIn(s, m => scala.util.matching.Regex.quoteReplacement(decodeEscapeRun(m.matched)))

  /** The address a browser asks for: every letter outside ASCII as its UTF-8 bytes, escaped. ASCII, escapes included, is left as written. */
  def encodeNonAscii(s: String): String = {
    val builder = new StringBuilder
    s.codePoints().forEach { codePoint =>
      if (codePoint < 0x80) builder.append(codePoint.toChar)
      else new String(Character.toChars(codePoint)).getBytes(java.nio.charset.StandardCharsets.UTF_8)
        .foreach(b => builder.append('%').append(HexDigits.charAt((b >> 4) & 0xf)).append(HexDigits.charAt(b & 0xf)))
    }
    builder.toString
  }

  /**
   * What follows a page's name in an address -- an anchor, a query -- and a place on the page itself
   * (`#한글 절`, `?q=한글`), written as a browser asks for it: `encodeNonAscii`, and each space as
   * `%20`. A browser escapes both wherever they stand, so the link goes where the link as typed
   * went; every other character stays as written, an escape already there too. The name before it
   * is not this function's to spell: a page's address is `logics.wikis.PageNameUrl`'s.
   */
  def encodeNonAsciiAndSpaces(s: String): String = encodeNonAscii(s).replace(" ", "%20")

  private val HexDigits = "0123456789ABCDEF"

  private val regexEscapes = """(?:%[0-9A-Fa-f]{2})+""".r

  private def decodeEscapeRun(run: String): String = {
    val escapes: IndexedSeq[String] = run.grouped(3).toIndexedSeq
    val bytes: IndexedSeq[Int] = escapes.map(e => Integer.parseInt(e.substring(1), 16))
    val builder = new StringBuilder
    var i = 0
    while (i < bytes.size) {
      val lead = bytes(i)
      val length = if (lead >= 0xF0 && lead < 0xF8) 4 else if (lead >= 0xE0) 3 else if (lead >= 0xC2) 2 else 1
      val letter: Option[String] =
        if (lead < 0x80 || length == 1 || i + length > bytes.size) None
        else {
          val decoder = java.nio.charset.StandardCharsets.UTF_8.newDecoder()
          scala.util.Try(decoder.decode(java.nio.ByteBuffer.wrap(bytes.slice(i, i + length).map(_.toByte).toArray)).toString).toOption
            // A space or an invisible mark (a direction override) would let the text say other than the address.
            .filterNot(l => l.codePoints().anyMatch(cp => Character.isWhitespace(cp) || Character.isSpaceChar(cp) || Character.getType(cp) == Character.FORMAT || Character.isISOControl(cp)))
        }
      letter match {
        case Some(l) =>
          builder.append(l)
          i += length
        case None =>
          builder.append(escapes(i))
          i += 1
      }
    }
    builder.toString
  }

  def encodeURIComponent(s: String): String = {
    import java.net.URLEncoder

    URLEncoder.encode(s, "UTF-8")
      .replace("+", "%20")
      .replace("%21", "!")
      .replace("%27", "'")
      .replace("%28", "(")
      .replace("%29", ")")
      .replace("%7E", "~")
  }
}
