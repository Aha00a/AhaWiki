package logics.wikis

import com.aha00a.commons.utils.UuidUtil
import logics.wikis.RenderLimit.LimitedPattern
import models.ContextWikiPage

import scala.collection.mutable
import scala.collection.mutable.ArrayBuffer

object ExtractConvertInject {

  /**
   * What a key looks like: a UUID as UuidUtil writes one. InterpreterWiki turns the keys in a
   * heading back into words with it, and RawHtml.Recording reads past the ones in what it records.
   */
  val regexKey: scala.util.matching.Regex = """[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}""".limited
  private val KeyLength = 36

  private def mayBeKey(s: String, at: Int): Boolean =
    at + KeyLength <= s.length && s.charAt(at + 8) == '-' && s.charAt(at + 13) == '-' && s.charAt(at + 18) == '-' && s.charAt(at + 23) == '-'

  /** A key for a piece of the text to stand under. It is charged for what holds the piece. */
  def newKey(): String = {
    RenderLimit.spend(CostOfHolding)
    UuidUtil.newString
  }
  private val CostOfHolding = 100

  /**
   * `s` with each key replaced by its text, reading `s` once and building the result once. The text
   * a key is replaced with is not looked at: a key in it stays.
   *
   * It used to be one `String.replace` per key, each copying the whole page so far: on a page with
   * many code spans and macros that was the single largest cost of a render (2026-10-07, 11% of
   * render time). Then it looked for each key's places and built the result once -- still as many
   * readings of the page as it had keys, and HtmlPlaceholders went on replacing one at a time.
   * Since 2026-12-26 it looks for what has the form of a key, by its dashes, and asks what it is.
   */
  def replaceKeys(s: String)(textOf: String => Option[String]): String = replaceKeysAt(s)((key, _) => textOf(key))

  /** `replaceKeys`, for a text that depends on where in `s` its key stands. The places are asked about in order. */
  def replaceKeysAt(s: String)(textOf: (String, Int) => Option[String]): String = {
    val places = ArrayBuffer[(Int, String)]()
    var length = s.length.toLong
    var from = 0
    var dash = s.indexOf('-')
    while (dash >= 0) {
      val at = dash - 8
      for (text <- if (at >= from && mayBeKey(s, at)) textOf(s.substring(at, at + KeyLength), at) else None) {
        places += ((at, text))
        length += text.length - KeyLength
        from = at + KeyLength
      }
      dash = s.indexOf('-', math.max(from, dash + 1))
    }
    if (places.isEmpty) s
    else {
      RenderLimit.spend(length)
      val sb = new java.lang.StringBuilder(length.toInt)
      var end = 0
      for ((at, text) <- places) {
        sb.append(s, end, at).append(text)
        end = at + KeyLength
      }
      sb.append(s, end, s.length).toString
    }
  }

  def markedBlocks(converter: String => String): ExtractConvertInject =
    new ExtractConvertInject {
      override def extract(s: String): String = extractByMarkers(s)
      override def convert(s: String)(implicit wikiContext: ContextWikiPage): String = converter(s)
    }
}

/**
 * Keys that stand in for HTML while AhaMark is rendered around them.
 *
 * For a macro that draws a list of pages it found. The list is markup -- the renderer makes the
 * list, as it does everywhere -- but what a line of it shows is not: a page's name put into markup
 * is read as markup, and a name is chosen by whoever made the page, which for a list that reaches
 * across sister wikis is the author of another wiki. `[[Html(...)]]` in a name was run. So such a
 * macro makes each line's HTML from the values it holds, writes a key into the markup in its
 * place, renders, and puts the HTML back. Nothing a page was named ever reaches the parser.
 *
 * The keys come from where the renderer's own come from (UuidUtil), so they pass through it as
 * its own do.
 */
final class HtmlPlaceholders {
  private val held = mutable.HashMap[String, String]()

  /** A key to write into markup where `html` belongs. */
  def hold(html: String): String = {
    val key = ExtractConvertInject.newKey()
    held(key) = RenderLimit.made(html)
    key
  }

  /** `rendered` with every key replaced by the HTML it stands for. */
  def restore(rendered: String): String = if (held.isEmpty) rendered else ExtractConvertInject.replaceKeys(rendered)(held.get)
}

trait ExtractConvertInject {
  val arrayBuffer = new ArrayBuffer[(String, String)]()

  def getUniqueKey: String = ExtractConvertInject.newKey()

  def extract(s: String): String

  /**
   * `s` with a key where each `[[[ ... ]]]` was, and what stood between the marks held under it. An
   * opening mark with no closing one after it is text, as it is to the renderer. Until 2026-12-26 a
   * text with one such, after a whole block, was an exception; and this called itself for the rest
   * of the text after each block, so that a text of some thousands ran out of stack.
   */
  protected final def extractByMarkers(s: String, open: String = "[[[", close: String = "]]]"): String =
    if (s == null) s
    else {
      val sb = new java.lang.StringBuilder(s.length)
      var from = 0
      var at = s.indexOf(open)
      while (at >= 0) {
        val end = s.indexOf(close, at + open.length)
        if (end < 0) at = -1
        else {
          val uniqueKey = getUniqueKey
          arrayBuffer += uniqueKey -> s.substring(at + open.length, end)
          sb.append(s, from, at).append(uniqueKey)
          from = end + close.length
          at = s.indexOf(open, from)
        }
      }
      if (from == 0) s else sb.append(s, from, s.length).toString
    }

  def convert(s: String)(implicit wikiContext: ContextWikiPage): String

  /** `s` with every piece `extract` took out of the text put back where its key is, converted. */
  def inject(s: String)(implicit wikiContext: ContextWikiPage): String = injectEach(s)((_, value) => convert(value))

  /**
   * `s` with what `converted` makes of each key and its piece put in the key's place. All of them are
   * converted, in the order they were taken out, before any is put back: converting a piece may draw
   * it, and drawings have to happen in the order they always did. A key listed twice takes its first
   * text.
   */
  protected final def injectEach(s: String)(converted: (String, String) => String): String =
    if (arrayBuffer.isEmpty) s
    else {
      val textOf = mutable.HashMap[String, String]()
      for ((key, value) <- arrayBuffer) {
        val text = RenderLimit.made(converted(key, value))
        textOf.getOrElseUpdate(key, text)
      }
      ExtractConvertInject.replaceKeys(s)(textOf.get)
    }

  /**
   * The text behind a key, or None when `s` is not a key of this extractor.
   *
   * The renderer asks this for every line of the page that is not markup it knows, against
   * each of three extractors, and the back-quote extractor holds a key per code span. It was a
   * linear search of `arrayBuffer` each time -- lines times keys -- until 2026-11-01. The buffer
   * is appended to and never reordered, so the map is brought up to date by reading what was
   * appended since it was last asked. A key listed twice keeps its first text, as `inject` does.
   */
  def extracted(s: String): Option[String] = {
    while (indexedUpTo < arrayBuffer.length) {
      val (key, value) = arrayBuffer(indexedUpTo)
      if (!keyToValue.contains(key)) keyToValue(key) = value
      indexedUpTo += 1
    }
    keyToValue.get(s)
  }

  def contains(s: String): Boolean = extracted(s).isDefined

  private val keyToValue = mutable.HashMap[String, String]()
  private var indexedUpTo = 0
}
