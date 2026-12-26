package logics.wikis.macros

import models.ContextWikiPage

object MacroCopyable extends TraitMacro {
  override def toHtmlString(argument: String)(implicit wikiContext: ContextWikiPage): String = {
    doToHtmlString(argument)
  }

  def doToHtmlString(argument: String): String =
    s"""<span class="MacroCopyable">${field(argument)}$copyButton</span>"""

  /**
   * The read-only field a copy button copies from, its value escaped for the attribute and for more
   * than that, the other kind of quote and the angle brackets: the short form of either macro is a
   * code span, whose HTML is put back wherever it was written (ExtractConvertInjectBackQuote), inside
   * an attribute too.
   * `attributes` (with a leading space) go before the value. Shared with MacroSecret, which draws
   * the same field masked, so the two cannot come to escape a value differently.
   */
  private[macros] def field(value: String, attributes: String = ""): String = {
    val escapedValue = value.replace("&", "&amp;").replace("\"", "&quot;").replace("'", "&#39;").replace("<", "&lt;").replace(">", "&gt;")
    s"""<input class="auto resizeInputToContent"$attributes value="$escapedValue" readonly="readonly"/>"""
  }

  /**
   * The copy button and the "Copied!!" note it shows for a second. The button copies the element
   * just before it and fades in the one just after, so it has to follow the field and precede the
   * note. Shared with MacroSecret, which puts its own button after the note for that reason.
   */
  private[macros] val copyButton: String =
    """<button type="button" aria-label="Copy" onclick="window.AhaWiki.Clipboard.copy(this.previousElementSibling.value);$(this).next().fadeIn();setTimeout(() =&gt; $(this).next().fadeOut(), 1000);"><i class="far fa-copy" aria-hidden="true"></i></button><span class="tooltip" onclick="$(this).fadeOut();">Copied!!</span>"""
}
