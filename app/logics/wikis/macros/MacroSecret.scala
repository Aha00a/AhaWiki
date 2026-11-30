package logics.wikis.macros

import logics.wikis.ExtractConvertInjectBackQuote
import models.ContextWikiPage

import scala.util.matching.Regex

/**
 * A value that should not be read off the screen: a password, a key, a token.
 *
 * Drawn like Copyable -- the same field, the same copy button -- except that the field is a
 * password field, masked until the reader presses the eye button. Written `[[Secret(value)]]`, or
 * `s``value``` for short (ExtractConvertInjectBackQuote reads that form).
 *
 * What it hides and what it does not:
 *   - The page as drawn, and the text taken from it (a page's description, its link preview): the
 *     value is an input's value, which is not text.
 *   - Search results, on the page and through the API: they quote the page's source, so the value
 *     is replaced there by `redact` before any line or snippet is cut out.
 *   - Not the source. The editor, the raw view, a page's history and its diffs, and the API that
 *     reads a page all hold the value as written -- a save has to write it back. The page's HTML
 *     holds it too, in the field's value. This keeps a value out of sight, not out of reach of
 *     anyone who can read the page.
 */
object MacroSecret extends TraitMacro {
  override def toHtmlString(argument: String)(implicit wikiContext: ContextWikiPage): String =
    if (argument.isEmpty) argumentError(argument) else doToHtmlString(argument)

  def doToHtmlString(value: String): String =
    s"""<span class="MacroCopyable MacroSecret">${MacroCopyable.field(value, maskedField)}${MacroCopyable.copyButton}$revealButton</span>"""

  // autocomplete off: a browser should not offer to remember a page's value as the reader's password.
  private val maskedField: String = " type=\"password\" autocomplete=\"off\""

  // After the note, so the copy button keeps the field just before it and the note just after.
  private val revealButton: String =
    """<button type="button" class="MacroSecretReveal" aria-label="Show" aria-pressed="false" onclick="var f=this.parentNode.querySelector('input'),shown=f.type==='password';f.type=shown?'text':'password';this.setAttribute('aria-pressed',shown);this.firstElementChild.className=shown?'far fa-eye-slash':'far fa-eye';"><i class="far fa-eye" aria-hidden="true"></i></button>"""

  /** What a value is replaced with where the source is quoted. Not its length: that is a clue. */
  val placeholder: String = "******"

  // The macro's argument is read as the macro extractor reads it: up to the first `)]]`.
  private val regexMacro: Regex = """\[\[Secret\((.*?)\)]]""".r

  /**
   * The source with every secret's value replaced by `placeholder`, both forms, for code that
   * quotes the source instead of drawing it -- search results. Line count and every other character
   * are kept, so a line number found in the result is a line number in the page.
   */
  def redact(content: String): String = {
    val withoutMacros = regexMacro.replaceAllIn(content, _ => Regex.quoteReplacement(s"[[Secret($placeholder)]]"))
    ExtractConvertInjectBackQuote.redactShortSecrets(withoutMacros, placeholder)
  }
}
