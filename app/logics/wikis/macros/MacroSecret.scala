package logics.wikis.macros

import logics.wikis.RenderLimit.LimitedPattern
import logics.wikis.{ExtractConvertInjectBackQuote, ExtractConvertInjectVariable, RenderLimit}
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
 *     value is an input's value, which is not text. A Copyable's value is made text there, and a
 *     Secret is taken out before that (TraitInterpreter.toText).
 *   - Search results, on the page and through the API: they quote the page's source, so the value
 *     is replaced there by `redact` before any line or snippet is cut out -- read as rendering reads
 *     it, and with the #!var line a value comes from when a Secret takes it from a variable.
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
  private val regexMacro: Regex = """\[\[Secret\((.*?)\)]]""".limited

  // A #!var directive -- at the head of a page, of a [[[block]]] (the line the [[[ opens included)
  // or of a #!Paper or #!Slide chunk -- with the name in group 2 and the value, which runs to the end
  // of the line as PageContent.variables reads it, in group 3. One written anywhere else in a line is
  // matched too: a page shows that line as it is, so hiding its value in search results costs nothing.
  private val regexVariableDirective: Regex = """(?m)^((?:[^\n]*?\[\[\[)?[ \t]*#!var[ \t]+(\S+)[ \t]+)([^\r\n]+)""".limited

  /**
   * The source with every secret's value replaced by `placeholder`, for code that quotes the source
   * instead of drawing it -- search results. Line count and every other character are kept, so a
   * line number found in the result is a line number in the page.
   *
   * Read in the order rendering reads (InterpreterWiki): short forms first, then macros. Rendering
   * pulls backticks before it reads macros, so a macro whose argument holds two backticks gives them
   * to a span that ends past the macro, and a short form after it opens where that span closes. Until
   * 2026-12-01 the macros were replaced first, which moved the pairing: in
   * `[[Secret(a``b)]] c``s``x```, rendering draws x as a Secret and the search result showed it.
   *
   * A value can also reach a Secret through a variable, `#!var pw x` with `[[Secret({{pw}})]]`.
   * Variables are applied before macros are read, so the page draws x masked -- and the #!var line
   * that holds x is source a search result quotes. The value of every variable a Secret names is
   * replaced on its directive too. A short form takes no variable: its backticks are pulled before
   * variables are applied, so `s``{{pw}}``` draws the braces and there is nothing to hide.
   *
   * Of a text that is too much to read (RenderLimit) nothing is left: a secret may be anywhere in it.
   */
  def redact(content: String): String = RenderLimit.each {
    val shortFormsRedacted = ExtractConvertInjectBackQuote.redactShortSecrets(content, placeholder)
    val redacted = regexMacro.replaceAllIn(shortFormsRedacted, _ => Regex.quoteReplacement(s"[[Secret($placeholder)]]"))
    val names = variablesNamedIn(content)
    if (names.isEmpty) redacted
    else regexVariableDirective.replaceAllIn(redacted, m =>
      Regex.quoteReplacement(if (names.contains(m.group(2))) m.group(1) + placeholder else m.matched))
  }(_ => "")

  // The variables a Secret's argument uses. Read off the source as written, before any redaction: a
  // name is all this needs, and one found in a macro rendering would not draw only hides one more value.
  private def variablesNamedIn(content: String): Set[String] =
    regexMacro.findAllMatchIn(content)
      .flatMap(m => ExtractConvertInjectVariable.uses(m.group(1)).map(_.name))
      .toSet
}
