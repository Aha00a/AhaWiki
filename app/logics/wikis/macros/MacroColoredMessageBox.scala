package logics.wikis.macros

import com.aha00a.commons.Implicits._
import models.ContextWikiPage

/**
 * A coloured box around a message: `[[Error(...)]]`, `[[Info(...)]]`, `[[Success(...)]]`, and the
 * boxes the engine draws for a macro or a block it cannot render.
 *
 * The message is text. Until 2026-12-01 it was HTML, so a page's own `[[Info(...)]]` put whatever
 * was in it on the page as markup, and so did every error box that quoted a page's text back --
 * the call of a macro that is not one, a block whose interpreter is not one, a page `[[Include]]`
 * could not find: anyone who could write a page could run a script in it. No box on the owner's
 * wikis held markup that day (8 boxes); the wiki page MacroSuccessMacroErrorMacroInfo shows text.
 *
 * `html` is for the two boxes the engine fills with its own HTML -- a line break, a list of links.
 */
trait MacroColoredMessageBox extends TraitMacro {
  val cls: String

  override def toHtmlString(argument: String)(implicit wikiContext: ContextWikiPage): String = html(argument.escapeHtml())

  def html(body: String): String = s"""<div class="$cls">$body</div>"""
}
