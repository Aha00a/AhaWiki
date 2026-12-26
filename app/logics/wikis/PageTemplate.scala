package logics.wikis

import models.ContextWikiPage

import java.time.LocalDate

/**
 * Pages named `Template:<Something>` are templates: the text a new page can start from.
 *
 * Nothing about them is special to the wiki otherwise — they are ordinary pages, with the ordinary
 * permissions and history, written in AhaMark. That is the point of keeping them as pages: a
 * template is edited, reviewed and linked like any other, and a wiki that wants none simply has no
 * such page.
 *
 * Creating from one is `?action=edit&template=Template:Person` on the page being created, and the
 * not-found page lists the templates a reader may use.
 */
object PageTemplate {
  val Prefix = "Template:"

  def isTemplate(name: String): Boolean = name.startsWith(Prefix) && name.length > Prefix.length

  /** What the template is called in a list: its name without the prefix. */
  def label(name: String): String = name.stripPrefix(Prefix)

  /**
   * The template's text for a new page called `pageName`.
   *
   * Two tokens are filled in: `{{PageName}}` and `{{Date}}` (an ISO date). They are the only ones,
   * and they are filled once, when the page is created. A `{{name}}` that is not one of them is left
   * alone, because it may be a variable the new page means to use ([Variable]); a template that
   * filled every `{{...}}` would break those silently.
   *
   * The name goes in as text, its markup taken out (WikiSnippet.asLiteralText), since it is whatever
   * the address held.
   */
  def fill(template: String, pageName: String, today: LocalDate): String =
    fillDate(template.replace(PageNameToken, WikiSnippet.asLiteralText(pageName)), today)

  private val PageNameToken = "{{PageName}}"
  private def fillDate(template: String, today: LocalDate): String = template.replace("{{Date}}", today.toString)

  /**
   * What the editor of a new page called `pageName` opens with, from `template`: `fill`, but with the
   * name left out, the token standing where it was, when filling it in would put out HTML as written
   * (RawHtml) that the template does not. The name is what an address held, and the editor draws the
   * preview of what it opens with by itself. `[[{{PageName}}(<img src=x onerror=...>)]]` puts out
   * nothing until a page is called `Html`, so anyone who may write a page may save it as a template;
   * and a name that stands inside a template's own HTML is HTML there. It is left out too when either
   * is too much to draw (RenderLimit), which tells nothing.
   */
  def start(template: String, pageName: String)(implicit wikiContext: ContextWikiPage): String = {
    val today = wikiContext.localDateNow
    val filled = fill(template, pageName, today)
    val isMarkup = pageName.exists(c => "<>&\"'".indexOf(c) >= 0)
    val isSafe = RenderLimit.within {
      val own = RawHtml.written(template)
      RawHtml.written(filled) == own.map { case (kind, source) => kind -> fill(source, pageName, today) } &&
        !(isMarkup && own.exists(_._2.contains(PageNameToken)))
    }(_ => false)
    if (isSafe) filled else fillDate(template, today)
  }
}
