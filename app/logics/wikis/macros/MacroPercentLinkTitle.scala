package logics.wikis.macros

import logics.wikis.PageNameUrl
import com.aha00a.commons.Implicits._
import models.ContextWikiPage
import models.tables.Site

import scala.util.matching.Regex

object MacroPercentLinkTitle extends TraitMacro {
  /**
   * The link is everything between the first comma and the last `, "title"`, so a page name may
   * hold commas. MacroSimilarPages writes the name in unquoted, and until 2026-11-04 the link
   * stopped at its first comma: `사랑따윈 필요없어, 여름` turned every similar-pages list that
   * held it into an Argument Error. The title is quoted and holds no quote, which is what keeps
   * the last `, "` unambiguous.
   */
  val regex: Regex = """([^,\s]+),\s*(.+?),\s*"([^"]*)"""".r

  override def toHtmlString(argument: String)(implicit wikiContext: ContextWikiPage): String =
    render(argument, link => resolveLink(link)).getOrElse(argumentError(argument))

  /**
   * The same drawing from values rather than from a macro's argument, for a caller that holds a
   * page name and must not have it read as markup: MacroSimilarPages, whose names come from
   * sister wikis too (HtmlPlaceholders says what a name could do). The link is resolved as the
   * macro resolves it -- a page of this name on this wiki first, then `Abbr:Name`.
   */
  def toHtmlString(ratio: Double, link: String, title: String)(implicit wikiContext: ContextWikiPage): String =
    draw(ratio, resolveLink(link), title)

  private[macros] def toHtmlString(argument: String, pageNames: Set[String], sites: Seq[Site]): String =
    render(argument, link => resolveLink(link, pageNames, sites)).getOrElse(macroCall(argument).escapeHtml())

  /**
   * None when the argument is not `ratio, link, "title"`. Until 2026-09-12 that case was missing:
   * the match threw, nothing caught it, and the whole page answered 500.
   */
  private def render(argument: String, resolve: String => ResolvedLink): Option[String] = argument match {
    case regex(percent, link, title) => Some(draw(percent.toDoubleOrZero, resolve(link), title))
    case _ => None
  }

  private def draw(ratio: Double, resolvedLink: ResolvedLink, title: String): String = {
    val percentString = "%2.2f".format(ratio * 100) + "%"
    s"""<a href="${resolvedLink.href.escapeHtmlAttribute()}"${targetAttributes(resolvedLink.external)}><span class="percentTotal">
       |        <span class="percentBar" style="width: ${percentString.escapeHtmlAttribute()}"></span>
       |        <span class="percentLabel">${percentString.escapeHtml()}</span>
       |    </span>${resolvedLink.displayLink.escapeHtml()}</a>
       |    <span>${title.escapeHtml()}</span>""".stripMargin
  }

  private val twinLinkRegex: Regex = """([^:]+):(.+)""".r

  private[macros] case class ResolvedLink(href: String, displayLink: String, external: Boolean)

  private def resolveLink(link: String)(implicit wikiContext: ContextWikiPage): ResolvedLink =
    resolveLink(link, wikiContext.setPageName, () => logics.AhaWikiCacheMemoryDomainSite.getSites()(wikiContext.databaseHeldFirst))

  private[macros] def resolveLink(link: String, pageNames: Set[String], sites: Seq[Site]): ResolvedLink = {
    resolveLink(link, pageNames, () => sites)
  }

  private def resolveLink(link: String, pageNames: Set[String], sites: () => Seq[Site]): ResolvedLink = {
    if (pageNames.contains(link)) {
      local(link)
    } else {
      link match {
        case twinLinkRegex(abbr, pageName) =>
          val targetSite = sites().find(site => site.abbr == abbr && site.mainDomain.nonEmpty)

          targetSite
            .map(site => ResolvedLink(s"https://${site.mainDomain}/w/${encodePageName(pageName)}", link, external = true))
            .getOrElse(local(link))
        case _ =>
          local(link)
      }
    }
  }

  /**
   * A page of this wiki, by its name. The route takes the name escaped, as its parameter says and
   * as every other caller that holds a name gives it (PageNameUrl). Until 2026-12-25 it was given
   * the name as written, so the link went out as `/w/Dev Page`: a `?` in the name began a query and
   * the link went to another page, and a client that asks for an address as it finds it sent the
   * name's Korean unescaped and was refused (wiki page Dev Logs, «2026-12-25 에 나온 것»).
   */
  private def local(link: String): ResolvedLink =
    ResolvedLink(controllers.routes.Wiki.view(PageNameUrl.encode(link)).url, link, external = false)

  private[macros] def targetAttributes(external: Boolean): String =
    if (external) """ target="_blank" rel="noopener"""" else ""

  private def encodePageName(pageName: String): String =
    PageNameUrl.encode(pageName)
}
