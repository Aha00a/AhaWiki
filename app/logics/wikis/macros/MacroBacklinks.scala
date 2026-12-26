package logics.wikis.macros

import logics.wikis.WikiSnippet
import logics.wikis.interpreters.InterpreterWiki
import models.ContextWikiPage
import models.tables.CalculatedLink
import models.tables.Site

import java.sql.Connection

object MacroBacklinks extends TraitMacro {
  override def isBlock: Boolean = true
  override def toHtmlString(argument: String)(implicit wikiContext: ContextWikiPage): String = {
    wikiContext.withConnection { implicit connection =>
      import com.aha00a.commons.Implicits._
      implicit val site: Site = wikiContext.site
      val markup = visibleLinksTo(wikiContext.name)
        .map(l => s" 1. ${WikiSnippet.pageLink(l.src, l.src + l.alias.toOption.map(v => s"($v)").getOrElse(""))}")
        .mkString("\n")
      markup
        .toOption
        .map(InterpreterWiki.toHtmlString)
        .getOrElse("")
    }
  }

  /**
   * The links into `name` whose two ends the reader may see: what this macro lists, and what
   * decides whether a page gets a Backlinks section at all (Wiki.getAhaMarkAdditionalInfo).
   * Until 2026-12-01 the section was decided by any link at all, so a page every one of whose
   * backlinks was closed to the reader had the heading and nothing under it -- which told the
   * reader that pages they may not read link here.
   */
  def visibleLinksTo(name: String)(implicit wikiContext: ContextWikiPage, connection: Connection, site: Site): List[CalculatedLink] =
    CalculatedLink.selectDst(name).filter(_.and(wikiContext.pageCanSee))
}
