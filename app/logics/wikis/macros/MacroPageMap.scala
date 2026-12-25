package logics.wikis.macros

import logics.DefaultPageLogic
import logics.ScreenLanguage
import logics.wikis.PageGroups
import models.ContextWikiPage
import models.tables.CalculatedLink

/**
 * The map of a wiki: its pages in the groups their links put them in (PageGroups), each group a
 * region of a colour, under the name of its most linked page. `public/js/AhaWiki.PageMap.js` lays
 * it out and draws it.
 *
 * Until 2026-12-26 it was the graph `#!Graph` draws, of every link there was: 7,878 names on
 * aha00a.com, half of them pages nobody had written, and seven lines in ten to a day. The owner asked
 * whether the page meant anything. For some hours that day it was the 150 most linked pages in the
 * same graph, which could be read and still did not say what the wiki is about; the owner did not
 * like it either, and chose this from a drawing of it. Wiki page MacroPageMap has the three.
 */
object MacroPageMap extends TraitMacro {
  /** A wiki with no more linked pages than this is drawn with all its groups, down to a pair. */
  val PagesDrawnWithSmallGroups = 300
  /** In a larger one a group has to have this many, or dozens of pairs lie around the map as crumbs. */
  val SmallestGroupOfLargeWiki = 5

  override def isBlock: Boolean = true
  override def toHtmlString(argument:String)(implicit wikiContext: ContextWikiPage): String = { wikiContext.withConnection { implicit connection =>
    import models.tables.Site
    implicit val site: Site = wikiContext.site
    val readable = wikiContext.setPageNameByPermission.filterNot(_.startsWith("."))
    views.html.macros.PageMap(of(CalculatedLink.selectAllButNotEmpty(), readable), ScreenLanguage.Language.current).toString()
  }}

  /**
   * What is drawn. `groups` hold the names, `links` the pairs of them that are linked, by their place
   * in the groups read one after another. `pages` is how many there were to choose from, and
   * `withoutDays` whether days were left out.
   */
  case class Drawn(groups: Seq[Seq[String]], links: Seq[(Int, Int)], pages: Int, withoutDays: Boolean) {
    lazy val size: Int = groups.map(_.size).sum

    def caption(language: ScreenLanguage.Language): String = {
      val shown =
        if (size == 0) ScreenLanguage.Text("서로 이어진 문서가 아직 없습니다.", "No pages are linked with each other yet.")
        else ScreenLanguage.Text(
          f"문서 $pages%,d개 가운데 서로 이어진 $size%,d개를, 많이 이어진 것끼리 무리 지어 그렸습니다.",
          f"$size%,d of $pages%,d pages: those linked with each other, in the groups their links put them in."
        )
      val left =
        if (withoutDays && size > 0) ScreenLanguage.Text(" 날짜 문서는 뺐습니다.", " Day, month and year pages are left out.")
        else ScreenLanguage.NoText
      shown(language) + left(language)
    }
  }

  /**
   * The map of the pages in `readable`. Names no page has are not on it. Neither are days, months and
   * years: every day links to its neighbours and to all that was done on it, and drawn, they were
   * most of the map and said nothing of what the wiki is about. A wiki whose only linked pages are days
   * is a diary, and is drawn by them.
   */
  def of(links: Seq[CalculatedLink], readable: Set[String]): Drawn = {
    val noDays = readable.filterNot(DefaultPageLogic.isCalendarPage)
    val drawn = among(links, noDays, withoutDays = true)
    if (drawn.size > 0) drawn else among(links, readable, withoutDays = false)
  }

  private def among(links: Seq[CalculatedLink], pages: Set[String], withoutDays: Boolean): Drawn = {
    val pairs = links.filter(l => !l.isIdentical && l.and(pages.contains)).map(l => if (l.src < l.dst) l.src -> l.dst else l.dst -> l.src).distinct
    val all = PageGroups.of(pairs)
    val smallest = if (all.map(_.size).sum <= PagesDrawnWithSmallGroups) 2 else SmallestGroupOfLargeWiki
    val groups = all.filter(_.size >= smallest)
    val place = groups.flatten.zipWithIndex.toMap
    Drawn(groups, pairs.collect { case (a, b) if place.contains(a) && place.contains(b) => place(a) -> place(b) }, pages.size, withoutDays)
  }
}
