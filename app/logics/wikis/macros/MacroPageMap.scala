package logics.wikis.macros

import logics.DefaultPageLogic
import logics.ScreenLanguage
import models.ContextWikiPage
import models.tables.CalculatedLink

/**
 * The map of a wiki: its pages, and the links between them, as one graph.
 *
 * All of them while there are few enough to read. Until 2026-12-26 it was always all of them, and on
 * aha00a.com that was 7,878 names and 13,726 lines: half the names were pages nobody had written, seven
 * lines in ten went to a day, and half a minute after it was opened the browser still drew it only
 * six times a second. The owner asked whether the page meant anything, and chose this over taking it
 * out: a larger wiki is shown by the pages most linked with each other. Wiki page MacroPageMap has
 * what was tried and the counts.
 */
object MacroPageMap extends TraitMacro {
  /**
   * How many names are still drawn as they are. The largest map seen to be readable whole had 236;
   * of the wikis on this server two are over this, with 396 names and 8,276.
   */
  val MaxNamesDrawnWhole = 300
  /** How many pages stand for a larger wiki. Drawn from aha00a.com's links, 150 could be read and 1,492 could not. */
  val PagesOfLargeWiki = 150

  override def isBlock: Boolean = true
  override def toHtmlString(argument:String)(implicit wikiContext: ContextWikiPage): String = { wikiContext.withConnection { implicit connection =>
    import models.tables.Site
    implicit val site: Site = wikiContext.site
    val links = CalculatedLink.selectAllButNotEmpty().filter(l => l.and(wikiContext.pageCanSee))
    val most = if (namesOf(links).size <= MaxNamesDrawnWhole) Seq.empty else mostLinked(links, wikiContext.setPageNameByPermission)
    // A wiki of nothing but days has no other page to be shown by, and is drawn whole.
    if (most.isEmpty) toGraph(links)
    else caption(namesOf(most).size, wikiContext.setPageNameByPermission.size, ScreenLanguage.Language.current) + toGraph(most)
  }}

  private def toGraph(links: Seq[CalculatedLink])(implicit wikiContext: ContextWikiPage): String =
    views.html.Wiki.graph(links.map(link => Array(link.src, link.dst)).toArray, enableWikiLink = true).toString()

  private def namesOf(links: Seq[CalculatedLink]): Set[String] = links.flatMap(l => Seq(l.src, l.dst)).toSet

  /**
   * The links between the pages that are linked with the most others, among the pages of `pages`
   * that are not a day, a month or a year: every day links to its neighbours and to what was done on
   * it, so days would be most of any list and say nothing of what the wiki is about. A page is
   * counted by how many other such pages it links to or is linked from, each once. One whose links
   * all go to pages that were not kept has no line to be drawn with, and is left out.
   */
  def mostLinked(links: Seq[CalculatedLink], pages: Set[String], limit: Int = PagesOfLargeWiki): Seq[CalculatedLink] = {
    val between = links.filter(l => !l.isIdentical && l.and(n => pages.contains(n) && !DefaultPageLogic.isCalendarPage(n)))
    val kept: Set[String] = between
      .flatMap(l => Seq(l.src -> l.dst, l.dst -> l.src))
      .groupMap(_._1)(_._2)
      .toSeq
      // The name too, so that pages with as many links are the same ones each time the page is drawn.
      .sortBy { case (name, linked) => (-linked.distinct.size, name) }
      .take(limit)
      .map(_._1)
      .toSet
    between.filter(_.and(kept.contains))
  }

  /** What the reader is looking at, since it is not everything: how many pages, of how many this reader may see. */
  def caption(shown: Int, all: Int, language: ScreenLanguage.Language): String = {
    val text = ScreenLanguage.Text(
      f"문서 $all%,d개 가운데 서로 많이 이어진 $shown%,d개입니다. 날짜 문서와 아직 없는 문서는 뺐습니다.",
      f"The $shown%,d pages most linked with each other, of $all%,d. Day, month and year pages are left out, and pages not written yet."
    )(language)
    s"<p>$text</p>"
  }
}
