package logics.wikis.macros

import logics.DefaultPageLogic
import logics.ScreenLanguage
import logics.ScreenLanguage.Text
import logics.wikis.PageGroups
import models.ContextWikiPage
import models.tables.CalculatedLink
import models.tables.CalculatedSchemaOrg
import play.api.libs.json.JsValue
import play.api.libs.json.Json

/**
 * The map of a wiki: its pages in the groups their ties put them in (PageGroups), each group a
 * region of a colour under a name. `public/js/AhaWiki.PageMap.js` lays it out and draws it.
 *
 * Two pages are tied by a link, and by what their `#!Schema` says alike: the same director, actor,
 * author, series or company. A redirect is no page of its own here: what links to it links to the
 * page it goes to.
 *
 * Until 2026-12-26 it was the graph `#!Graph` draws, of every link there was: 7,878 names on
 * aha00a.com, half of them pages nobody had written, and seven lines in ten to a day. The owner asked
 * whether the page meant anything, and chose this from a drawing of it. Its first day it went by links
 * alone, and more than half of the wiki's films were not on it, since films are tied by their
 * people; 84 redirects were, each beside its page. Wiki page MacroPageMap has the steps and the counts.
 */
object MacroPageMap extends TraitMacro {
  /** A wiki with no more tied pages than this is drawn with all its groups, down to a pair, as large as they come. */
  val PagesOfSmallWiki = 300
  /** In a larger one a group has to have this many, or dozens of pairs lie around the map as crumbs. */
  val SmallestGroupOfLargeWiki = 5
  /** And there the groups are cut finer (PageGroups.of): at 1, aha00a.com's programming was one region of 412 pages. */
  val FinenessOfLargeWiki = 1.6

  /** What two pages are tied by when their `#!Schema` says the same of it. */
  val TyingProperties: Seq[String] = Seq("director", "actor", "author", "creator", "producer", "productionCompany", "isPartOf", "partOfSeries", "isBasedOn")
  /** A value more pages have than this ties none of them: that a large studio made two films says little of either. */
  val MostPagesOfTyingValue = 12

  override def isBlock: Boolean = true
  override def toHtmlString(argument:String)(implicit wikiContext: ContextWikiPage): String = { wikiContext.withConnection { implicit connection =>
    import models.tables.Site
    implicit val site: Site = wikiContext.site
    val drawn = of(
      CalculatedLink.selectAllButNotEmpty(),
      CalculatedSchemaOrg.selectFacts(TyingProperties, Seq.empty),
      CalculatedSchemaOrg.selectPageClasses(Seq.empty),
      wikiContext.setPageNameByPermission.filterNot(_.startsWith("."))
    )
    views.html.macros.PageMap(drawn, ScreenLanguage.Language.current).toString()
  }}

  /**
   * One group of the map. Its first page gives it its name; `kind`, when there is one, is said before
   * it: what most of the pages are, where no one page is what the rest are about.
   */
  case class Region(pages: Seq[String], kind: Option[Text])

  /**
   * What is drawn. Pages are named in `regions` and elsewhere told by their place in them, read one
   * after another: `links` are pairs of pages, `shared` the pages that have a value in common, and
   * `weights` each page's links and shared values, counted. `pages` is how many there were to choose
   * from, and `withoutDays` whether days were left out.
   */
  case class Drawn(regions: Seq[Region], links: Seq[(Int, Int)], shared: Seq[Seq[Int]], weights: Seq[Int], pages: Int, withoutDays: Boolean) {
    lazy val size: Int = regions.map(_.pages.size).sum

    def caption(language: ScreenLanguage.Language): String =
      if (size == 0) Text("서로 이어진 문서가 아직 없습니다.", "No pages are tied to each other yet.")(language)
      else Seq(
        Some(Text(
          f"문서 $pages%,d개 가운데 서로 이어진 $size%,d개를, 많이 이어진 것끼리 무리 지어 그렸습니다.",
          f"$size%,d of $pages%,d pages: those tied to each other, in the groups their ties put them in."
        )),
        if (shared.nonEmpty) Some(Text("감독·배우·시리즈가 같은 작품도 이어진 것으로 봤습니다.", "Works that share a director, an actor or a series are tied too.")) else None,
        if (withoutDays) Some(Text("날짜 문서는 뺐습니다.", "Day, month and year pages are left out.")) else None
      ).flatten.map(_(language)).mkString(" ")

    /** What `AhaWiki.PageMap.js` reads. A region without a kind has an empty one. */
    def toJson(language: ScreenLanguage.Language): JsValue = Json.obj(
      "groups" -> regions.map(_.pages),
      "kinds" -> regions.map(_.kind.map(_(language)).getOrElse("")),
      "links" -> links.map { case (a, b) => Seq(a, b) },
      "shared" -> shared,
      "weights" -> weights,
    )
  }

  /**
   * The map of the pages in `readable`, from the wiki's links, its facts as `(page, property, value)`
   * and its classes as `(page, class)`. Names no page has are not on it. Neither are days, months and
   * years: every day links to its neighbours and to all that was done on it, and drawn, they were
   * most of the map and said nothing of what the wiki is about. A wiki whose only tied pages are days
   * is a diary, and is drawn by them.
   */
  def of(links: Seq[CalculatedLink], facts: Seq[(String, String, String)], classes: Seq[(String, String)], readable: Set[String]): Drawn = {
    // A redirect the reader may not read is not followed: where it goes would be told by the map.
    val redirects = CalculatedLink.redirectsIn(links).filter { case (from, _) => readable.contains(from) }
    val pages = readable.filterNot(redirects.contains)
    val followed = links.map(l => endOf(l.src, redirects) -> endOf(l.dst, redirects)).distinct
    val noDays = pages.filterNot(DefaultPageLogic.isCalendarPage)
    val drawn = among(followed, facts, classes, noDays, withoutDays = true)
    if (drawn.size > 0) drawn else among(followed, facts, classes, pages, withoutDays = false)
  }

  /** The page a name comes to after its redirects; one that goes round in a ring comes to one of the ring. */
  @scala.annotation.tailrec
  private def endOf(name: String, redirects: Map[String, String], passed: Set[String] = Set.empty): String =
    redirects.get(name) match {
      case Some(next) if !passed.contains(name) => endOf(next, redirects, passed + name)
      case _ => name
    }

  private def among(followed: Seq[(String, String)], facts: Seq[(String, String, String)], classes: Seq[(String, String)], pages: Set[String], withoutDays: Boolean): Drawn = {
    val directed = followed.filter { case (from, to) => from != to && pages.contains(from) && pages.contains(to) }
    val linked: Set[(String, String)] = directed.map(inOrder).toSet
    val sharing: Seq[Seq[String]] = facts
      .collect { case (page, _, value) if pages.contains(page) => value -> page }
      .distinct.groupMap(_._1)(_._2).values
      .filter(having => having.size > 1 && having.size <= MostPagesOfTyingValue)
      .map(_.sorted).toSeq.sortBy(_.mkString("\n"))
    // A link weighs one, and so does each page's share in a value it has in common with others, however
    // many they are: twelve films of one actor are not twelve times as close as two.
    val shares = sharing.flatMap(having => having.combinations(2).map { case Seq(a, b) => (a, b) -> 1d / (having.size - 1) })
    val ties = (linked.toSeq.map(_ -> 1d) ++ shares).groupMapReduce(_._1)(_._2)(_ + _)

    val isSmall = ties.keysIterator.flatMap { case (a, b) => Seq(a, b) }.toSet.size <= PagesOfSmallWiki
    val groups = PageGroups.of(ties, if (isSmall) 1 else FinenessOfLargeWiki).filter(_.size >= (if (isSmall) 2 else SmallestGroupOfLargeWiki))
    val classOf = classes.filter(_._2 != "Rating").groupMap(_._1)(_._2)
    val sharedOf = sharing.flatten.groupMapReduce(identity)(_ => 1)(_ + _)
    val regions = groups.map(group => toRegion(group, directed, sharedOf, classOf))

    val place = regions.flatMap(_.pages).zipWithIndex.toMap
    val drawnLinks = linked.toSeq.sorted.collect { case (a, b) if place.contains(a) && place.contains(b) => place(a) -> place(b) }
    val linksOf = drawnLinks.flatMap { case (a, b) => Seq(a, b) }.groupMapReduce(identity)(_ => 1)(_ + _)
    Drawn(
      regions,
      drawnLinks,
      sharing.map(_.flatMap(place.get)).filter(_.size > 1).distinct,
      regions.flatMap(_.pages).zipWithIndex.map { case (page, i) => linksOf.getOrElse(i, 0) + sharedOf.getOrElse(page, 0) },
      pages.size,
      withoutDays
    )
  }

  private def inOrder(pair: (String, String)): (String, String) = if (pair._1 < pair._2) pair else pair.swap

  /** In what a region is of, a page's class is worth naming when two in five of its pages have it. */
  private val ShareOfKind = 0.4
  /** A page linked with a quarter of its region is what the region is about. */
  private val ShareOfHub = 0.25

  /**
   * A group with its naming page first and the rest by how much they are tied. The page most linked
   * names it, but one that only lists others and is linked from none does not: the page of this
   * wiki's schema conventions, which links to 72 films, stood over the films. Where no page is
   * linked with much of the group, and its pages are mostly of one class, the class is said, with
   * the most tied page as the example.
   */
  private def toRegion(group: Seq[String], directed: Seq[(String, String)], sharedOf: Map[String, Int], classOf: Map[String, Seq[String]]): Region = {
    val inside = group.toSet
    val within = directed.filter { case (from, to) => inside.contains(from) && inside.contains(to) }
    val linkedFrom = within.groupMapReduce(_._2)(_ => 1)(_ + _)
    val linkedWith = within.map(inOrder).distinct.flatMap { case (a, b) => Seq(a, b) }.groupMapReduce(identity)(_ => 1)(_ + _)
    def links(page: String): Int = linkedWith.getOrElse(page, 0)
    def tied(page: String): Int = links(page) + sharedOf.getOrElse(page, 0)
    // Four for each link to it, up to all it has. And one: a list nobody links to is no less a name
    // than one of the pages on it that has nothing else.
    def standing(page: String): Int = links(page) min (4 * linkedFrom.getOrElse(page, 0) + 1)

    val byTies = group.sortBy(page => (-tied(page), page))
    val most = group.minBy(page => (-standing(page), -tied(page), page))
    val kind = group.flatMap(page => classOf.getOrElse(page, Seq.empty)).groupMapReduce(identity)(_ => 1)(_ + _).toSeq
      .sortBy { case (cls, count) => (-count, cls) }.headOption
      .collect { case (cls, count) if count >= group.size * ShareOfKind && links(most) < group.size * ShareOfHub => nameOfKind(cls) }
    val first = if (kind.isDefined) byTies.head else most
    Region(first +: byTies.filterNot(_ == first), kind)
  }

  /** What a class of page is called over a region. One not here goes by its own name. */
  private def nameOfKind(cls: String): Text = kinds.getOrElse(cls, Text(cls, cls))
  private val kinds: Map[String, Text] = Map(
    "Movie" -> Text("영화", "Films"),
    "TVSeries" -> Text("드라마", "TV series"),
    "Book" -> Text("책", "Books"),
    "BookSeries" -> Text("책", "Books"),
    "ComicSeries" -> Text("만화", "Comics"),
    "Person" -> Text("사람", "People"),
    "Restaurant" -> Text("식당", "Restaurants"),
    "SoftwareApplication" -> Text("소프트웨어", "Software"),
    "Article" -> Text("글", "Articles"),
  )
}
