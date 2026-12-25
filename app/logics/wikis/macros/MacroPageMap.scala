package logics.wikis.macros

import logics.DefaultPageLogic
import logics.ScreenLanguage
import logics.ScreenLanguage.Text
import logics.wikis.PageGroups
import logics.wikis.interpreters.ahaMark.AhaMarkLink
import models.ContextWikiPage
import models.tables.CalculatedCosineSimilarity
import models.tables.CalculatedLink
import models.tables.CalculatedSchemaOrg
import play.api.libs.json.JsValue
import play.api.libs.json.Json

import java.util.Locale

/**
 * The map of a wiki: its pages in the groups their ties put them in (PageGroups), each group a
 * region of a colour under a name. `public/js/AhaWiki.PageMap.js` lays it out and draws it.
 *
 * Two pages are tied by a link, and by what their `#!Schema` says alike: the same director, actor,
 * author, series or company. How much they are tied is a matter of the company they keep and of
 * their texts (`weigh`). A redirect is no page of its own here: what links to it links to the page it
 * goes to. Films and series are put together by the country they are from (`byCountry`).
 *
 * Until 2026-12-26 it was the graph `#!Graph` draws, of every link there was: 7,878 names on
 * aha00a.com, half of them pages nobody had written, and seven lines in ten to a day. The owner asked
 * whether the page meant anything, and chose this from a drawing of it. Its first day it went by links
 * alone, and more than half of the wiki's films were not on it, since films are tied by their
 * people; 84 redirects were, each beside its page. Later that day the owner did not like the groups:
 * every link counted the same, and one from a list was enough to put fantasy novels with computer
 * science. Wiki page MacroPageMap has the steps and the counts.
 */
object MacroPageMap extends TraitMacro {
  /** A wiki with no more tied pages than this is drawn with all its groups, down to a pair, as large as they come. */
  val PagesOfSmallWiki = 300
  /** In a larger one a group has to have this many, or dozens of pairs lie around the map as crumbs. */
  val SmallestGroupOfLargeWiki = 5
  /** And there the groups are cut finer (PageGroups.of): at 1, aha00a.com's programming was one region of 412 pages. */
  val FinenessOfLargeWiki = 2.2

  /** What two pages are tied by when their `#!Schema` says the same of it. */
  val TyingProperties: Seq[String] = Seq("director", "actor", "author", "creator", "producer", "productionCompany", "isPartOf", "partOfSeries", "isBasedOn")
  /** A value more pages have than this ties none of them: that a large studio made two films says little of either. */
  val MostPagesOfTyingValue = 12

  /** The classes of a work that is put with the others of its country. */
  val ClassesByCountry: Set[String] = Set("Movie", "MovieSeries", "TVSeries", "TVSeason", "TVEpisode")

  override def isBlock: Boolean = true
  override def toHtmlString(argument:String)(implicit wikiContext: ContextWikiPage): String = { wikiContext.withConnection { implicit connection =>
    import models.tables.Site
    implicit val site: Site = wikiContext.site
    val drawn = of(
      CalculatedLink.selectAllButNotEmpty(),
      CalculatedSchemaOrg.selectFacts(TyingProperties :+ CountryProperty, Seq.empty),
      CalculatedSchemaOrg.selectPageClasses(Seq.empty),
      CalculatedCosineSimilarity.selectPairs(),
      wikiContext.setPageNameByPermission.filterNot(_.startsWith("."))
    )
    views.html.macros.PageMap(drawn, ScreenLanguage.Language.current).toString()
  }}

  private val CountryProperty = "countryOfOrigin"

  /**
   * One group of the map. Its first page gives it its name; `kind`, when there is one, is said before
   * it: what most of the pages are, where no one page is what the rest are about. A region with a
   * `title` goes by that and by no page.
   */
  case class Region(pages: Seq[String], kind: Option[Text] = None, title: Option[Text] = None)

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

    /** What `AhaWiki.PageMap.js` reads. A region without a kind or a title has an empty one. */
    def toJson(language: ScreenLanguage.Language): JsValue = Json.obj(
      "groups" -> regions.map(_.pages),
      "kinds" -> regions.map(_.kind.map(_(language)).getOrElse("")),
      "titles" -> regions.map(_.title.map(_(language)).getOrElse("")),
      "links" -> links.map { case (a, b) => Seq(a, b) },
      "shared" -> shared,
      "weights" -> weights,
    )
  }

  /**
   * The map of the pages in `readable`, from the wiki's links, its facts as `(page, property, value)`,
   * its classes as `(page, class)` and how alike its pages' texts are. Names no page has are not on it. Neither are days, months and
   * years: every day links to its neighbours and to all that was done on it, and drawn, they were
   * most of the map and said nothing of what the wiki is about. A wiki whose only tied pages are days
   * is a diary, and is drawn by them.
   */
  def of(
    links: Seq[CalculatedLink],
    facts: Seq[(String, String, String)],
    classes: Seq[(String, String)],
    alike: Seq[((String, String), Double)],
    readable: Set[String]
  ): Drawn = {
    // A redirect the reader may not read is not followed: where it goes would be told by the map.
    val redirects = CalculatedLink.redirectsIn(links).filter { case (from, _) => readable.contains(from) }
    val pages = readable.filterNot(redirects.contains)
    val followed = links.map(l => endOf(l.src, redirects) -> endOf(l.dst, redirects)).distinct
    val noDays = pages.filterNot(DefaultPageLogic.isCalendarPage)
    val drawn = among(followed, facts, classes, alike, noDays, withoutDays = true)
    if (drawn.size > 0) drawn else among(followed, facts, classes, alike, pages, withoutDays = false)
  }

  /** The page a name comes to after its redirects; one that goes round in a ring comes to one of the ring. */
  @scala.annotation.tailrec
  private def endOf(name: String, redirects: Map[String, String], passed: Set[String] = Set.empty): String =
    redirects.get(name) match {
      case Some(next) if !passed.contains(name) => endOf(next, redirects, passed + name)
      case _ => name
    }

  private def among(
    followed: Seq[(String, String)],
    facts: Seq[(String, String, String)],
    classes: Seq[(String, String)],
    alike: Seq[((String, String), Double)],
    pages: Set[String],
    withoutDays: Boolean
  ): Drawn = {
    val directed = followed.filter { case (from, to) => from != to && pages.contains(from) && pages.contains(to) }
    val linked: Set[(String, String)] = directed.map(inOrder).toSet
    val sharing: Seq[Seq[String]] = facts
      .collect { case (page, property, value) if property != CountryProperty && pages.contains(page) => value -> page }
      .distinct.groupMap(_._1)(_._2).values
      .filter(having => having.size > 1 && having.size <= MostPagesOfTyingValue)
      .map(_.sorted).toSeq.sortBy(_.mkString("\n"))
    // A link counts one, and so does each page's share in a value it has in common with others, however
    // many they are: twelve films of one actor are not twelve times as close as two.
    val shares = sharing.flatMap(having => having.combinations(2).map { case Seq(a, b) => (a, b) -> 1d / (having.size - 1) })
    val ties = weigh((linked.toSeq.map(_ -> 1d) ++ shares).groupMapReduce(_._1)(_._2)(_ + _), alike)

    val isSmall = ties.keysIterator.flatMap { case (a, b) => Seq(a, b) }.toSet.size <= PagesOfSmallWiki
    val classOf = classes.filter(_._2 != "Rating").groupMap(_._1)(_._2)
    val sharedOf = sharing.flatten.groupMapReduce(identity)(_ => 1)(_ + _)
    val (groups, countries) = byCountry(PageGroups.of(ties, if (isSmall) 1 else FinenessOfLargeWiki), ties, directed, facts, classOf, pages)
    val smallest = if (isSmall) 2 else SmallestGroupOfLargeWiki
    val regions = (
      groups.map(group => toRegion(group, directed, sharedOf, classOf)) ++
        countries.map { case (country, group) => Region(toRegion(group, directed, sharedOf, Map.empty).pages, title = Some(titleOf(country))) }
    ).filter(_.pages.size >= smallest).sortBy(region => (-region.pages.size, region.pages.head))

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

  // What a tie is worth when nothing speaks for it, and how much a likeness of text counts beside the
  // company two pages keep. Tried on aha00a.com: with every tie worth the same its groups held what
  // one link from a list had brought together, and with likeness alone, tying pages that have no link,
  // a comic came to stand with bar codes.
  private val WorthOfBareTie = 0.03
  private val WorthOfLikeness = 3d

  /**
   * How much each two pages are tied: little by itself, more the more of their neighbours are the
   * same and the more alike their texts are. A page such as a list of things to do links to all
   * sorts, and those have neither in common.
   */
  private def weigh(ties: Map[(String, String), Double], alike: Seq[((String, String), Double)]): Map[(String, String), Double] = {
    val neighbours = ties.keysIterator.flatMap { case (a, b) => Seq(a -> b, b -> a) }.toSeq.groupMap(_._1)(_._2).view.mapValues(_.toSet).toMap
    val likeness = alike.iterator.map { case (pair, similarity) => inOrder(pair) -> similarity }.filter { case (pair, _) => ties.contains(pair) }.toMap
    ties.map { case (pair @ (a, b), count) =>
      val (few, many) = if (neighbours(a).size < neighbours(b).size) (neighbours(a), neighbours(b)) else (neighbours(b), neighbours(a))
      // Of the neighbours the one with fewer has besides the other.
      val company = few.count(many.contains).toDouble / ((few.size - 1) max 1)
      pair -> count * (WorthOfBareTie + company + WorthOfLikeness * likeness.getOrElse(pair, 0d))
    }
  }

  /** A page of a group this large that is linked with this much of it, and linked to, keeps the group together. */
  private val SmallestGroupOfHub = 10
  private val ShareOfKeeper = 0.5

  /**
   * The groups with the films and series taken out of them, and those by country. By their people
   * alone the Korean films of aha00a.com fell into eight groups that meant nothing to a reader; by
   * country there is a name for them. A country with fewer than `SmallestGroupOfLargeWiki` works is left
   * out of it, and so is a group with a page at its middle, as Marvel's films have. A page that is no
   * such work -- the book a film is made from, the page that tells three of a name apart -- goes along
   * when at least half of what ties it is to one country's works.
   */
  private def byCountry(
    groups: Seq[Seq[String]],
    ties: Map[(String, String), Double],
    directed: Seq[(String, String)],
    facts: Seq[(String, String, String)],
    classOf: Map[String, Seq[String]],
    pages: Set[String]
  ): (Seq[Seq[String]], Seq[(String, Seq[String])]) = {
    val of = facts
      .collect { case (page, CountryProperty, country) if pages.contains(page) && classOf.getOrElse(page, Seq.empty).exists(ClassesByCountry.contains) => page -> country }
      .groupMap(_._1)(_._2)
    val works = of.values.flatten.groupMapReduce(identity)(_ => 1)(_ + _)
    // A work of two countries is with the one that has more here.
    val countryOf = of.view.mapValues(_.minBy(country => (-works(country), country))).toMap
    val counted = countryOf.values.groupMapReduce(identity)(_ => 1)(_ + _).filter(_._2 >= SmallestGroupOfLargeWiki)
    if (counted.isEmpty) return (groups, Seq.empty)

    val linkedTo = directed.groupMapReduce(_._2)(_ => 1)(_ + _)
    val neighbours = directed.flatMap { case (a, b) => Seq(a -> b, b -> a) }.groupMap(_._1)(_._2).view.mapValues(_.toSet).toMap
    val kept = groups.filter { group =>
      group.size >= SmallestGroupOfHub && group.exists(page => linkedTo.getOrElse(page, 0) > 1 && neighbours.get(page).exists(linked => group.count(linked.contains) >= group.size * ShareOfKeeper))
    }.flatten.toSet
    var placed: Map[String, String] = countryOf.filter { case (page, country) => counted.contains(country) && !kept.contains(page) }

    val tiedWith = ties.toSeq.flatMap { case ((a, b), weight) => Seq(a -> (b, weight), b -> (a, weight)) }.groupMap(_._1)(_._2)
    // Twice: a page that tells names apart is tied to the comic, and the comic to the film.
    (1 to 2).foreach { _ =>
      placed = placed ++ tiedWith.iterator.filterNot { case (page, _) => placed.contains(page) || kept.contains(page) || countryOf.contains(page) }.flatMap { case (page, tied) =>
        val all = tied.map(_._2).sum
        tied.flatMap { case (other, weight) => placed.get(other).map(_ -> weight) }.groupMapReduce(_._1)(_._2)(_ + _).toSeq
          .sorted.find { case (_, weight) => weight >= all / 2 - 1e-9 }.map { case (country, _) => page -> country }
      }
    }
    (groups.map(_.filterNot(placed.contains)).filter(_.nonEmpty), placed.toSeq.groupMap(_._2)(_._1).toSeq.sortBy(_._1).map { case (country, group) => country -> group.sorted })
  }

  private def titleOf(country: String): Text = {
    def called(language: Locale): String = if (AhaMarkLink.isIso3166Alpha2(country)) new Locale("", country).getDisplayCountry(language) else country
    val korean = Map("KR" -> "한국", "HK" -> "홍콩", "MO" -> "마카오").getOrElse(country, called(Locale.KOREAN))
    Text(s"$korean 영화·드라마", s"Films and series, ${called(Locale.ENGLISH)}")
  }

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
