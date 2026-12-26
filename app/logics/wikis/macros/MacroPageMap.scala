package logics.wikis.macros

import logics.DefaultPageLogic
import logics.ScreenLanguage
import logics.ScreenLanguage.Text
import logics.wikis.PageGroups
import logics.wikis.PageRating
import logics.wikis.interpreters.ahaMark.AhaMarkLink
import models.ContextWikiPage
import models.tables.CalculatedCosineSimilarity
import models.tables.CalculatedLink
import models.tables.CalculatedSchemaOrg
import play.api.libs.json.JsValue
import play.api.libs.json.Json

import java.util.Locale
import scala.collection.mutable

/**
 * The map of a wiki: its pages in the groups their ties put them in (PageGroups), each group a
 * region of a colour under a name. `public/js/AhaWiki.PageMap.js` lays it out and draws it.
 *
 * Two pages are tied by a link, and by what their `#!Schema` says alike: the same director, actor,
 * author, series or company. How much they are tied is a matter of the company they keep and of
 * their texts (`weigh`). A redirect is no page of its own here: what links to it links to the page it
 * goes to. Films and series are put together by the country they are from (`byKind`).
 *
 * Until 2026-12-26 it was the graph `#!Graph` draws, of every link there was: 7,878 names on
 * aha00a.com, half of them pages nobody had written, and seven lines in ten to a day. The owner asked
 * whether the page meant anything, and chose this from a drawing of it. Its first day it went by links
 * alone, and more than half of the wiki's films were not on it, since films are tied by their
 * people; 84 redirects were, each beside its page. Later that day the owner did not like the groups:
 * every link counted the same, and one from a list was enough to put fantasy novels with computer
 * science. Wiki page MacroPageMap has the steps and the counts, and what each rule here was for.
 */
object MacroPageMap extends TraitMacro {
  /** A wiki with no more tied pages than this is drawn with all its groups, down to a pair, as large as they come. */
  val PagesOfSmallWiki = 300
  /** In a larger one a group has to have this many: dozens of pairs lay around the map as crumbs. */
  val SmallestGroupOfLargeWiki = 5
  /**
   * And there the groups are cut finer (PageGroups.of): at 1, aha00a.com's programming was one region of
   * 412 pages. From 2.2 to 4 its pages of like text stayed together nearly as often, and a group's
   * pages were half as much again alike: statutes parted from cookies, and drums from a game.
   */
  val FinenessOfLargeWiki = 4d

  /** What two pages are tied by when their `#!Schema` says the same of it. */
  val TyingProperties: Seq[String] = Seq("director", "actor", "author", "creator", "producer", "productionCompany", "isPartOf", "partOfSeries", "isBasedOn")
  /** A value more pages have than this ties none of them: that a large studio made two films says little of either. */
  val MostPagesOfTyingValue = 12

  /** The classes of a work that is put with the others of its country. */
  val ClassesByCountry: Set[String] = Set("Movie", "MovieSeries", "TVSeries", "TVSeason", "TVEpisode")
  /** And of one that is put with the others of any country, where it has no better place. */
  val ClassesOfBooks: Set[String] = Set("Book", "BookSeries", "ComicSeries")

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
          f"문서 $pages%,d개 가운데 $size%,d개를, 가까이 이어진 것끼리 무리 지어 그렸습니다.",
          f"$size%,d of $pages%,d pages, in groups of those closely tied to each other."
        )),
        if (shared.nonEmpty) Some(Text("감독·배우·시리즈가 같은 작품도 이어진 것으로 봤습니다.", "Works that share a director, an actor or a series are tied too.")) else None,
        if (withoutDays) Some(Text("날짜 문서와 들어갈 무리가 없는 문서는 뺐습니다.", "Pages of days, months and years are left out, and those with no group to be in."))
        else if (size < pages) Some(Text("들어갈 무리가 없는 문서는 뺐습니다.", "Those with no group to be in are left out."))
        else None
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
   * its classes as `(page, class)` and how alike its pages' texts are. Names no page has are not on
   * it. Neither are days, months and years: every day links to its neighbours and to all that was
   * done on it, and drawn, they were most of the map and said nothing of what the wiki is about. A
   * wiki whose only tied pages are days is a diary, and is drawn by them.
   */
  def of(
    links: Seq[CalculatedLink],
    facts: Seq[(String, String, String)],
    classes: Seq[(String, String)],
    alike: Seq[((String, String), Double)],
    readable: Set[String]
  ): Drawn = {
    // A redirect the reader may not read is not followed: where it goes would be told by the map. Nor
    // is one that goes to no page, as to the list the engine draws of a class: it stays as it is, or
    // what links to it would be linked with nothing.
    val readableRedirects = CalculatedLink.redirectsIn(links).filter { case (from, _) => readable.contains(from) }
    val redirects = readableRedirects.filter { case (from, _) => readable.contains(endOf(from, readableRedirects)) }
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
    val classOf = classes.filter(_._2 != PageRating.Cls).groupMap(_._1)(_._2)
    val sharedOf = sharing.flatten.groupMapReduce(identity)(_ => 1)(_ + _)
    val smallest = if (isSmall) 2 else SmallestGroupOfLargeWiki
    val (groups, titles) = byKind(PageGroups.of(ties, if (isSmall) 1 else FinenessOfLargeWiki), ties, directed, facts, classOf, pages, smallest).filter(_._1.size >= smallest).unzip
    val regions = groupsOf(groups, directed).zip(titles)
      .map { case (group, title) => toRegion(group, title, sharedOf, classOf) }
      .sortBy(region => (-region.pages.size, region.pages.head))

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

  /** A group of pages, and what the links between two of them say. */
  private class Group(val pages: Seq[String], within: Seq[(String, String)]) {
    private val linkedFrom: Map[String, Int] = within.groupMapReduce(_._2)(_ => 1)(_ + _)
    private val linkedWith: Map[String, Int] = within.map(inOrder).distinct.flatMap { case (a, b) => Seq(a, b) }.groupMapReduce(identity)(_ => 1)(_ + _)
    /** How many of the others a page is linked with, whichever of the two links to the other. */
    def links(page: String): Int = linkedWith.getOrElse(page, 0)
    /**
     * How well a page stands for the others: four for each link to it, up to all it is linked with, for
     * a page that only lists others and is linked from none is not what they are about. And one: a list
     * nobody links to is no less a name than one of the pages on it that has nothing else.
     */
    def standing(page: String): Int = links(page) min (4 * linkedFrom.getOrElse(page, 0) + 1)
    /** Whether a page is what the group is about: linked with this much of it. */
    def isAbout(page: String, share: Double): Boolean = links(page) >= pages.size * share
  }

  private def groupsOf(groups: Seq[Seq[String]], directed: Seq[(String, String)]): Seq[Group] = {
    val groupOf = groups.zipWithIndex.flatMap { case (group, i) => group.map(_ -> i) }.toMap
    val within = directed.groupBy { case (from, to) => groupOf.get(from).filter(groupOf.get(to).contains) }
    groups.zipWithIndex.map { case (group, i) => new Group(group, within.getOrElse(Some(i), Seq.empty)) }
  }

  // What a tie is worth when nothing speaks for it, and how much a likeness of text counts beside the
  // company two pages keep. Tried on aha00a.com: with every tie worth the same its groups held what
  // one link from a list had brought together, and with likeness alone, tying pages that have no link,
  // a comic came to stand with bar codes.
  private val WorthOfBareTie = 0.03
  private val WorthOfLikeness = 3d

  /**
   * How much each two pages are tied: little by itself, more the more of their neighbours are the
   * same and the more alike their texts are. A page such as a list of things to do links to all
   * sorts, and those have neither in common. A neighbour counts for the less the more pages it is tied
   * to: that one résumé names both says little of two tools.
   */
  private def weigh(ties: Map[(String, String), Double], alike: Seq[((String, String), Double)]): Map[(String, String), Double] = {
    val number: Map[String, Int] = ties.keysIterator.flatMap { case (a, b) => Seq(a, b) }.distinct.zipWithIndex.toMap
    val neighbours: Array[mutable.BitSet] = Array.fill(number.size)(mutable.BitSet.empty)
    ties.keysIterator.map { case (a, b) => (number(a), number(b)) }.foreach { case (i, j) =>
      neighbours(i) += j
      neighbours(j) += i
    }
    val worth: Array[Double] = neighbours.map(tied => 1 / math.log1p(tied.size))
    def worthOf(pages: mutable.BitSet): Double = pages.iterator.map(worth(_)).sum
    val all: Array[Double] = neighbours.map(worthOf)
    val likeness = alike.iterator.map { case (pair, similarity) => inOrder(pair) -> similarity }.filter { case (pair, _) => ties.contains(pair) }.toMap

    ties.map { case (pair @ (a, b), count) =>
      val (i, j) = (number(a), number(b))
      // Of the neighbours the one with fewer has besides the other, how much the two have in common.
      val others = (all(i) - worth(j)) min (all(j) - worth(i))
      val company = if (others < 1e-9) 0d else worthOf(neighbours(i) & neighbours(j)) / others
      pair -> count * (WorthOfBareTie + company + WorthOfLikeness * likeness.getOrElse(pair, 0d))
    }
  }

  /** A series with this many of its works here is a group of its own, and pieces this large go along with no other. */
  private val SmallestGroupOfItsOwn = 10
  /** A page goes along with those that make up this much of what ties it. */
  private val ShareToGoAlong = 0.5

  /**
   * The groups with the works taken out of them, and those by what they are, some under a title. Films
   * and series are put together by country: by their people alone the Korean films of aha00a.com fell
   * into eight groups that meant nothing to a reader. Those of countries with fewer than
   * `SmallestGroupOfLargeWiki` are together. The works of a large series are with it instead, as
   * Marvel's are.
   *
   * What is no film goes along when at least half of what ties it is to one of these. So does a small
   * piece of what is then left, when there is a work in it: the comic a series is made from and the
   * page that tells the two apart are tied to each other the most. Without one a piece is another
   * subject, that a film or two are about.
   *
   * Books and comics that are then in no group, or in one that is mostly of them and about no page,
   * are put together too, whatever their country: there are few of them.
   *
   * A group of fewer than `smallest` pages is none. It goes along with another in the same way, if
   * that is a subject's and not one of works.
   */
  private def byKind(
    groups: Seq[Seq[String]],
    ties: Map[(String, String), Double],
    directed: Seq[(String, String)],
    facts: Seq[(String, String, String)],
    classOf: Map[String, Seq[String]],
    pages: Set[String],
    smallest: Int
  ): Seq[(Seq[String], Option[Text])] = {
    def isOf(classes: Set[String])(page: String): Boolean = classOf.getOrElse(page, Seq.empty).exists(classes.contains)
    val isFilm = isOf(ClassesByCountry) _
    val isBook = isOf(ClassesOfBooks) _
    /** Of each page its value of those `having` gives it: the one that is had the most. */
    def mostHad(having: Seq[(String, String)]): Map[String, String] = {
      val count = having.groupMapReduce(_._2)(_ => 1)(_ + _)
      having.groupMap(_._1)(_._2).view.mapValues(_.minBy(value => (-count(value), value))).toMap
    }

    val linkedFilms = directed.map(inOrder).distinct.flatMap { case (a, b) => Seq(a -> b, b -> a) }.filter { case (a, b) => isFilm(a) && isFilm(b) }
    val series = linkedFilms.groupMap(_._2)(_._1).collect { case (page, films) if classOf(page).exists(_.endsWith("Series")) && films.size >= SmallestGroupOfItsOwn => page }.toSet
    val seriesOf = mostHad(linkedFilms.filter { case (page, of) => series.contains(of) && !series.contains(page) }) ++ series.map(page => page -> page)
    val filmsOf = mostHad(facts.collect { case (page, CountryProperty, country) if pages.contains(page) && isFilm(page) && !seriesOf.contains(page) => page -> country })
      .groupMap(_._2)(_._1).view.mapValues(_.toSeq).toMap
    val (many, few) = filmsOf.partition(_._2.size >= SmallestGroupOfLargeWiki)
    val ofOthers = Map(OtherCountries -> few.values.flatten.toSeq).filter(_._2.size >= SmallestGroupOfLargeWiki)
    val films: Map[String, String] = seriesOf ++ (many ++ ofOthers).flatMap { case (country, films) => films.map(_ -> country) }

    val tiedWith = ties.toSeq.flatMap { case ((a, b), weight) => Seq(a -> (b, weight), b -> (a, weight)) }.groupMap(_._1)(_._2)
    // Page by page, the place each of `pieces` goes along to, of those the pages of `placed` are at.
    def along[Place: Ordering](pieces: Seq[Seq[String]], placed: Map[String, Place]): Map[String, Place] = pieces.flatMap { piece =>
      val tied = piece.flatMap(tiedWith).filterNot { case (other, _) => piece.contains(other) }
      tied.flatMap { case (other, weight) => placed.get(other).map(_ -> weight) }.groupMapReduce(_._1)(_._2)(_ + _).toSeq.sorted.maxByOption(_._2)
        .collect { case (place, weight) if weight >= tied.map(_._2).sum * ShareToGoAlong - 1e-9 => piece.map(_ -> place) }.getOrElse(Seq.empty)
    }.toMap
    // Twice: a page that tells names apart is tied to the comic, and the comic to the film.
    val withPages = (1 to 2).foldLeft(films)((placed, _) => placed ++ along(groups.flatten.filterNot(placed.contains).map(Seq(_)), placed))
    val pieces = groups.flatMap(group => piecesOf(group.filterNot(withPages.contains), tiedWith(_).map(_._1)))
    val placed = withPages ++ along(pieces.filter(piece => piece.size < SmallestGroupOfItsOwn && piece.exists(isOf(ClassesByCountry ++ ClassesOfBooks + "CreativeWork"))), withPages)

    val (staying, ofBooks) = groupsOf(pieces.filterNot(piece => placed.contains(piece.head)), directed).partition { group =>
      val isMostlyBooks = group.pages.count(isBook) >= group.pages.size * ShareOfKind && !group.pages.exists(page => group.standing(page) >= group.pages.size * ShareOfHub)
      group.pages.size >= smallest && !isMostlyBooks
    }
    val elsewhere = placed.keySet ++ staying.flatMap(_.pages)
    val books = Some(pages.filter(page => isBook(page) && !elsewhere.contains(page))).filter(_.size >= SmallestGroupOfLargeWiki).getOrElse(Set.empty)

    val (subjects, small) = (staying ++ ofBooks).map(_.pages.filterNot(books.contains)).partition(_.size >= smallest)
    // None is the place of the works: what is closest to those and did not go along with them is left out.
    val places: Map[String, Option[Int]] = placed.map { case (page, _) => page -> None } ++ subjects.zipWithIndex.flatMap { case (group, i) => group.map(_ -> Some(i)) }
    val joining = along(small, places).toSeq.groupMap(_._2)(_._1)

    subjects.zipWithIndex.map { case (group, i) => (group ++ joining.getOrElse(Some(i), Seq.empty)).sorted -> None } ++
      placed.groupMap(_._2)(_._1).map { case (place, group) => group.toSeq.sorted -> Option.unless(series.contains(place))(titleOf(place, isOnly = many.isEmpty)) } :+
      (books.toSeq.sorted -> Some(Text("책·만화", "Books and comics")))
  }

  /** The pieces `pages` fall into when only what is tied among themselves holds them together. */
  private def piecesOf(pages: Seq[String], tiedWith: String => Seq[String]): Seq[Seq[String]] = {
    val all = pages.toSet
    @scala.annotation.tailrec
    def reached(from: Set[String], next: Set[String]): Set[String] =
      if (next.isEmpty) from else reached(from ++ next, next.flatMap(tiedWith).filter(all.contains) -- from -- next)
    pages.foldLeft(Seq.empty[Set[String]]) { (pieces, page) => if (pieces.exists(_.contains(page))) pieces else pieces :+ reached(Set.empty, Set(page)) }.map(_.toSeq.sorted)
  }

  private val OtherCountries = ""

  private def titleOf(country: String, isOnly: Boolean): Text = if (country == OtherCountries) {
    if (isOnly) Text("영화·드라마", "Films and series") else Text("다른 나라 영화·드라마", "Films and series, other countries")
  } else {
    def called(language: Locale): String = if (AhaMarkLink.isIso3166Alpha2(country)) new Locale("", country).getDisplayCountry(language) else country
    val korean = Map("KR" -> "한국", "HK" -> "홍콩", "MO" -> "마카오").getOrElse(country, called(Locale.KOREAN))
    Text(s"$korean 영화·드라마", s"Films and series, ${called(Locale.ENGLISH)}")
  }

  /** In what a region is of, a page's class is worth naming when two in five of its pages have it. */
  private val ShareOfKind = 0.4
  /** A page linked with a quarter of its region is what the region is about. */
  private val ShareOfHub = 0.25

  /**
   * A group with its naming page first and the rest by how much they are tied. The page that stands
   * for the others best names it: the page of this wiki's schema conventions, which links to 72 films,
   * stood over the films until it had to be linked to as well. Where no page is linked with much of
   * the group, and its pages are mostly of one class, the class is said, with the most tied page as
   * the example. A group that has a title goes by that.
   */
  private def toRegion(group: Group, title: Option[Text], sharedOf: Map[String, Int], classOf: Map[String, Seq[String]]): Region = {
    def tied(page: String): Int = group.links(page) + sharedOf.getOrElse(page, 0)
    val byTies = group.pages.sortBy(page => (-tied(page), page))
    val most = group.pages.minBy(page => (-group.standing(page), -tied(page), page))
    val kind = group.pages.flatMap(page => classOf.getOrElse(page, Seq.empty)).groupMapReduce(identity)(_ => 1)(_ + _).toSeq
      .sortBy { case (cls, count) => (-count, cls) }.headOption
      .collect { case (cls, count) if title.isEmpty && count >= group.pages.size * ShareOfKind && !group.isAbout(most, ShareOfHub) => nameOfKind(cls) }
    val first = if (kind.isDefined) byTies.head else most
    Region(first +: byTies.filterNot(_ == first), kind, title)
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
