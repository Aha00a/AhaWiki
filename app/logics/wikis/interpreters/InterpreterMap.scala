package logics.wikis.interpreters

import actors.ActorGeocode.Geocode
import com.aha00a.commons.Implicits._
import com.aha00a.commons.utils.Using
import logics.HtmlJson
import logics.ScreenLanguage
import logics.FrameText
import logics.wikis.KoreanAddress
import logics.wikis.OpeningHours
import logics.wikis.RenderLimit
import logics.wikis.RenderLimit.LimitedPattern
import logics.wikis.RenderingMode
import logics.wikis.interpreters.InterpreterTable.convert
import logics.wikis.macros.MacroError
import models._
import models.tables.GeocodeCache
import models.tables.CalculatedLink
import models.tables.CalculatedLink.DstMaxMinCount
import models.tables.Site
import org.supercsv.io.CsvListReader
import org.supercsv.prefs.CsvPreference
import play.api.libs.json.JsObject
import play.api.libs.json.Json

import java.io.StringReader
import java.net.URLEncoder

/**
 * Places on a map, with a list of the ones it shows: a `#!Map`, whose rows name them, and a `#!Query`
 * drawn as one (`view map`). What it looks like and why: wiki page InterpreterMap. The server writes the
 * list, the buttons over it and the table (Wiki/map.scala.html); public/js/AhaWiki.Map.js draws the map
 * and keeps the list to what is in sight.
 */
object InterpreterMap extends TraitInterpreter {

  /**
   * A map's first line, parsed: `#!Map [the sheet's address] [the sheet's name] [home=a place's name]
   * [pages=a class]`. The map opens round its home, one of its own places (Drawing.home). `pages` are
   * the classes whose pages are drawn beside the table's rows, with commas between them (`withPages`,
   * since 2026-12-28). Of the words with `=` in them only these two are options, wherever they stand: a
   * sheet's address has one too, `…/edit#gid=0`.
   */
  case class Shebang(url: String = "", sheetName: String = "", home: String = "", pages: Seq[String] = Seq.empty)

  def parseShebang(argument: Seq[String]): Shebang = {
    val (options, words) = argument.partitionMap {
      case s"$key=$value" if Seq("home", "pages").exists(key.equalsIgnoreCase) => Left(key.toLowerCase -> value)
      case word => Right(word)
    }
    def option(key: String): String = options.collectFirst { case (`key`, value) => value }.getOrElse("")
    Shebang(words.getOrElse(0, ""), words.getOrElse(1, ""), option("home"), option("pages").split(',').toSeq.map(_.trim).filter(_.nonEmpty))
  }

  /**
   * A place as its row says it. `raw` is the row, a cell for each of the header's columns. `defunct` is
   * whether it says the place has gone out of business: a `#!Map`'s row by its hours (OpeningHours.defunct),
   * a page by its `dissolutionDate` (InterpreterQuery). It was `closed` on its first day, 2026-12-28: what a
   * place is every night, the owner said, and no word for one that is gone (폐업).
   *
   * `hours` are its opening hours when they were read where the row was made: a page's are written as
   * schema.org writes them, and its cell in a `#!Map`'s table holds them as a reader reads them, which
   * is not the table's shorthand (InterpreterQuery.places). None for a row whose cell the drawing reads.
   *
   * `wishable` is whether it may be a place nobody has been to yet (Place.wish): a row of a `#!Map` whose
   * table has a column of scores, and no page -- a page's place has no score for want of anyone to give it
   * one, and a table without the column has none to leave out. A page is one too when the table has a row
   * of its name with no score (withPages).
   */
  case class Location(
    name: String,
    exists: Boolean,
    address: String,
    scoreRaw: String,
    raw: Seq[String],
    defunct: Boolean = false,
    hours: Option[Seq[OpeningHours.Rule]] = None,
    wishable: Boolean = false,
  ) {
    val score: Double = scoreRaw.toDoubleOrZero
    /** Whether it has a score: `0` and `?` are none, as an empty cell is. */
    def scored: Boolean = Looks.exists { case (from, _) => score >= from }
    val urlMap: String = address.toOption.map(u => s"https://www.google.com/maps/search/${URLEncoder.encode(u, "utf-8")}").getOrElse("")
  }

  /** The classes a place is drawn by for its score, each from a score up: the badge in the list, the dot on the map, the mark in the table (_map.less). */
  val Looks: Seq[(Double, String)] = Seq(9.0 -> "score9", 8.0 -> "score8", 7.0 -> "score7", 6.0 -> "score6", 0.1 -> "score5")

  /**
   * A place on the map: its row, its point, the day pages that link to its name -- the last, the first and
   * how many, and how many in each year, the first year first -- and whether the map opens round it.
   */
  case class Place(location: Location, latLng: LatLng, visited: Option[DstMaxMinCount] = None, home: Boolean = false, years: Seq[(String, Int)] = Seq.empty) {
    val visits: Long = visited.map(_.count).getOrElse(0)
    /** Out of business: no place to go to any more, whatever its score was, and one that cannot be visited yet. */
    val defunct: Boolean = location.defunct && !home
    private val scoreLook: Option[String] = Looks.collectFirst { case (from, look) if location.score >= from => look }
    /**
     * Yet to be visited: a row of a table with scores that has none, and that no day page links to -- or
     * the page such a row names, when the page has no rating either (withPages). Until
     * 2026-12-29 it was a row with the score 9.9, the owner's sheet's mark for it: a mark that read as a
     * score, the best there is, and that left no way to write a place been to and not scored yet.
     */
    val wish: Boolean = location.wishable && !location.scored && visits == 0 && !home && !defunct
    val look: String =
      if (home) "home"
      else if (defunct) "defunct"
      else if (wish) "wish"
      else scoreLook.getOrElse("unscored")
    /** What its badge and its dot say: `9`, `8.4`; nothing with no score. */
    val mark: String = if (look.startsWith("score")) f"${location.score}%.1f".stripSuffix(".0") else ""
    /** The sign there in a score's stead. */
    val sign: Option[String] = if (home) Some("fa-house") else if (defunct) Some("fa-store-slash") else if (wish) Some("fa-bookmark") else None
    /** The month it was last visited, `2026-12`: of the last day page that links to it. */
    def lastMonth: Option[String] = visited.flatMap(v => Month.findFirstIn(v.max))
  }

  private val Month = """\d{4}-(?:0[1-9]|1[012])""".limited
  private val Day = """\d{4}-(?:0[1-9]|1[012])-(?:[012]\d|3[01])""".limited

  /**
   * A place's visits, from the names of the day pages that link to it: what the table says of them, and the
   * years of them, each with how many. A day page is known as the query knows it, by a date in its name;
   * its year is that date's.
   */
  def visits(name: String, days: Seq[String]): (Option[DstMaxMinCount], Seq[(String, Int)]) =
    if (days.isEmpty) (None, Seq.empty)
    else (
      Some(DstMaxMinCount(name, days.max, days.min, days.size)),
      days.flatMap(Day.findFirstIn(_)).map(_.take(4)).groupBy(identity).map { case (year, all) => year -> all.size }.toSeq.sortBy(_._1),
    )

  /**
   * The places, the first of the name a map's first line gives its home marked so: the name without its
   * spaces, which would end the word there. With no place of that name the map has no home, and opens as
   * one that names none.
   */
  def withHome(places: Seq[Place], home: String): Seq[Place] =
    places.indexWhere(place => home.nonEmpty && place.location.name.filterNot(_.isWhitespace) == home) match {
      case -1 => places
      case i => places.updated(i, places(i).copy(home = true))
    }

  /**
   * One place, in RenderLimit's characters: its row of the table, its card in the list and what the
   * script reads of it came to 2,640 on a map of 213 restaurants (2026-12-26).
   */
  private val CostOfPlace = 2700L

  def parse(pageContent: PageContent)(implicit wikiContext: ContextWikiPage): (Seq[String], Seq[Location]) = {
    val setPageName: Set[String] = wikiContext.setPageNameByPermission
    val (head, tail) = table(pageContent)
    RenderLimit.spend(CostOfPlace * tail.size)
    (head, locations(head, tail, setPageName.contains))
  }

  /**
   * A `#!Map`'s table as it is written: the names of its columns, and its rows with "" for a cell
   * that has nothing. Apart from `parse` for what reads the table and draws no map: a rename, which
   * writes a row's name and asks here whether that is all it did (LinkRename).
   */
  def table(pageContent: PageContent): (Seq[String], Seq[Seq[String]]) =
    Using(new CsvListReader(new StringReader(pageContent.content), CsvPreference.TAB_PREFERENCE)) { listReader =>
      val rowColumnData: Seq[Seq[String]] = convert(listReader)
      // An empty block has no header row to read. `.head` threw here, which the page answered as
      // a 500; now an empty block parses to nothing and toHtmlString says what is missing.
      val head: Seq[String] = rowColumnData.headOption.getOrElse(Seq.empty).map(Option(_).getOrElse(""))
      (head, rowColumnData.drop(1).map(_.map(Option(_).getOrElse(""))))
    }

  /** The places a `#!Map`'s rows say, under the columns its first line names. `exists` says whether a name is a page's. */
  def locations(head: Seq[String], rows: Seq[Seq[String]], exists: String => Boolean): Seq[Location] = {
    val indexName = head.indexOf("Name")
    val indexScore = head.indexOf("Score")
    val indexAddress = head.indexOf("Address")
    val indexHours = head.indexOf(Columns().shorthandHours)

    // As many cells as the header names, and an empty one is "": the reader gives null for it, a row
    // written by hand may end early, and one with a cell too many was an exception until 2026-12-26.
    rows.map(cells => {
      val row = head.indices.map(i => cells.lift(i).flatMap(Option(_)).getOrElse(""))
      val name = row.getOrElse(indexName, "")
      Location(name, exists(name), row.getOrElse(indexAddress, ""), row.getOrElse(indexScore, ""), row,
        defunct = OpeningHours.defunct(row.getOrElse(indexHours, "")), wishable = indexScore >= 0)
    })
  }

  /**
   * Which of a map's columns the drawing reads for what, and which get a drop-down filter.
   *
   * A `#!Map` names its columns itself (`Name`, `Score`, `Address`, `Tag`, `Category`), and those
   * are the defaults. A `#!Query` drawn as a map (InterpreterQuery, `view map`, since 2026-12-22)
   * names them by the properties it shows -- `ratingValue`, `address`, `keywords` -- and its cells
   * may hold several values each, so its drop-downs are given their options and pick a row when any
   * one of its values is the one chosen (`anyOf`). A `Tag` cell holds one value, and tablesorter
   * gathers the options from the cells (`selects`).
   *
   * `openingHours` are the columns of opening hours, each cell the values with tabs between them:
   * drawn read (OpeningHours) and filtered by the day of the week (InterpreterQuery, since 2026-12-23).
   * A `#!Map`'s `영업시간` is the owner's own shorthand and stays text (`shorthandHours`); it is read to
   * say what is open now.
   *
   * `tag`, `kind` and `note` are what the list and the map's buttons use, "" for a map with no such
   * column: the tag has buttons of its own, the kind is written small beside a place's name and the
   * note under it.
   *
   * `rateable` are the rows whose rating the reader may set from the table, as from a #!Query
   * table (PageRating.control); a `#!Map`'s rows are not pages' ratings and have none.
   *
   * `sorted` is the column the rows come sorted by and whether downwards, for the table to mark as
   * a #!Query table's is (QueryEngine.Spec.sortedColumn); a `#!Map`'s rows are in the order written.
   */
  case class Columns(
    name: String = "Name",
    score: String = "Score",
    address: String = "Address",
    tag: String = "Tag",
    kind: String = "Category",
    note: String = "Comment",
    shorthandHours: String = "영업시간",
    selects: Seq[String] = Seq("Tag", "Category"),
    onlyAvailable: Seq[String] = Seq("Category"),
    anyOf: Seq[(String, Seq[String])] = Seq.empty,
    openingHours: Seq[String] = Seq.empty,
    rateable: Set[String] = Set.empty,
    sorted: Option[(Int, Boolean)] = None,
  )

  /**
   * What a map's list, its buttons and its script say, worked out from its places: only the buttons there
   * is a use for on this map. Its table is the template's.
   *
   * `mini` is the small map under a page that says where it is (InterpreterQuery.nearby, since 2026-12-28):
   * its home and the few places near it, in the order given, the nearest first, with nothing to ask for.
   */
  case class Drawing(places: Seq[Place], header: Seq[String], columns: Columns, mini: Boolean = false) {
    private def index(column: String): Option[Int] = Some(header.indexOf(column)).filter(_ >= 0 && column.nonEmpty)
    private def cell(place: Place, column: String): String = index(column).map(place.location.raw.getOrElse(_, "")).getOrElse("")
    def kind(place: Place): String = cell(place, columns.kind)
    def note(place: Place): String = cell(place, columns.note)

    /** Where a place is, in a word: its neighbourhood, or its address where that is not read (KoreanAddress). */
    def whereabouts(place: Place): String = KoreanAddress.neighbourhood(place.location.address).getOrElse(place.location.address)

    /** The web addresses in a place's row, each with the name of its column. */
    def links(place: Place): Seq[(String, String)] =
      for ((column, text) <- header.zip(place.location.raw) if column != columns.address; address <- webAddresses(text)) yield column -> address

    /**
     * The places from the best: by score, of those with the same one by visits, and after them all the
     * ones nobody has been to, and then those that have gone out of business. So the names on the map are written while
     * there is room for them, and so the list is, unless its rows come in an order of their own. The home
     * is the last, no place to choose; on the map the script puts it first.
     */
    val best: Seq[Int] = places.indices.sortBy { i =>
      val place = places(i)
      (place.home, place.defunct, place.wish, -place.location.score, -place.visits)
    }

    /** Whether the scores tell the places apart: a list of clinics may have a 9 on every one. */
    private val scored: Boolean = places.filterNot(_.home).map(place => (place.wish, place.location.score)).distinct.size > 1
    private val byScore: Boolean = !mini && scored && columns.sorted.forall(_ == (header.indexOf(columns.score) -> true))

    /** The orders the list can be put in, the one it comes in first. */
    val sorts: Seq[String] =
      Seq(if (byScore) "score" else "written") ++
        Seq("score").filter(_ => !byScore && scored) ++
        Seq("near") ++
        Seq("often", "lately").filter(_ => places.exists(_.visits > 0))

    val order: Seq[Int] = if (byScore) best else places.indices

    /** A button for each tag, the most used first; none when there is nothing to tell apart. */
    val tags: Seq[(String, Int)] = {
      val counted = places.map(cell(_, columns.tag)).filter(_.nonEmpty).flatMap { text =>
        // A page has several keywords, in one cell.
        if (columns.anyOf.exists(_._1 == columns.tag)) text.split(", ").toSeq else Seq(text)
      }.groupBy(identity).map { case (tag, all) => tag -> all.size }.toSeq.sortBy { case (tag, n) => (-n, tag) }
      if (counted.size > 1) counted else Seq.empty
    }

    /** `N or more` for each N that leaves some of the scored places out and keeps some, the four highest. */
    val steps: Seq[Int] = {
      val scores = places.filterNot(place => place.wish || place.home).map(_.location.score)
      (9 to 1 by -1).filter(n => scores.exists(_ >= n) && scores.exists(_ < n)).take(4).reverse
    }

    val wishes: Int = places.count(_.wish)
    val defunct: Int = places.count(_.defunct)

    /**
     * The kinds of place a reader may want apart, each with how many: those been to, those yet to visit and
     * those that have gone out of business. None when all are of one kind: there is nothing to tell apart.
     */
    val kinds: Seq[(String, Int)] = {
      val counted = Seq("been" -> (places.size - wishes - defunct), "wish" -> wishes, "defunct" -> defunct).filter(_._2 > 0)
      if (counted.size > 1) counted else Seq.empty
    }

    /**
     * The years any of the places was gone to, the last first, each with how many of them: to choose from,
     * when there are two years and more (since 2026-12-28). A year's own map is what no other map has --
     * the day pages are the record of it.
     */
    val years: Seq[(String, Int)] = {
      val counted = places.flatMap(_.years.map(_._1)).groupBy(identity).map { case (year, all) => year -> all.size }.toSeq.sortBy(_._1).reverse
      if (counted.size > 1) counted else Seq.empty
    }

    private val hoursOf: Seq[Seq[(Int, Int, Int)]] = places.map { place =>
      val rules =
        // The hours a page still has of a place that has gone out of business are not hours it opens at.
        if (place.defunct) Seq.empty
        else if (place.location.hours.isDefined) place.location.hours.get
        else if (columns.openingHours.nonEmpty) columns.openingHours.flatMap(column => cell(place, column).split("\t").toSeq.flatMap(OpeningHours.parse))
        else OpeningHours.shorthand(cell(place, columns.shorthandHours))
      OpeningHours.spans(rules)
    }
    val saysHours: Boolean = hoursOf.exists(_.nonEmpty)

    /** Buttons that go to a part of the country: for so many places, in two parts or more. */
    val areas: Seq[KoreanAddress.Area] =
      if (places.size < AreasFrom) Seq.empty
      else Some(KoreanAddress.areas(places.map(_.location.address))).filter(_.size > 1).getOrElse(Seq.empty).take(AreasAtMost)

    /** For public/js/AhaWiki.Map.js: what the list and the table do not say themselves. */
    def script(implicit wikiContext: ContextWikiPage): String = {
      val roles = Seq(
        "name" -> columns.name, "score" -> columns.score, "address" -> columns.address, "tag" -> columns.tag,
        "kind" -> columns.kind, "note" -> columns.note, "hours" -> columns.openingHours.headOption.getOrElse(columns.shorthandHours),
      )
      HtmlJson.stringify(Json.obj(
        // Drawing a map costs a load of Google's, and the editor's preview is drawn at every pause in the typing.
        "draw" -> (wikiContext.renderingMode == RenderingMode.Normal),
        "mini" -> mini,
        "key" -> wikiContext.applicationConf.AhaWiki.google.credentials.api.MapsJavaScriptAPI.key(),
        "header" -> header,
        "columns" -> JsObject(roles.flatMap { case (role, name) => index(name).map(i => role -> Json.toJson(i)) }),
        // What the table's columns are asked for by, for its filters (AhaWiki.Tablesorter).
        "filters" -> Json.obj(
          "score" -> columns.score,
          "selects" -> columns.selects,
          "anyOf" -> JsObject(columns.anyOf.map { case (column, options) => column -> Json.toJson(options) }),
          "days" -> columns.openingHours,
          "weekdays" -> OpeningHours.weekdays.map(_._1),
        ),
        "looks" -> Looks.map { case (from, look) => Json.arr(from, look) },
        "best" -> best,
        "home" -> Some(places.indexWhere(_.home)).filter(_ >= 0),
        "places" -> places.zip(hoursOf).map { case (place, hours) =>
          val at = place.latLng.nudged(place.location.name)
          Json.obj("lat" -> at.lat, "lng" -> at.lng, "score" -> place.location.score, "visits" -> place.visits) ++
            JsObject(Seq(
              place.visited.map(v => "last" -> Json.toJson(v.max)),
              Some(place.years).filter(_.nonEmpty).map(all => "years" -> JsObject(all.map { case (year, times) => year -> Json.toJson(times) })),
              KoreanAddress.read(place.location.address).map(_ => "korean" -> Json.toJson(true)),
              Some(hours).filter(_.nonEmpty).map(all => "hours" -> Json.toJson(all.map { case (day, from, to) => Seq(day, from, to) })),
            ).flatten)
        },
        "areas" -> areas.map(_.places),
        "text" -> FrameText.scriptTexts(ScreenLanguage.Language.current, _.startsWith("map.js.")),
      ))
    }
  }

  private val AreasFrom = 20
  private val AreasAtMost = 8

  private val WebAddress = "(?i)https?://\\S+"
  /** The words of a cell that are web addresses, when it begins with one: any other cell is text. */
  def webAddresses(text: String): Seq[String] =
    if (text.startsWith("http")) text.split("\\s+").toSeq.filter(_.matches(WebAddress)) else Seq.empty

  private val VideoSites = Seq("youtube.com", "youtu.be", "vimeo.com", "tv.naver.com", "tv.kakao.com")
  /** Whether a web address is a video's, to be shown by its sign. */
  def isVideo(address: String): Boolean = {
    val host = address.drop(address.indexOf("://") + 3).takeWhile(c => !"/?#:".contains(c)).toLowerCase
    VideoSites.exists(site => host == site || host.endsWith(s".$site"))
  }

  /** Why there is no map, or None when the site has the keys for Google's APIs. */
  def missingKeys(implicit wikiContext: ContextWikiPage): Option[String] = {
    val geocodingKey = wikiContext.applicationConf.AhaWiki.google.credentials.api.Geocoding.key()
    val mapJavaScriptApiKey = wikiContext.applicationConf.AhaWiki.google.credentials.api.MapsJavaScriptAPI.key()
    if (geocodingKey.isNullOrEmpty || mapJavaScriptApiKey.isNullOrEmpty) Some("Please setup Geocoding and MapsJavaScriptAPI key in your application.conf")
    else None
  }

  override def toHtmlString(content: String)(implicit wikiContext: ContextWikiPage): String = {
    val pageContent: PageContent = PageContent(content)
    if (missingKeys.isDefined) {
      return MacroError.toHtmlString(s"[[[#!Map Error - ${missingKeys.get}]]]")
    }

    val (seqHeader, seqLocation) = parse(pageContent)
    // A block with no header row, or one that names neither column the map reads, has nothing to
    // put on a map. Saying so is the same answer the missing-key case above gives; before
    // 2026-09-25 it was an exception and the page did not open.
    if (seqHeader.isEmpty || (!seqHeader.contains("Name") && !seqHeader.contains("Address"))) {
      return MacroError.toHtmlString("[[[#!Map Error - The first line has to name the columns, and needs at least Name or Address.]]]")
    }

    val shebang = parseShebang(pageContent.argument)
    val (seqLocationAndPages, rateable) = withPages(shebang.pages, seqHeader, seqLocation)
    draw(shebang, seqHeader, seqLocationAndPages, Columns(rateable = rateable))
  }

  /**
   * A table's rows together with the pages of some classes, for one map of both (`pages=Restaurant`, since
   * 2026-12-28), and the pages among them whose rating the reader may set.
   *
   * A place has a page once there is something to say of it, and until then it is a row of a table: the
   * owner's restaurants were 218 rows read from a sheet, 28 of them with a page of their own that said the
   * same things again, and the places yet to be visited are to have no page at all. One map of both is
   * what lets a row be taken out of the table when its page is written, and the table shrink to the places
   * that have none.
   *
   * Where a row and a page have one name the page is drawn and the row is not: the page is where its
   * rating is set, from this map too, and two dots for one place would be the alternative. A page that
   * says no address is nowhere on a map, and takes no row's place: three of the owner's restaurant pages
   * said none, and the row of one of them was all the map had of it.
   *
   * One thing the row still says of the page drawn in its place, since 2026-12-30: that the place is yet to
   * be visited. A row with no score is how a table says so (Location.wishable), and a page could not: the
   * owner had a page written for a bar not been to yet, and the map drew it as a place been to and not
   * scored. So the page of a row that has no score may be one yet to visit, and is while it has no rating
   * and no day page links to it (Place.wish). The row is taken out when the place has been visited, and is
   * the mark until then; a page no row names is as it was, whatever it lacks.
   */
  def withPages(classes: Seq[String], header: Seq[String], rows: Seq[Location])(implicit wikiContext: ContextWikiPage): (Seq[Location], Set[String]) =
    if (classes.isEmpty) (rows, Set.empty)
    else {
      val (pages, rateable) = InterpreterQuery.places(classes, header)
      val placed = pages.filter(_.address.nonEmpty)
      RenderLimit.spend(CostOfPlace * placed.size)
      val paged = placed.map(_.name).toSet
      val wished = rows.filter(row => row.wishable && !row.scored && !row.defunct).map(_.name).toSet
      (rows.filterNot(row => paged(row.name)) ++ placed.map(page => if (wished(page.name)) page.copy(wishable = true) else page), rateable)
    }

  /**
   * The map and its table, for the locations given: each one's point from the stored coordinates of
   * its address (asked of Google when there are none yet), and its visits from the date pages that
   * link to its name. A `#!Map` and a `#!Query` drawn as a map both come here. The page's address may
   * ask for something of any column (`?Score=>=6&Tag=술`), which its script writes there: until 2026-12-26
   * a `#!Map` read six columns' and lost the rest when the page was loaded again.
   */
  def draw(
    shebang: Shebang,
    seqHeader: Seq[String],
    seqLocation: Seq[Location],
    columns: Columns,
    mini: Boolean = false,
  )(implicit wikiContext: ContextWikiPage): String = {
    val query = seqHeader.filter(_.nonEmpty).flatMap(h => wikiContext.requestWrapper.getQueryString(h).filter(_.nonEmpty).map(h -> _)).toMap
    wikiContext.withConnection { implicit connection =>
      implicit val site: Site = wikiContext.site

      val daysOf: Map[String, Seq[String]] = CalculatedLink.selectDstSrcWhereSrcIsDatePage(seqLocation.map(_.name)).groupMap(_._1)(_._2)

      val seqGeocodeCache: Seq[GeocodeCache] = GeocodeCache.select(seqLocation.map(_.address))
      val mapAddressLatLng: Map[String, LatLng] = seqGeocodeCache.map(geocodeCache => (geocodeCache.address, geocodeCache.latLng)).toMap
      val places = seqLocation.flatMap(location => {
        val latLng = mapAddressLatLng.get(location.address)
        if (latLng.isEmpty && location.address.isNotNullOrEmpty)
          wikiContext.geocodeActor ! Geocode(location.address)
        // One whose address has no point yet, or one Google does not know, is on the map from the view after.
        latLng.filterNot(_.lat.isNaN).map { at =>
          val (visited, years) = visits(location.name, daysOf.getOrElse(location.name, Seq.empty))
          Place(location, at, visited, years = years)
        }
      })
      views.html.Wiki.map(shebang.url, shebang.sheetName, Drawing(withHome(places, shebang.home), seqHeader, columns, mini), query).toString()
    }
  }

  override def toSeqLink(content: String)(implicit wikiContext: ContextWikiPage): Seq[CalculatedLink] = {
    val pageContent: PageContent = PageContent(content)
    val (_, seqLocation) = parse(pageContent)
    val links = seqLocation.filter(l => wikiContext.setPageNameByPermission.contains(l.name)).map(l => CalculatedLink(wikiContext.name, l.name, ""))
    links
  }
}
