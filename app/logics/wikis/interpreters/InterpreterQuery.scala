package logics.wikis.interpreters

import com.aha00a.commons.Implicits._
import logics.wikis.OpeningHours
import logics.wikis.PageRating
import logics.wikis.QueryEngine
import logics.wikis.QueryEngine.Row
import logics.wikis.RenderLimit.LimitedPattern
import logics.wikis.TableScrollBox
import logics.wikis.TablesorterMarkup
import logics.wikis.interpreters.ahaMark.AhaMarkLink
import logics.wikis.macros.MacroError
import models.ContextWikiPage
import models.PageContent
import models.tables.CalculatedLink
import models.tables.CalculatedSchemaOrg
import models.tables.Site

/**
 * A list of pages chosen by their `#!Schema` properties — a database view over the wiki.
 *
 *   [[[#!Query Person
 *   where   birthDate   md   today
 *   show    birthDate   birthPlace
 *   sort    birthDate
 *   ]]]
 *
 * The arguments name the classes, each with every class under it (answer); the body is `where` /
 * `show` / `sort` / `group` / `limit` / `view` lines, tab-separated like `#!Schema`'s. What the
 * lines mean is `QueryEngine`'s; this reads the rows the database has, asks the engine, and draws
 * the answer.
 *
 * It reads when the page is drawn, so a page it lists appears as soon as its `#!Schema` has been
 * calculated -- after the save, one page at a time (`ActorPageCalculator`).
 */
object InterpreterQuery extends TraitInterpreter {

  override def toHtmlString(content: String)(implicit wikiContext: ContextWikiPage): String =
    specOf(content) match {
      case Left(error) => MacroError.toHtmlString(s"Query - $error")
      case Right(spec) => render(spec)
    }

  /**
   * The query a block's text says: its first line's classes after `#!Query`, then its lines. The
   * API (`GET /api/v1/query`) is handed the same text, and there the `#!Query` may be left out --
   * a first line without it is the classes alone.
   */
  def specOf(content: String): Either[String, QueryEngine.Spec] = {
    val text = if (content.startsWith("#!")) content else "#!Query " + content
    val parsed = InterpreterSchema.parse(PageContent(text))
    QueryEngine.parse(parsed.schemaClasses, parsed.seqSeqField)
  }

  /**
   * The pages a query answers, of those the reader may see: what a block draws and what the API
   * gives back (since 2026-12-21).
   *
   * A page the reader may not see is not listed, and is not counted either. It is taken out here,
   * before the engine counts and cuts. Until 2026-11-21 it was taken out of the rows the engine
   * gave back, which is too late three ways: the total still counted it («2 page(s) (showing 1)»),
   * it took a place under `limit` that a page the reader could see then lost, and `where` was
   * answered about it -- two queries whose counts differed told the asker one thing about a page
   * they may not read, and a preview renders a query for anyone. Both inputs are filtered: with a
   * class named the engine's candidates are `inClass`, and without one they are the keys of `facts`.
   *
   * What a page is, is one more fact when the query asks (`class`, QueryEngine.ClassProp, since
   * 2026-12-25): of the classes the query names, the ones the page declares, read with the pages
   * themselves; of every class, when it names none. It is filtered as the rest is.
   *
   * A class the query names stands for those under it too, since 2026-12-26, as on the class's own
   * page: `#!Query Place` lists the restaurants, whose blocks say Restaurant and not Place. Until
   * then it listed none of them.
   */
  def answer(spec: QueryEngine.Spec)(implicit wikiContext: ContextWikiPage, connection: java.sql.Connection): QueryEngine.Result = {
    implicit val site: Site = wikiContext.site
    val classes = logics.CalculatedSchemaOrg.classAndBelow(spec.classes: _*)
    val classesOf: Map[String, Seq[String]] =
      if (classes.isEmpty && !spec.readsClasses) Map.empty
      else CalculatedSchemaOrg.selectPageClasses(classes)
        .filter { case (page, _) => wikiContext.pageCanSee(page) }
        .groupMap(_._1)(_._2)
        .map { case (page, declared) => page -> declared.sorted }
    val inClass = if (classes.isEmpty) None else Some(classesOf.keySet)
    val read = CalculatedSchemaOrg.selectFacts(spec.schemaProps, classes)
      .filter { case (page, _, _) => wikiContext.pageCanSee(page) }
      .groupBy(_._1)
      .map { case (page, rows) => page -> rows.groupBy(_._2).map { case (prop, vs) => prop -> vs.map(_._3).sorted } }
    val facts =
      if (!spec.readsClasses) read
      else (read.keySet ++ classesOf.keySet).iterator.map { page =>
        page -> (read.getOrElse(page, Map.empty[String, Seq[String]]) ++ classesOf.get(page).map(QueryEngine.ClassProp -> _))
      }.toMap
    QueryEngine.run(spec, facts, inClass, wikiContext.localDateNow)
  }

  private def render(spec: QueryEngine.Spec)(implicit wikiContext: ContextWikiPage): String = {
    val (result, rateable) = wikiContext.withConnection { implicit connection =>
      val result = answer(spec)
      // The pages whose rating the reader may set from the list. Asked only when the list shows a
      // rating, and of the rows it shows: the answer is about each page, not about this one.
      val rateable =
        if (spec.show.contains(PageRating.RatingValue)) result.rows.map(_.page).filter(page => PageRating.canRate(page)).toSet
        else Set.empty[String]
      (result, rateable)
    }

    if (result.rows.isEmpty) {
      """<div class="InterpreterQuery empty">No pages match.</div>"""
    } else {
      val body = spec.view match {
        case "list" => renderList(spec, result.rows, rateable)
        case "map" => renderMap(spec, result.rows, rateable)
        case _ => renderTable(spec, result.rows, rateable)
      }
      // Only `limit` makes the rows fewer than the total now.
      val more = if (result.total > result.rows.size) s" (showing ${result.rows.size})" else ""
      s"""<div class="InterpreterQuery">$body<div class="queryCount">${result.total} page(s)$more</div></div>"""
    }
  }

  private def link(name: String)(implicit wikiContext: ContextWikiPage): String =
    AhaMarkLink(name, noFollow = true).toHtmlString(wikiContext.setPageNameByPermission)

  /**
   * A value is a link to the page it names, except a number that names none: `9.0` is a rating, not a page to write.
   * A class (QueryEngine.ClassProp) is a link to its own page, `schema:Movie`, under the name the
   * query's first line calls it by -- and with its class's mark before it, as every link to a
   * class has (wiki.less), which is what tells a book from a film at a glance.
   */
  private def value(prop: String, v: String)(implicit wikiContext: ContextWikiPage): String =
    if (prop == QueryEngine.ClassProp) AhaMarkLink(logics.CalculatedSchemaOrg.withNameSpace(v), noFollow = true).toHtmlString(wikiContext.setPageNameByPermission)
    else if (QueryEngine.isPlainNumber(v) && !wikiContext.setPageNameByPermission.contains(v)) v.escapeHtml()
    else link(v)

  /** What a row shows for a property. */
  private def shown(row: Row, prop: String): Seq[String] = QueryEngine.displayValues(row.values.getOrElse(prop, Seq.empty))

  /**
   * A rating on a page the reader may edit is set from here, if it is one rating or none yet (PageRating.control).
   * Opening hours are read, a line for each set of days (OpeningHours), `lineBreak` between them.
   */
  private def cell(row: Row, prop: String, rateable: Set[String], lineBreak: String = "<br>")(implicit wikiContext: ContextWikiPage): String = {
    val values = shown(row, prop)
    if (prop == PageRating.RatingValue && values.size <= 1 && rateable(row.page)) PageRating.control(row.page, values.headOption)
    else if (prop == OpeningHours.Key) OpeningHours.lines(values).map(OpeningHours.html).mkString(lineBreak)
    else values.map(value(prop, _)).mkString(", ")
  }

  /**
   * A table's cell. One that holds several values says so, for the stylesheet. A table is laid out
   * as narrow as its words allow before it scrolls sideways, so on a phone a column is as wide as
   * its longest word, and a cell of several names had one word of a name to a line: a row of seven
   * writers was 429px high, most of it empty beside the page's name. The stylesheet gives such a
   * cell a width on a phone (wiki.less), and only the server knows which cell it is.
   *
   * A cell that says what the page is (QueryEngine.ClassProp) says that too. A wiki page's words
   * give way anywhere when a table is squeezed, and on a phone the column was 64px wide with
   * ComicSeries on four lines, its mark on a line of its own; the stylesheet keeps each such link
   * whole (wiki.less; test/manual/rating-edit/ measures it).
   */
  private def td(row: Row, prop: String, rateable: Set[String])(implicit wikiContext: ContextWikiPage): String = {
    val classes = Seq(
      if (prop == QueryEngine.ClassProp) Some("queryClass") else None,
      if (shown(row, prop).size > 1) Some("several") else None,
    ).flatten
    val attribute = if (classes.isEmpty) "" else s""" class="${classes.mkString(" ")}""""
    s"<td$attribute>${cell(row, prop, rateable)}</td>"
  }

  /**
   * A column's heading is the property's name as the page wrote it in `show`, except the rating's,
   * which is a star with the name for its title. A table's columns are as narrow as their words
   * allow, and a column of ratings -- "9.0", or a "+" to set one -- was as wide as the word
   * ratingValue: on a phone that was most of a 360px screen beside a film's name, and the table
   * of KR History and Media grew to 963px when it took the column (2026-12-19). A word in the
   * reader's language would not do: the headings are page content, which is in the site's
   * language, and the others are the names the author wrote.
   */
  private def heading(prop: String): String =
    if (prop == PageRating.RatingValue) s"""<th class="ratingHeading" title="$prop" aria-label="$prop">★</th>"""
    else s"<th>${prop.escapeHtml()}</th>"

  /**
   * The rows as a view writes them: all as one `body`, or with `group` a body for each group under
   * its `title`, which is handed the value the group's pages share -- a link, as any value is -- or a
   * dash for the pages without one.
   */
  private def inGroups(spec: QueryEngine.Spec, rows: Seq[Row])(title: String => String)(body: Seq[Row] => String)(implicit wikiContext: ContextWikiPage): String =
    spec.group match {
      case None => body(rows)
      case Some(prop) => QueryEngine.groups(rows, prop).map { case (group, inGroup) =>
        title(group.map(value(prop, _)).getOrElse("—")) + body(inGroup)
      }.mkString
    }

  /**
   * With `group`, each group's rows are a tbody of their own, under the group's heading in another.
   * tablesorter sorts every tbody by itself and neither sorts nor filters one of the class
   * `tablesorter-infoOnly` (its cssInfoBlock), so a click on a column's heading sorts inside each
   * group. Until 2026-12-26 headings and rows were one tbody and the first click scattered them: a
   * writer's books, grouped by their series, were sorted by date with the series' names all at the
   * bottom. The stylesheet hides a heading when the filter has hidden every row under it (wiki.less).
   * test/manual/table-data-bars/ clicks and filters such a table.
   */
  private def renderTable(spec: QueryEngine.Spec, rows: Seq[Row], rateable: Set[String])(implicit wikiContext: ContextWikiPage): String = {
    val head = ("Name" +: spec.show).map(heading).mkString
    val columns = 1 + spec.show.size
    // Which column the rows come sorted by, for AhaWiki.PageView.js to mark. tablesorter knows only
    // the sorts it did itself, so until 2026-12-20 a query's table marked none, and every heading
    // showed the mark of a column not sorted -- which looked like «downwards» on all of them.
    // Not tablesorter's own data-sortlist: that sorts again in the browser, which orders a
    // missing value, a date and Hangul otherwise than QueryEngine does.
    val sorted = spec.sortedColumn.map { case (i, descending) => s""" data-sorted-column="$i" data-sorted-order="${if (descending) 1 else 0}"""" }.getOrElse("")
    val bodies = inGroups(spec, rows)(name =>
      s"""<tbody class="tablesorter-infoOnly"><tr class="queryGroup"><th colspan="$columns">$name</th></tr></tbody>"""
    )(_.map(row =>
      s"<tr><td><strong>${link(row.page)}</strong></td>${spec.show.map(td(row, _, rateable)).mkString}</tr>"
    ).mkString("<tbody>", "", "</tbody>"))
    TableScrollBox(s"""<table class="wikiTableSimple tablesorter"$sorted><thead><tr>$head</tr>${TablesorterMarkup.filterRowPlaceholder(columns)}</thead>$bodies</table>""")
  }

  private def renderList(spec: QueryEngine.Spec, rows: Seq[Row], rateable: Set[String])(implicit wikiContext: ContextWikiPage): String =
    inGroups(spec, rows)(name => s"""<h4 class="queryGroup">$name</h4>""")(_.map { row =>
      val extra = spec.show.flatMap { prop =>
        val values = cell(row, prop, rateable, lineBreak = " / ")
        if (values.isEmpty) None else Some(s"""<span class="queryProp">${prop.escapeHtml()}</span> $values""")
      }
      s"<li>${link(row.page)}${if (extra.isEmpty) "" else extra.mkString(" — ", " · ", "")}</li>"
    }.mkString("<ul>", "", "</ul>"))

  private val WebAddress = """(?i)^https?://\S+$""".limited
  private val Keywords = "keywords"
  /** Text, however short: `맛있다` is no kind of place. */
  private val Notes = Seq("reviewBody", "description")

  /**
   * The rows on a map, with the table a `#!Map` has under it (InterpreterMap.draw), since 2026-12-22:
   * each page at its `address`, coloured by its `ratingValue`, and its rating set from the table as
   * from a table view. The columns are the page's name and what `show` names, under those names;
   * the map's filter links (`?ratingValue=>=6&keywords=술`) use them as well.
   *
   * A Korean address is stored as itself and as each step up to it (`서울특별시`, `서울특별시 마포구`
   * …, InterpreterSchema), so the map takes the longest. A cell of web addresses is written with
   * spaces between them, which the map draws as numbered links; other values with commas.
   *
   * A column whose values are all short words -- `keywords`, `servesCuisine` -- gets a drop-down
   * of them, and a row is picked by any one of its values. The rest get the field for typing in,
   * as a `#!Map`'s `Comment` does.
   *
   * `openingHours` is read (OpeningHours), and its drop-down is the days of the week: a row is
   * picked when its place opens on the day chosen. Its cell is handed to the map as the values with
   * tabs between them, which no value holds, for the map to read them again: a value holds commas
   * (`Sa,Su 12:00-23:00`). Until 2026-12-23 its drop-down was its values one by one, the days as
   * words and `T17:00/T24:00`.
   *
   * Of what `show` names, the map's list takes `keywords` for its tags, the first other drop-down --
   * `servesCuisine` -- for a place's kind, and the first column of text -- `reviewBody` -- for the note
   * under its name (since 2026-12-26).
   */
  private def renderMap(spec: QueryEngine.Spec, rows: Seq[Row], rateable: Set[String], shebang: InterpreterMap.Shebang = InterpreterMap.Shebang(), mini: Boolean = false)(
    implicit wikiContext: ContextWikiPage): String =
    InterpreterMap.missingKeys match {
      case Some(why) => MacroError.toHtmlString(s"Query - $why")
      case None =>
        val header = "Name" +: spec.show
        def text(row: Row, prop: String): String = prop match {
          case QueryEngine.AddressProp => address(row)
          case OpeningHours.Key => shown(row, prop).mkString("\t")
          case _ =>
            val values = shown(row, prop)
            values.mkString(if (values.nonEmpty && values.forall(WebAddress.matches)) " " else ", ")
        }
        val locations = rows.map(row => InterpreterMap.Location(
          name = row.page,
          exists = true,
          address = address(row),
          scoreRaw = row.first(PageRating.RatingValue).getOrElse(""),
          raw = row.page +: spec.show.map(prop => text(row, prop)),
          defunct = defunct(row),
        ))
        val others = spec.show.filterNot(prop => Set(PageRating.RatingValue, QueryEngine.AddressProp, OpeningHours.Key)(prop))
          .map(prop => prop -> rows.flatMap(row => shown(row, prop))).filter(_._2.nonEmpty)
        val (short, long) = others.partition { case (prop, values) => !Notes.contains(prop) && values.forall(v => v.length <= 20 && !WebAddress.matches(v)) }
        val dropDowns = short.map { case (prop, values) => prop -> values.distinct.sorted }
        InterpreterMap.draw(shebang, header, locations, InterpreterMap.Columns(
          name = "Name",
          score = PageRating.RatingValue,
          address = QueryEngine.AddressProp,
          tag = dropDowns.map(_._1).find(_ == Keywords).getOrElse(""),
          kind = dropDowns.map(_._1).find(_ != Keywords).getOrElse(""),
          note = long.collectFirst { case (prop, values) if !values.forall(WebAddress.matches) => prop }.getOrElse(""),
          shorthandHours = "",
          selects = Seq.empty,
          onlyAvailable = Seq.empty,
          anyOf = dropDowns,
          openingHours = spec.show.filter(_ == OpeningHours.Key),
          rateable = rateable,
          sorted = spec.sortedColumn,
        ), mini)
    }

  /** Where a page is: of the values of its `address`, the longest. InterpreterSchema keeps a Korean address with each of its beginnings. */
  private def address(row: Row): String = shown(row, QueryEngine.AddressProp).maxByOption(_.length).getOrElse("")

  /**
   * The classes of a page that is somewhere: a place, or an organization, which a shop is too. Not a
   * person: a person's `address` is a home, and no map is drawn of one.
   */
  private val Placed = Seq("Place", "Organization")
  /** How far from a page's place another is «near» it: a quarter of an hour's walk. */
  val NearbyMetres = 1000
  /** How many of the places near a page its small map has: to see at a glance what is around, not a directory. */
  val NearbyAtMost = 10

  /**
   * Where a page says it is, when the map knows the point: of a page of a place or an organization that
   * has an `address` whose coordinates have been found. Asked twice a view, as MacroTwinPages' question
   * is: by the view, whether to write the section at all, and by MacroNearbyPlaces, to draw it.
   */
  def placeOf(name: String)(implicit wikiContext: ContextWikiPage, connection: java.sql.Connection): Option[models.LatLng] = {
    implicit val site: Site = wikiContext.site
    placeOf(CalculatedSchemaOrg.selectWherePage(name))
  }

  /**
   * The same of a page's schema.org rows, whether they are stored yet or not: the page's calculation asks
   * with the rows it has just read off a new revision (PageLogic.calculate), so that an address written
   * in it is being looked up before anybody views the page. Until 2026-12-30 only a view asked, and a
   * page with a new address had its map from the view after that one.
   */
  def placeOf(rows: Seq[CalculatedSchemaOrg])(implicit wikiContext: ContextWikiPage, connection: java.sql.Connection): Option[models.LatLng] =
    if (InterpreterMap.missingKeys.isDefined) None else {
      val placed = logics.CalculatedSchemaOrg.classAndBelow(Placed: _*).toSet
      rows.filter(row => row.prop == QueryEngine.AddressProp && placed(row.cls)).map(_.value).maxByOption(_.length).flatMap { address =>
        val known = models.tables.GeocodeCache.select(Seq(address)).headOption
        // An address nobody has asked the point of is asked for now, as a map does with its places'.
        // ServiceGeocode does not ask at once again for one Google does not know.
        if (known.isEmpty) wikiContext.geocodeActor ! actors.ActorGeocode.Geocode(address)
        known.map(_.latLng).filterNot(_.lat.isNaN)
      }
    }

  /**
   * The pages of some classes as rows of a `#!Map`'s table, under the columns its first line names, and
   * those of them whose rating the reader may set (InterpreterMap.withPages, `pages=Restaurant`, since
   * 2026-12-28). Of the pages the reader may see, as every query is.
   *
   * A column is filled by its name, the names a `#!Map` knows its columns by: `Score` with the page's
   * `ratingValue`, `Tag` with its `keywords`, `Category` with what it serves, `Address` with its address,
   * `Comment` with its review's words, `영업시간` with its opening hours as a reader reads them and `Web`
   * with its `url`. Any other column is empty: a page has no word for it. They are the properties the
   * owner's restaurants were moved to pages by (wiki page ToDo InterpreterQuery Map), so a place reads the
   * same on the map whether it is still a row or already a page.
   */
  def places(classes: Seq[String], header: Seq[String])(implicit wikiContext: ContextWikiPage): (Seq[InterpreterMap.Location], Set[String]) = {
    val columns = InterpreterMap.Columns()
    val cuisine = "servesCuisine"
    val (review, url) = ("reviewBody", "url")
    val spec = QueryEngine.Spec(classes, Seq.empty, Seq(PageRating.RatingValue, Keywords, cuisine, QueryEngine.AddressProp, review, OpeningHours.Key, url), None, None, Int.MaxValue, "map")
    val (rows, rateable) = wikiContext.withConnection { implicit connection =>
      val rows = answer(spec).rows
      (rows, rows.map(_.page).filter(page => PageRating.canRate(page)).toSet)
    }
    val locations = rows.map { row =>
      val hours = shown(row, OpeningHours.Key)
      val cells: Map[String, String] = Map(
        columns.name -> row.page,
        columns.score -> row.first(PageRating.RatingValue).getOrElse(""),
        columns.tag -> shown(row, Keywords).mkString(", "),
        columns.kind -> shown(row, cuisine).mkString(", "),
        columns.address -> address(row),
        columns.note -> shown(row, review).mkString(" "),
        columns.shorthandHours -> OpeningHours.lines(hours).map(OpeningHours.text).mkString(", "),
        "Web" -> shown(row, url).mkString(" "),
      )
      InterpreterMap.Location(
        name = row.page,
        exists = true,
        address = address(row),
        scoreRaw = row.first(PageRating.RatingValue).getOrElse(""),
        raw = header.map(column => cells.getOrElse(column, "")),
        defunct = defunct(row),
        hours = Some(hours.flatMap(OpeningHours.parse)),
      )
    }
    (locations, rateable)
  }

  /**
   * Whether a page says its place has gone out of business: it has a `dissolutionDate`, which is a day or,
   * when nobody wrote the day down, `?` (InterpreterSchema.UnknownDate).
   */
  private def defunct(row: Row): Boolean = row.first(QueryEngine.DissolutionDateProp).exists(_.trim.nonEmpty)

  /**
   * A small map of the place a page is of and of the places near it, for under the page (MacroNearbyPlaces,
   * since 2026-12-28): the pages of places and organizations the reader may see whose address is within
   * NearbyMetres of this one's, the nearest first and NearbyAtMost of them, drawn as a `#!Query` is drawn
   * as a map, which opens round the page's own place. "" for a page that is nowhere the map knows.
   *
   * None of them one that has gone out of business: they are places to go on to from here, and such a
   * one took the place of one that is still there. The page's own place is drawn whatever became of it.
   */
  def nearby(name: String)(implicit wikiContext: ContextWikiPage): String = {
    val spec = QueryEngine.Spec(Placed, Seq.empty, Seq(PageRating.RatingValue, "servesCuisine", QueryEngine.AddressProp), None, None, Int.MaxValue, "map")
    val found = wikiContext.withConnection { implicit connection =>
      placeOf(name).flatMap { here =>
        val rows = answer(spec).rows
        rows.find(_.page == name).map { own =>
          val at = models.tables.GeocodeCache.select(rows.map(address).filter(_.nonEmpty).distinct).map(point => point.address -> point.latLng).toMap
          val near = rows.filter(row => row.page != name && !defunct(row))
            .flatMap(row => at.get(address(row)).filterNot(_.lat.isNaN).map(point => row -> here.metresTo(point)))
            .filter(_._2 <= NearbyMetres).sortBy(_._2).take(NearbyAtMost).map(_._1)
          val those = own +: near
          (those, those.map(_.page).filter(page => PageRating.canRate(page)).toSet)
        }
      }
    }
    found.map { case (rows, rateable) => renderMap(spec, rows, rateable, InterpreterMap.Shebang(home = name.filterNot(_.isWhitespace)), mini = true) }.getOrElse("")
  }

  override def toSeqLink(content: String)(implicit wikiContext: ContextWikiPage): Seq[CalculatedLink] = Seq()
}
