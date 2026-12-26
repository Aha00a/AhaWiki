package logics

import com.aha00a.commons.Implicits._
import com.aha00a.commons.utils.EnglishCaseConverter
import logics.wikis.PageNameLogic
import logics.wikis.WikiSnippet
import models.ContextWikiPage
import scalaz.LazyOption._
import scalaz._

import java.sql.Connection
import scala.util.matching.Regex

object DefaultPageLogic {

  private val regexSchemaColon: Regex = """^schema:(.+)$""".r
  private val regexSchemaFacet: Regex = """^schema:([^:]+):(.+)$""".r

  private def isSchemaClass(term: String): Boolean = term.nonEmpty && term(0).isUpper && CalculatedSchemaOrg.mapAll.isDefinedAt(term)
  private def isSchemaProperty(term: String): Boolean = term.nonEmpty && term(0).isLower && CalculatedSchemaOrg.mapAll.isDefinedAt(term)

  /**
   * What a schema name of more than one term narrows to. With the two single-term pages the names
   * make one system, each term a filter on CalculatedSchemaOrg:
   *
   * schema:TVSeries                    the class
   * schema:publisher                   the property, in every class
   * schema:TVSeries:publisher          the property in one class, by value
   * schema:publisher:JTBC              one value, in every class
   * schema:TVSeries:publisher:JTBC     one value in one class
   *
   * and since 2026-12-26, after a value, another property and its value, up to MaxConditions in all:
   *
   * schema:genre:무협:countryOfOrigin:KR              the pages that have them all, in every class
   * schema:BookSeries:genre:무협:countryOfOrigin:KR   the same in one class
   *
   * The case of the first term tells the third name from the fourth; the vocabulary spells every
   * class with a capital and every property without. A value may hold colons -- «Avengers:
   * Doomsday», an address -- so a colon ends one only where a property's name and another colon
   * come right after it. `more` is the conditions after the first, each once.
   */
  case class SchemaFacet(cls: Option[String], prop: String, value: Option[String], more: Seq[(String, String)] = Seq.empty) {
    def propertyName: String = "schema:" + (cls.toSeq :+ prop).mkString(":")
    def withValue(v: String): String = s"$propertyName:$v"
    /** Every condition: a property and the value a page has to have in it. */
    def having: Seq[(String, String)] = value.map(prop -> _).toSeq ++ more
    /** The name with the conditions in one order, whichever they were written in: by property, then value. */
    def canonicalName: String = "schema:" + (cls.toSeq ++ having.sorted.flatMap { case (p, v) => Seq(p, v) }).mkString(":")
  }

  /**
   * How many conditions a name may hold; one with more is no page. A list is as short as it gets
   * after three or four. For some hours of 2026-12-26 there was no limit, and each condition read every
   * row of its property: `:actor:a` written 254 times fits an address, and would have filled the
   * memory of the process with one request, from anyone.
   */
  val MaxConditions = 8

  // Where a value may end and another condition begin: a property's name between two colons.
  private val regexNextCondition: Regex = """:([a-z][A-Za-z0-9]*):(?=.)""".r

  /** The value a name goes on with after a property, and the conditions after that. */
  private def splitConditions(rest: String): (String, Seq[(String, String)]) = {
    val starts = regexNextCondition.findAllMatchIn(rest).filter(m => m.start > 0 && isSchemaProperty(m.group(1))).toSeq
    val ends = starts.map(_.start).drop(1) :+ rest.length
    (rest.take(starts.headOption.map(_.start).getOrElse(rest.length)),
      starts.zip(ends).map { case (m, end) => m.group(1) -> rest.substring(m.end, end) })
  }

  /**
   * The name a page is to be known by. Conditions written in another order are the same list at
   * another address, so a page of several says one of them is its own (the canonical link of
   * Wiki/view.scala.html). Any other name is its own.
   */
  def canonicalName(title: String): String =
    if (!title.startsWith("schema:")) title
    else parseSchemaFacet(title).filter(_.value.nonEmpty).map(_.canonicalName).getOrElse(title)

  /**
   * Whether such a name exists is decided from the vocabulary alone, the way a date exists whether
   * or not a page was saved under it. `isDefined` runs for every link to a missing page and has no
   * connection, so it cannot ask which values are in use; that is why a value nothing uses still
   * gets a page, and why that page lists the values that are in use instead of being empty.
   */
  def parseSchemaFacet(title: String): Option[SchemaFacet] = (title match {
    case regexSchemaFacet(first, rest) if isSchemaClass(first) =>
      val parts = rest.split(":", 2)
      Some(parts(0)).filter(isSchemaProperty).map(prop => parts.lift(1).filter(_.nonEmpty) match {
        case Some(value) => schemaFacet(Some(first), prop, value)
        case None => SchemaFacet(Some(first), prop, None)
      })
    case regexSchemaFacet(first, rest) if isSchemaProperty(first) => Some(schemaFacet(None, first, rest))
    case _ => None
  }).filter(_.having.size <= MaxConditions)

  private def schemaFacet(cls: Option[String], prop: String, rest: String): SchemaFacet = {
    val (value, more) = splitConditions(rest)
    SchemaFacet(cls, prop, Some(value), more.distinct.filterNot(_ == prop -> value))
  }

  // 기본 문서는 conf/Page/ 에 있고 클래스패스 루트의 Page/ 로 패키징된다.
  // 파일시스템 경로(app/assets/Page)로 읽으면 sbt stage/dist 배포본에서 동작하지 않는다.
  // conf/ 에 둔 이유는 app/assets/ 아래에 있으면 sbt-web 이 웹 에셋으로 패키징해
  // /assets/Page/FrontPage 로 원본이 그대로 노출되기 때문이다.
  //
  // The folder holds no folders, so a name with a slash is none of its files. Until 2026-12-26 the name
  // went into the path as it came, and `/w/..%2Froutes` drew conf/routes as a page, as it would have
  // any file of conf/ whose name one knew.
  private def defaultPageResource(title: String): Option[String] =
    Some(title).filter(t => t.nonEmpty && t != "." && t != ".." && !t.exists(c => c == '/' || c == '\\')).map(t => s"Page/$t")

  // Every link to a page that does not exist asks this, and asking the class loader means looking
  // through the jars: 4% of a render's time (2026-10-07). What is on the classpath does not change
  // while the process runs, so each answer is kept. The names come from page text, so the map is
  // emptied rather than allowed to grow without end.
  private val defaultPageExistsByTitle = new java.util.concurrent.ConcurrentHashMap[String, java.lang.Boolean]()
  private val defaultPageExistsMaxEntries = 10000

  private def defaultPageExists(title: String): Boolean = {
    if (defaultPageExistsByTitle.size() > defaultPageExistsMaxEntries) defaultPageExistsByTitle.clear()
    defaultPageExistsByTitle.computeIfAbsent(title, t => defaultPageResource(t).exists(getClass.getClassLoader.getResource(_) != null))
  }

  private def readDefaultPage(title: String): Option[String] =
    defaultPageResource(title).flatMap(path => Option(getClass.getClassLoader.getResourceAsStream(path)))
      .map(is => com.aha00a.commons.utils.Using(scala.io.Source.fromInputStream(is)(scala.io.Codec.UTF8))(_.mkString))

  /** A file under conf/Page/, as opposed to a page made up from the shape of its name. */
  def isShippedPage(title: String): Boolean = defaultPageExists(title)

  /** The year a day, month or year page is about. A name without a year (`--07-10`) has none. */
  def calendarYear(title: String): Option[Int] = {
    import com.aha00a.commons.utils.DateTimeUtil

    title match {
      case DateTimeUtil.regexIsoLocalDate(y, _, _) => Some(y.toInt)
      case DateTimeUtil.regexYearDashMonth(y, _) => Some(y.toInt)
      case DateTimeUtil.regexYear(y) => Some(y.toInt)
      case _ => None
    }
  }

  /**
   * Whether a calendar page nobody saved is near enough to the site's own dates to be drawn: from
   * the earliest year a saved page is named after, or this year, to a year past the latest. Every
   * day page links its neighbours and every month and year page the next one, so without an end a
   * reader that ignores nofollow walks the calendar forever; 2026-11-08 one did. The yearless
   * names are a finite set and need no end. Dev Page has the rest.
   */
  def isWithinCalendarSpan(title: String, savedNames: Iterable[String], thisYear: Int): Boolean =
    calendarYear(title).forall { year =>
      val years = savedNames.flatMap(calendarYear).toSeq :+ thisYear
      years.min <= year && year <= years.max + 1
    }

  /** Whether a page is about a day, a month or a year, of one year (`2026-12-26`) or of every year (`--12-26`). */
  def isCalendarPage(title: String): Boolean = {
    import com.aha00a.commons.utils.DateTimeUtil

    title match {
      case DateTimeUtil.regexIsoLocalDate(_, _, _) => true
      case DateTimeUtil.regexYearDashMonth(_, _) => true
      case DateTimeUtil.regexYear(_) => true
      case DateTimeUtil.regexDashDashMonthDashDay(_, _) => true
      case DateTimeUtil.regexDashDashMonth(_) => true
      case _ => false
    }
  }

  def isDefined(title: String): Boolean = {
    title match {
      case _ if isCalendarPage(title) => true
      case "schema:Schema" => true
      case _ if parseSchemaFacet(title).isDefined => true
      case regexSchemaColon(schema) => CalculatedSchemaOrg.mapAll.isDefinedAt(schema)
      case _ => defaultPageExists(title)
    }
  }

  def getOption(title: String)(implicit wikiContext: ContextWikiPage, connection: Connection): LazyOption[String] = {
    import com.aha00a.commons.utils.DateTimeUtil
    import models.tables.Site

    implicit val site: Site = wikiContext.site

    title match {
      case DateTimeUtil.regexIsoLocalDate(_, _, _) =>
        lazySome(s"[[DayHeader]]\n")

      case DateTimeUtil.regexYearDashMonth(y, m) =>
        lazySome(
          s"""= [$y]-$m
             |[[NavigationYearMonth]]
             |[[InlineDays]]
             |""".stripMargin
        )

      case DateTimeUtil.regexYear(_) =>
        lazySome(
          s"""= $title
             |[[NavigationYear]]
             |[[Calendar]]
             |""".stripMargin
        )

      case DateTimeUtil.regexDashDashMonthDashDay(mm, dd) =>
        lazySome(
          s"""= $mm-$dd
             |[--$mm|$mm]-[---$dd|$dd]
             |[[OnThisDay]]
             |[[[#!Html
             |${renderMonthDaysTable(mm)}
             |]]]
             |""".stripMargin
        )

      case DateTimeUtil.regexDashDashMonth(mm) =>
        lazySome(
          s"""= [[MonthName]]
             |[[[#!Html
             |${renderMonthDaysTable(mm)}
             |]]]
             |""".stripMargin
        )

      case "schema:Schema" =>
        lazySome(schemaIndexPageContent)

      case _ if parseSchemaFacet(title).isDefined =>
        val facet = parseSchemaFacet(title).get
        lazySome(
          if (facet.more.isEmpty) schemaFacetPageContent(facet, schemaRowsOf(facet))
          else schemaConditionsPageContent(facet, conditionRowsOf(facet), declaring(facet))
        )

      case regexSchemaColon(schema) =>
        CalculatedSchemaOrg.mapAll.get(schema) match {
          case Some(schemaType) => lazySome(schemaPageContent(schema, schemaType))
          case None => lazyNone
        }

      case _ =>
        readDefaultPage(title) match {
          case Some(content) => lazySome(content)
          case None => lazyNone
        }
    }
  }

  private def renderMonthDaysTable(mm: String)(implicit wikiContext: ContextWikiPage): String = {
    import com.aha00a.commons.utils.DateTimeUtil
    import logics.wikis.interpreters.ahaMark.AhaMarkLink
    import logics.wikis.macros.MacroMonthName

    val lastDay: Int = DateTimeUtil.getLastDay(mm.toInt)
    val table = <table class="month wikiTableSimple">
      <thead>
        <tr>
          <th colspan="31">
            {MacroMonthName.toHtmlString(s"--$mm")}
          </th>
        </tr>
      </thead>
      <tbody>
        <tr>
          {(1 to lastDay).grouped(5).map(days =>
          <tr>
            {days.map(Some(_)).padTo(5, None).map(day =>
            <td>
              {day.map(d => scala.xml.XML.loadString(AhaMarkLink(f"--$mm-$d%02d", f"$d%02d").toHtmlString())).getOrElse("")}
            </td>
          )}
          </tr>
        )}
        </tr>
      </tbody>
    </table>

    table.toString()
  }

  private def schemaIndexPageContent(implicit wikiContext: ContextWikiPage, connection: Connection): String = {
    implicit val site: models.tables.Site = wikiContext.site
    val listSchemaOrg = models.tables.CalculatedSchemaOrg.selectWhereProp("")
    val listSchemaOrgWithPermission = listSchemaOrg.filter(s => wikiContext.setPageNameByPermission.contains(s.page))
    val mapSchemaOrg = listSchemaOrgWithPermission.groupBy(_.cls)

    s"""= Schema
       |${pageCount(listSchemaOrgWithPermission)}
       |${CalculatedSchemaOrg.renderExistingPages(mapSchemaOrg.view.mapValues(s => s.map(_.page)).toMap)}
       |""".stripMargin
  }

  private def schemaPageContent(schema: String, schemaType: CalculatedSchemaOrg.SchemaType)(implicit wikiContext: ContextWikiPage, connection: Connection): String =
    if(schema(0).isUpper) schemaClassPageContent(schema, schemaType)
    else schemaPropertyPageContent(schema, schemaType)

  // schema.org writes code in a line between three backticks. Two of them are this wiki's Copyable,
  // so ```src``` was drawn as a field holding «`src» and a backtick after it. One means the same
  // to Markdown, and nothing else to the wiki.
  private val regexCodeInComment: Regex = """```([^`\n]+)```""".r

  // schema.org names another term in a description as [[term]]. Not when a ( follows: that is a
  // Markdown link whose words are in brackets, `[[satirical]](https://...)`, of which the
  // vocabulary has one. For an hour on a canary it was taken for a term, and its address was
  // left on the page as text.
  private val regexTermInComment: Regex = """\[\[([^\[\]]+)]](?!\()""".r

  /**
   * A description with the terms it names linked, each to its own page. 352 of the vocabulary's
   * descriptions name one, and until 2026-12-19 a term's page drew the brackets as they are
   * written.
   *
   * A term is linked when its page exists (isDefined), which is asked of the vocabulary. One with
   * no page is left as its word: one of those named, `relatedMediaReview`, is not in the
   * vocabulary.
   *
   * The link is HTML. The block is Markdown, which draws the wiki's own link markup as text; and a
   * Markdown link, which this wrote for its first hour, is drawn as text too wherever the
   * description is itself HTML -- FinancialIncentive's is three `<p>`s, and read «the
   * [name](/w/schema:name) of the incentive». An anchor is drawn in both, and is nothing new
   * there: 52 descriptions hold HTML as schema.org wrote them, 64 anchors among it.
   *
   * It is a plain anchor, so it has no icon before it as a schema link elsewhere has. The wiki's
   * own link would have one, and needs a page being drawn to be made (AhaMarkLink).
   */
  def withTermsLinked(comment: String): String =
    regexTermInComment.replaceAllIn(comment, m => Regex.quoteReplacement {
      val term = m.group(1)
      if (isDefined(s"schema:$term")) s"""<a href="/w/${logics.wikis.PageNameUrl.encode(s"schema:$term")}">$term</a>""" else term
    })

  /**
   * What schema.org says of a term, which it writes in Markdown, as the block that draws it. Two
   * descriptions, incentiveAmount's and incentivizedItem's, have a `<p>` line and an example indented
   * right under it. HTML goes on until a blank line, so they are given one: the example is a code
   * block then, and not words in a row.
   */
  private def schemaCommentBlock(schemaType: CalculatedSchemaOrg.SchemaType): String = {
    val written = schemaType.comment.replaceAll("\\\\n", "\n").replace("</p>\n    ", "</p>\n\n    ")
    val comment = regexCodeInComment.replaceAllIn(written, m => Regex.quoteReplacement("`" + m.group(1) + "`"))
    "[[[#!Markdown\n" + withTermsLinked(comment) + "\n]]]"
  }

  /** How many pages the rows are of. A page is counted once, however many rows it has. */
  private def pagesOf(rows: Seq[models.tables.CalculatedSchemaOrg]): Int = rows.map(_.page).distinct.size

  private def pageCount(rows: Seq[models.tables.CalculatedSchemaOrg]): String = s"${pagesOf(rows)} page(s)."

  private val noPagesWithProperty = "No page has this property."
  private val noPagesWithValue = "No page has this value."
  private val noPagesWithAll = "No page has all of these values."

  // As many names as a preview lists. It shows some four hundred letters (Api.pagePreview).
  private val namesInSummary = 40

  // As much of a description as is kept, so that the count after it is among those letters too.
  // One term in twenty has more to say than that.
  private val commentInSummary = 300

  /**
   * What a link's preview says of a page made up from a `schema:` name, in a line or two. A term
   * says what schema.org says of it. Every name counts the pages behind it and names what its page
   * lists: the values of a property in a class, the pages of a value, the classes of schema:Schema.
   * Only what the reader may see is counted or named, as on the page itself.
   *
   * It is text and not markup: a value is whatever a page wrote in its #!Schema block, and is shown
   * as it was written.
   *
   * None for any other name, the other made-up pages included. A calendar, and the lists the engine
   * ships (TitleIndex, PageList), have no few words that say what is in them, and their whole page
   * is not drawn for a pointer passing over a link. Until 2026-12-18 a schema page had no preview
   * either: half the links of a film's page asked for one and were told there was no such page.
   */
  def schemaSummary(title: String)(implicit wikiContext: ContextWikiPage, connection: Connection): Option[String] = {
    import logics.wikis.interpreters.Interpreters
    implicit val site: models.tables.Site = wikiContext.site
    def visible(rows: Seq[models.tables.CalculatedSchemaOrg]) = rows.filter(s => wikiContext.setPageNameByPermission.contains(s.page))
    def named(rows: Seq[models.tables.CalculatedSchemaOrg], names: Seq[String]): String =
      (pageCount(rows) +: Seq(names.take(namesInSummary).mkString(", ")).filter(_.nonEmpty)).mkString(" ")

    title match {
      case "schema:Schema" =>
        val rows = visible(models.tables.CalculatedSchemaOrg.selectWhereProp(""))
        val classes = rows.groupBy(_.cls).toSeq.map { case (cls, of) => (cls, of.map(_.page).distinct.size) }.sortBy { case (cls, pages) => (-pages, cls) }
        Some(named(rows, classes.map { case (cls, pages) => s"${EnglishCaseConverter.pascalCase2TitleCase(cls)} ($pages)" }))

      case _ if parseSchemaFacet(title).isDefined =>
        val facet = parseSchemaFacet(title).get
        lazy val rows = schemaRowsOf(facet).filter(isInClassOf(facet))
        lazy val ofAll = pagesOfAll(facet, conditionRowsOf(facet), declaring(facet)).map(_._1).distinct.sorted
        lazy val matching = facet.value.fold(rows)(v => rows.filter(_.value == v))
        Some(
          if (facet.more.nonEmpty)
            if (ofAll.isEmpty) noPagesWithAll else s"${ofAll.size} page(s). ${ofAll.take(namesInSummary).mkString(", ")}"
          else if (rows.isEmpty) noPagesWithProperty
          else if (matching.isEmpty) noPagesWithValue
          else named(matching, (if (facet.value.isDefined) matching.map(_.page) else matching.map(_.value)).distinct.sorted)
        )

      case regexSchemaColon(schema) =>
        CalculatedSchemaOrg.mapAll.get(schema).map { schemaType =>
          val rows = visible(
            if (schema(0).isUpper) models.tables.CalculatedSchemaOrg.selectWhereClsIn(CalculatedSchemaOrg.classAndBelow(schema))
            else models.tables.CalculatedSchemaOrg.selectWhereProp(schema)
          )
          // The terms it names are links in the block by now, and a link's text is its words.
          val comment = Interpreters.toText(schemaCommentBlock(schemaType))
          val kept = if (comment.length <= commentInSummary) comment else comment.take(commentInSummary).trim + "..."
          (kept +: Seq(pageCount(rows)).filter(_ => rows.nonEmpty)).mkString(" ")
        }

      case _ => None
    }
  }

  /**
   * The line under a term's description saying where it is defined.
   *
   * schema.org's own terms link to their page there. Ours have no page there — that is the whole
   * reason they are in public/schema.org/custom.jsonld — so the same link would send the reader to
   * a 404, which is what these pages did from the moment defining the classes made them exist.
   *
   * A property of ours names the classes whose pages use it, which is what it has in place of a
   * parent (custom.jsonld). A class's parent is in the line over the description (schemaClassPaths),
   * and until that line was there, 2026-12-26, was named here.
   */
  private def schemaSourceLine(schemaType: CalculatedSchemaOrg.SchemaType): String =
    if (!CalculatedSchemaOrg.isCustom(schemaType.id))
      s"[https://schema.org/${schemaType.id}]"
    else if (schemaType.schemaType == "Property")
      s"""''schema.org 에 없어서 이 위키가 정의한 property 입니다. 쓰는 class 는 ${schemaType.domainIncludes.map(c => WikiSnippet.pageLink(s"schema:$c")).mkString(", ")} 입니다.''"""
    else
      "''schema.org 에 없어서 이 위키가 정의한 class 입니다.''"

  /**
   * The classes a class is under, the widest first, down to itself, each a link to its own page. A
   * class of several parents has a line for each way down to it -- Hospital has four -- and one
   * that is under none has nothing.
   *
   * It is on the class's own page alone. Until 2020 the box of every page said the line of its
   * classes.
   */
  def schemaClassPaths(schema: String): String =
    CalculatedSchemaOrg.getPathHierarchy(schema).filter(_.size > 1).map(_.map(classLink).mkString(" › ") + "\n").mkString("\n")

  private def schemaClassPageContent(schema: String, schemaType: CalculatedSchemaOrg.SchemaType)(implicit wikiContext: ContextWikiPage, connection: Connection): String = {
    implicit val site: models.tables.Site = wikiContext.site
    val classes = CalculatedSchemaOrg.classAndBelow(schema)
    val pages = models.tables.CalculatedSchemaOrg.selectWhereClsIn(classes).filter(s => wikiContext.setPageNameByPermission.contains(s.page))
    val properties = models.tables.CalculatedSchemaOrg.selectPropertiesWhereClsIn(classes).filter { case (page, _) => wikiContext.setPageNameByPermission.contains(page) }

    s"""= ${EnglishCaseConverter.pascalCase2TitleCase(schemaType.id)}
       |${schemaClassPaths(schema)}
       |${schemaCommentBlock(schemaType)}
       |${schemaSourceLine(schemaType)}
       |${schemaClassPropertiesSection(schema, properties)}
       |${schemaClassPagesSection(schema, pages)}
       |""".stripMargin
  }

  /**
   * The pages of a class and of those under it. `rows` say which page is which, already filtered to
   * what the reader may see.
   *
   * Under the heading of a class under it are its pages' names, a rated class's too: its table is
   * on the page the heading leads to, and one of CreativeWork's five tables would be longer than
   * everything else there.
   */
  def schemaClassPagesSection(cls: String, rows: Seq[models.tables.CalculatedSchemaOrg]): String =
    s"""== Pages (${pagesOf(rows)}) == #Pages
       |${ratedList(cls).getOrElse(ownThenBelow(cls, rows.map(row => row.page -> row.cls), "===", c => s"schema:$c")((_, pages) => WikiSnippet.pageColumns(pages)))}""".stripMargin

  /**
   * The pages of `cls` as `listOf` writes them, and then those of each class under it, the one with
   * the most first, under a heading: a link to the page `nameOf` names, and how many they are.
   * `pages` are each with the class it is listed for.
   *
   * Its own pages have a heading too when there are others below them. Until 2026-12-27 they stood
   * under «Pages (976)» alone, and the 38 of CreativeWork read as all that were shown of the 976.
   */
  private def ownThenBelow(cls: String, pages: Seq[(String, String)], heading: String, nameOf: String => String)(listOf: (String, Seq[String]) => String): String = {
    val pagesByClass = pages.groupMap(_._2)(_._1).map { case (c, of) => c -> of.distinct.sorted }
    val below = (pagesByClass - cls).toSeq.sortBy { case (c, of) => (-of.size, c) }
    val groups = pagesByClass.get(cls).map(cls -> _).toSeq ++ below
    groups.map { case (c, of) =>
      if (below.isEmpty) listOf(c, of) else WikiSnippet.classHeading(heading, nameOf(c), c, of.size, if (c == cls) "-Own" else "") + "\n" + listOf(c, of)
    }.mkString("\n")
  }

  /**
   * What a list of a class's pages shows beside their names, for the classes this wiki rates: the
   * rating, then when the work came out and who made it, in the properties that class has for
   * them. A list of films is then what a reader would have written a #!Query for -- and did, a page
   * for each country, until 2026-12-18. A class that is not here is listed by name.
   *
   * Written here and not set by each site, as a class's colour is (PageColor.ClassColours). The
   * five are the classes that had a rating when this was written.
   */
  val ListColumns: Map[String, Seq[String]] = {
    import logics.wikis.PageRating.RatingValue
    Map(
      "Movie" -> Seq(RatingValue, "datePublished", "director"),
      "TVSeries" -> Seq(RatingValue, "startDate", "author"),
      "Book" -> Seq(RatingValue, "datePublished", "author"),
      "BookSeries" -> Seq(RatingValue, "startDate", "author"),
      "ComicSeries" -> Seq(RatingValue, "startDate", "author"),
    )
  }

  /**
   * The pages of `cls` -- all of them, or those that have every property's value in `having` --
   * as the #!Query that lists them with ListColumns, the highest rating first. None when the class
   * has no such columns, or when the value cannot stand in a query's text: one that holds the end
   * of a block, a backtick, of which two make a code span there, or the word a query reads as today's
   * date. The value is one a page declared -- the caller has found it among the rows -- so it holds
   * no tab and no line break, which is all else a line of a query could trip on.
   *
   * It is a query in the page's text, not a table drawn here, so that Edit on such a page shows
   * what draws it and a site can save its own in its place. The property the page is about is left
   * out of the columns: every row would say the same in it. A query's `=` does not tell capitals
   * from small letters, so a page that wrote `kr` is listed with `KR`.
   */
  private def ratedList(cls: String, having: Seq[(String, String)] = Seq.empty): Option[String] =
    ListColumns.get(cls)
      .filterNot(_ => having.exists { case (_, value) => value.contains("]]]") || value.contains("[[[") || value.contains("`") || value == "today" })
      .map { columns =>
        (Seq(s"[[[#!Query $cls")
          ++ having.map { case (prop, value) => s"where\t$prop\t=\t$value" }
          ++ Seq(
            s"show\t${columns.filterNot(having.map(_._1).contains).mkString("\t")}",
            s"sort\t${logics.wikis.PageRating.RatingValue}\tdesc",
            s"limit\t${logics.wikis.QueryEngine.MaxLimit}",
            "]]]",
          )).mkString("\n")
      }

  /**
   * A value a page wrote, linked to what it names: the page of that name, or the address it is. An
   * address goes in the quoted form of a link, which holds one without a quote or a mark of markup;
   * any other is text.
   */
  private def valueLink(value: String): String =
    if (!PageNameLogic.isExternal(value)) WikiSnippet.pageLink(value, value)
    else if (value.contains('"') || WikiSnippet.asLiteralText(value) != value) WikiSnippet.asLiteralText(value)
    else s"""["$value" $value]"""

  /**
   * A property's values, sorted, each a link to the page that lists its pages -- `listedOn` names
   * that page -- and after it how many pages those are.
   *
   * Until 2026-12-19 each value was a heading with its pages' names under it, so the page of a
   * property was every page that has it, named again under as many headings as it has values, each
   * heading with its own Edit link and its own line in the contents. On aha00a.com the page of
   * `character` was 3.8MB under 4,660 headings and took three seconds; `name` was 1MB, since a
   * name is a value only its own page has. The names are a click away, on the page each value
   * links to, which lists them -- as a table of ratings where the class is rated.
   *
   * The link was to the value's own page (`KR`) and is now to the list (`schema:countryOfOrigin:KR`),
   * whose title links the value's page. The order is the values', as the headings' was, and not the
   * counts': most properties are dates and names, where one page has each value.
   */
  private def valueCounts(rows: Seq[models.tables.CalculatedSchemaOrg])(listedOn: (String, Seq[models.tables.CalculatedSchemaOrg]) => String): String =
    WikiSnippet.columns(rows.groupBy(_.value).toSeq.sortBy(_._1).map { case (value, of) =>
      s"${WikiSnippet.pageLink(listedOn(value, of), value)} (${pagesOf(of)})"
    })

  // A class and a property as links to their own pages, read as titles: Movie, Date Published.
  private def classLink(cls: String): String = WikiSnippet.pageLink(s"schema:$cls", EnglishCaseConverter.pascalCase2TitleCase(cls))
  private def propertyLink(facet: SchemaFacet): String = WikiSnippet.pageLink(facet.propertyName, EnglishCaseConverter.camelCase2TitleCase(facet.prop))

  /**
   * The properties a class's pages use, and those of the classes under it, each linking to that
   * class's page of it. `properties` are each with a page that has it. Labels the vocabulary does
   * not have are left out: they have no page to link to.
   *
   * In columns since 2026-12-26: the pages under CreativeWork use more than sixty on aha00a.com and
   * those under Thing more than a hundred, and they were a bullet each.
   */
  def schemaClassPropertiesSection(cls: String, properties: Seq[(String, String)]): String = {
    val links = properties.filter { case (_, prop) => isSchemaProperty(prop) }.groupMap(_._2)(_._1).toSeq.sortBy(_._1).map { case (prop, pages) =>
      s"${propertyLink(SchemaFacet(Some(cls), prop, None))} (${pages.distinct.size})"
    }
    if (links.isEmpty) "" else s"== Properties\n${WikiSnippet.columns(links)}"
  }

  /** The rows of the property `facet` names, in every class, of the pages the reader may see. */
  private def schemaRowsOf(facet: SchemaFacet)(implicit wikiContext: ContextWikiPage, connection: Connection): Seq[models.tables.CalculatedSchemaOrg] = {
    implicit val site: models.tables.Site = wikiContext.site
    models.tables.CalculatedSchemaOrg.selectWhereProp(facet.prop)
      .filter(s => wikiContext.setPageNameByPermission.contains(s.page))
  }

  /** Whether a row is of the class `facet` names or of one under it. Any row is, when it names none. */
  private def isInClassOf(facet: SchemaFacet): models.tables.CalculatedSchemaOrg => Boolean = {
    val classes = facet.cls.map(CalculatedSchemaOrg.classAndBelow(_).toSet)
    row => classes.forall(_(row.cls))
  }

  /**
   * The page of a [[SchemaFacet]]. `allRows` are the property's rows in every class, already filtered
   * to what the reader may see: not yet narrowed to the facet's class, and not to its value.
   *
   * `facet.value` comes from the URL, so it reaches the markup only as literal text. A link to a
   * value is built from the rows, which is to say from what a page declared.
   */
  def schemaFacetPageContent(facet: SchemaFacet, allRows: Seq[models.tables.CalculatedSchemaOrg]): String = {
    val rows = allRows.filter(isInClassOf(facet))
    // The title is the page's names, each a link to its own page: the class's, the property's, and
    // the page the value names. Until 2026-12-18 it was the three in plain words with colons
    // between, and a line under it that linked the first two.
    val names = facet.cls.map(classLink).toSeq :+ propertyLink(SchemaFacet(None, facet.prop, None))
    def title(more: String*): String = "= " + (names ++ more).mkString(" ")

    // The page a value is linked to lists the pages that are counted after it, and is one that is
    // linked from elsewhere already wherever there is such a one: the class's, when it has the value
    // itself; else that of the one class under it that has it; else that of every class, unless
    // there it has pages outside this class. Named with the class it was found in, each value would
    // have a page more for every class over that one -- on aha00a.com 54,000 addresses beside the
    // 19,000 there are, for the crawlers that follow every link (wiki page Dev Logs) -- and all but
    // 126 of them would list what another of its pages lists.
    lazy val pagesInEveryClass = allRows.groupBy(_.value).view.mapValues(pagesOf).toMap
    def listedOn(value: String, of: Seq[models.tables.CalculatedSchemaOrg]): String = {
      val classes = of.map(_.cls).distinct
      val cls = facet.cls.flatMap(asked =>
        if (classes.contains(asked)) Some(asked)
        else if (classes.size == 1) classes.headOption
        else Some(asked).filter(_ => pagesOf(of) < pagesInEveryClass(value))
      )
      SchemaFacet(cls, facet.prop, None).withValue(value)
    }

    facet.value match {
      case None =>
        s"""${title()}
           |
           |${if (rows.isEmpty) noPagesWithProperty else valueCounts(rows)(listedOn)}
           |""".stripMargin

      case Some(v) =>
        val matching = rows.filter(_.value == v)
        // A link only to a value some page wrote. Any other is from the address alone, and is text.
        val valueName = if (matching.nonEmpty) valueLink(v) else WikiSnippet.asLiteralText(v)
        // With a class, the other values of this class's property. Without one that is the
        // property's own page, which the title links.
        val allValues = facet.cls.map(_ => WikiSnippet.pageLink(facet.propertyName, "All values") + "\n\n").getOrElse("")
        val body =
          if (matching.nonEmpty)
            allValues + listOfPages(facet, matching.map(row => row.page -> row.cls))
          else if (rows.isEmpty)
            noPagesWithProperty
          else
            s"""$noPagesWithValue Values in use:
               |${valueCounts(rows)(listedOn)}""".stripMargin

        s"""${title(valueName)}
           |
           |$body
           |""".stripMargin
    }
  }

  /**
   * The pages that have the values `facet` names, each with the class it is listed for: a table of
   * their ratings, or their names.
   *
   * With a class, those of the class itself and then of each class under it. Without one, a heading
   * for each class that has the values, and under it what that class's own page lists. Until
   * 2026-12-18 that was names for every class, and the table was on the page the heading leads to.
   * One table for all of them it cannot be: the columns are each class's own (ListColumns).
   */
  private def listOfPages(facet: SchemaFacet, pages: Seq[(String, String)]): String = {
    def nameOf(cls: String): String = facet.copy(cls = Some(cls)).canonicalName
    def listOf(cls: String, of: Seq[String]): String = ratedList(cls, facet.having).getOrElse(WikiSnippet.pageColumns(of.distinct.sorted))
    facet.cls match {
      case Some(cls) => ratedList(cls, facet.having).getOrElse(ownThenBelow(cls, pages, "==", nameOf)(listOf))
      case None => pages.groupMap(_._2)(_._1).toSeq.sortBy(_._1).map { case (cls, of) =>
        s"""== ${WikiSnippet.pageLink(nameOf(cls), EnglishCaseConverter.pascalCase2TitleCase(cls))}
           |${listOf(cls, of)}
           |""".stripMargin
      }.mkString("\n")
    }
  }

  /** The rows of each condition of `facet`, in the order of `having`: of its value alone, in every class, of the pages the reader may see. */
  private def conditionRowsOf(facet: SchemaFacet)(implicit wikiContext: ContextWikiPage, connection: Connection): Seq[Seq[models.tables.CalculatedSchemaOrg]] = {
    implicit val site: models.tables.Site = wikiContext.site
    facet.having.map { case (prop, value) =>
      models.tables.CalculatedSchemaOrg.selectWherePropAndValue(prop, value)
        .filter(row => row.value == value && wikiContext.setPageNameByPermission.contains(row.page))
    }
  }

  /** The pages that declare the class `facet` names or one under it, each with what it declares, or none when it names none. */
  private def declaring(facet: SchemaFacet)(implicit wikiContext: ContextWikiPage, connection: Connection): Set[(String, String)] = {
    implicit val site: models.tables.Site = wikiContext.site
    models.tables.CalculatedSchemaOrg.selectWhereClsIn(CalculatedSchemaOrg.classAndBelow(facet.cls.toSeq: _*))
      .map(row => row.page -> row.cls).toSet
  }

  /**
   * The pages that have every condition of `facet`, each with the class to list it under. `rows` are
   * each condition's (conditionRowsOf), `declaring` what the pages in the facet's class declare.
   *
   * A page has a condition whichever of its blocks says it, as for a #!Query: a film's rating is in a
   * block of its own, of the class Rating, so `schema:Movie:countryOfOrigin:KR:ratingValue:9.0` found
   * nothing while both had to be in one. With no class asked for, a page is listed under those it has
   * the conditions in, and not under Rating when there is another.
   */
  private def pagesOfAll(facet: SchemaFacet, rows: Seq[Seq[models.tables.CalculatedSchemaOrg]], declaring: Set[(String, String)]): Seq[(String, String)] = {
    val matching = facet.having.zip(rows).map { case ((_, value), of) => of.filter(_.value == value) }
    val pages = matching.map(_.map(_.page).toSet).reduceOption(_ intersect _).getOrElse(Set.empty)
    facet.cls match {
      case Some(_) => declaring.filter { case (page, _) => pages(page) }.toSeq.sorted
      case None =>
        matching.flatten.filter(row => pages(row.page)).groupMap(_.page)(_.cls).toSeq.flatMap { case (page, classes) =>
          val (ratings, others) = classes.distinct.partition(_ == logics.wikis.PageRating.Cls)
          (if (others.isEmpty) ratings else others).map(page -> _)
        }.sorted
    }
  }

  /**
   * The page of a [[SchemaFacet]] with several conditions: the pages that have them all, as the
   * page of one value lists its own (listOfPages). `rows` and `declaring` are pagesOfAll's.
   *
   * The conditions come from the address, and nothing here links to a name with one more of them:
   * the pages of every pair of values would be links without end for a crawler to follow. With no
   * page that has them all, each condition is shown with how many pages have it, so that the one
   * mistyped can be told.
   */
  def schemaConditionsPageContent(facet: SchemaFacet, rows: Seq[Seq[models.tables.CalculatedSchemaOrg]], declaring: Set[(String, String)]): String = {
    val pages = pagesOfAll(facet, rows, declaring)
    val conditions = facet.having.zip(rows)
    val names = conditions.flatMap { case ((prop, value), of) =>
      val valueName = if (of.exists(_.value == value)) valueLink(value) else WikiSnippet.asLiteralText(value)
      Seq(propertyLink(SchemaFacet(None, prop, None)), valueName)
    }
    val declared = declaring.map(_._1)
    val body =
      if (pages.isEmpty)
        (noPagesWithAll +: "" +: conditions.map { case ((prop, value), of) =>
          val label = s"${EnglishCaseConverter.camelCase2TitleCase(prop)} $value"
          val matching = of.filter(row => row.value == value && (facet.cls.isEmpty || declared(row.page)))
          // The page of one value in a class lists what is in blocks of that class and of those under it.
          val cls = facet.cls.filter(_ => matching.forall(isInClassOf(facet)))
          val name =
            if (matching.nonEmpty) WikiSnippet.pageLink(SchemaFacet(cls, prop, None).withValue(value), label)
            else WikiSnippet.asLiteralText(label)
          s" * $name (${pagesOf(matching)})"
        }).mkString("\n")
      else listOfPages(facet, pages)
    s"""= ${(facet.cls.map(classLink).toSeq ++ names).mkString(" ")}
       |
       |$body
       |""".stripMargin
  }

  private def schemaPropertyPageContent(schema: String, schemaType: CalculatedSchemaOrg.SchemaType)(implicit wikiContext: ContextWikiPage, connection: Connection): String = {
    implicit val site: models.tables.Site = wikiContext.site
    val listSchemaOrg: List[models.tables.CalculatedSchemaOrg] = models.tables.CalculatedSchemaOrg.selectWhereProp(schema)
    val listSchemaOrgWithPermission = listSchemaOrg.filter(s => wikiContext.setPageNameByPermission.contains(s.page))

    s"""= ${EnglishCaseConverter.camelCase2TitleCase(schemaType.id)}
       |${schemaCommentBlock(schemaType)}
       |${schemaSourceLine(schemaType)}
       |${schemaPropertyValuesByClass(schema, listSchemaOrgWithPermission)}
       |""".stripMargin
  }

  /**
   * What the page of a property in every class lists: a heading for each class that has it, and
   * under it that class's values. `rows` are the property's rows, already filtered to what the
   * reader may see.
   */
  def schemaPropertyValuesByClass(prop: String, rows: Seq[models.tables.CalculatedSchemaOrg]): String =
    rows.groupBy(_.cls).toSeq.sortBy(_._1).map { case (cls, of) =>
      s"""== ${WikiSnippet.pageLink(s"schema:$cls:$prop", EnglishCaseConverter.pascalCase2TitleCase(cls))}
         |${valueCounts(of)((value, _) => SchemaFacet(Some(cls), prop, None).withValue(value))}
         |""".stripMargin
    }.mkString("\n")
}
