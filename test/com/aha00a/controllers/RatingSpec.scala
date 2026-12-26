package com.aha00a.controllers

import anorm.SQL
import com.aha00a.tests.TestApplication
import com.aha00a.tests.TestSchema
import logics.SessionLogic
import models.WikiActors
import models.tables.Page
import models.tables.Site
import org.apache.pekko.actor.ActorSystem
import org.jsoup.Jsoup
import org.scalatest.BeforeAndAfterAll
import org.scalatestplus.play.PlaySpec
import org.scalatestplus.play.guice.GuiceOneAppPerSuite
import play.api.Application
import play.api.cache.SyncCacheApi
import play.api.db.Database
import play.api.inject.bind
import play.api.inject.guice.GuiceApplicationBuilder
import play.api.mvc.AnyContentAsEmpty
import play.api.mvc.Result
import play.api.test.FakeRequest
import play.api.test.Helpers._

import scala.concurrent.Future
import scala.jdk.CollectionConverters._

/**
 * A rating set from where it is shown: `POST /actions/rating`, and the button that sends it.
 *
 * What `PageRating.rate` does to a text is PageRatingSpec's. Here is who may ask, what a request
 * leaves in the page's history, and who is shown something to press: one of the site's admins who
 * may edit the page it would change, which in a list is a question about each row's page, not
 * about the list's.
 *
 * The admins, since 2026-12-18: the rating is the site's, and for the first day whoever might edit
 * a page could set it, on a wiki that lets every account edit.
 */
class RatingSpec extends PlaySpec with GuiceOneAppPerSuite with BeforeAndAfterAll {

  private val dbName = TestApplication.randomDbName("rating")
  private val actorSystem = ActorSystem(s"$dbName-actors")
  private val host = "rating.test"
  private implicit val site: Site = Site(81, "RatingWiki", "RatingWiki", host)

  override def fakeApplication(): Application =
    GuiceApplicationBuilder()
      .configure(TestApplication.baseConfiguration(dbName))
      .overrides(
        bind[SyncCacheApi].toInstance(new TestApplication.TestSyncCacheApi),
        bind[WikiActors].toInstance(WikiActors(actorSystem.deadLetters, actorSystem.deadLetters)),
      )
      .build()

  private def db: Database = app.injector.instanceOf[Database]

  private val film = "= Film\n[[[#!Schema Movie\nname\tFilm\n]]]\nSeen once.\n"
  private val rated = "= Rated\n[[[#!Schema Movie\nname\tRated\n]]]\n[[[#!Schema Rating\nratingValue\t9.0\n]]]\nSeen twice.\n"
  private val list = "= List\n[[[#!Query Movie\nshow\tratingValue\n]]]\n"

  override def beforeAll(): Unit = {
    super.beforeAll()
    db.withConnection { implicit connection =>
      TestSchema.createAll()
      Seq(
        s"INSERT INTO Site (seq, name, abbr, mainDomain) VALUES (81, 'RatingWiki', 'RatingWiki', '$host')",
        s"INSERT INTO SiteDomain (site, domain) VALUES (81, '$host')",
        // Everyone reads. One account edits every page, two others edit one of them.
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (81, '', 'All', '', 'All', 1)",
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (81, '', 'All', 'owner@example.com', 'Exact', 4)",
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (81, 'Rated', 'Exact', 'guest@example.com', 'Exact', 4)",
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (81, 'Rated', 'Exact', 'steward@example.com', 'Exact', 4)",
        "INSERT INTO `User` (seq, nickname) VALUES (1, 'admin')",
        "INSERT INTO UserEmail (`user`, email, isPrimary) VALUES (1, 'admin@example.com', TRUE)",
        "INSERT INTO `User` (seq, nickname) VALUES (82, 'owner')",
        "INSERT INTO UserEmail (`user`, email, isPrimary) VALUES (82, 'owner@example.com', TRUE)",
        "INSERT INTO `User` (seq, nickname) VALUES (83, 'guest')",
        "INSERT INTO UserEmail (`user`, email, isPrimary) VALUES (83, 'guest@example.com', TRUE)",
        "INSERT INTO `User` (seq, nickname) VALUES (84, 'steward')",
        "INSERT INTO UserEmail (`user`, email, isPrimary) VALUES (84, 'steward@example.com', TRUE)",
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (81, 'Rated', 'Exact', 'admin@example.com', 'Exact', 4)",
        // The site's admins are the owner and the steward. The guest edits the page the steward
        // edits, and is not one. The first account is the instance's administrator, and is in no
        // site's list.
        "INSERT INTO SiteAdmin (site, `user`) VALUES (81, 82)",
        "INSERT INTO SiteAdmin (site, `user`) VALUES (81, 84)",
        // What a save's calculation leaves for #!Query to read, written by hand: the actors are not running.
        "INSERT INTO CalculatedSchemaOrg (site, page, cls, prop, value) VALUES (81, 'Film', 'Movie', 'name', 'Film')",
        "INSERT INTO CalculatedSchemaOrg (site, page, cls, prop, value) VALUES (81, 'Rated', 'Movie', 'name', 'Rated')",
        "INSERT INTO CalculatedSchemaOrg (site, page, cls, prop, value) VALUES (81, 'Rated', 'Rating', 'ratingValue', '9.0')",
        "INSERT INTO CalculatedSchemaOrg (site, page, cls, prop, value) VALUES (81, 'Film', 'Movie', 'countryOfOrigin', 'KR')",
        "INSERT INTO CalculatedSchemaOrg (site, page, cls, prop, value) VALUES (81, 'Rated', 'Movie', 'countryOfOrigin', 'KR')",
        "INSERT INTO CalculatedSchemaOrg (site, page, cls, prop, value) VALUES (81, 'Rated', 'Movie', 'datePublished', '2019-05-30')",
        // What a page is, is a row with no property. Notes is an article, which nobody rates.
        "INSERT INTO CalculatedSchemaOrg (site, page, cls, prop, value) VALUES (81, 'Film', 'Movie', '', 'schema:Movie')",
        "INSERT INTO CalculatedSchemaOrg (site, page, cls, prop, value) VALUES (81, 'Rated', 'Movie', '', 'schema:Movie')",
        "INSERT INTO CalculatedSchemaOrg (site, page, cls, prop, value) VALUES (81, 'Notes', 'Article', '', 'schema:Article')",
        "INSERT INTO CalculatedSchemaOrg (site, page, cls, prop, value) VALUES (81, 'Notes', 'Article', 'countryOfOrigin', 'KR')",
        // One film with two actors and one with one. No list the engine draws shows a film's
        // actors, so these are in the one page that asks for them.
        "INSERT INTO CalculatedSchemaOrg (site, page, cls, prop, value) VALUES (81, 'Film', 'Movie', 'actor', 'An Actor')",
        "INSERT INTO CalculatedSchemaOrg (site, page, cls, prop, value) VALUES (81, 'Film', 'Movie', 'actor', 'Another Actor')",
        "INSERT INTO CalculatedSchemaOrg (site, page, cls, prop, value) VALUES (81, 'Rated', 'Movie', 'actor', 'An Actor')",
        // A name with a nickname in it, as film credits write one.
        "INSERT INTO CalculatedSchemaOrg (site, page, cls, prop, value) VALUES (81, 'Film', 'Movie', 'character', 'Benjamin \"Ben\" Whittaker')",
      ).foreach(sql => SQL(sql).execute())
    }
    put("Film", film)
    put("Rated", rated)
    put("Notes", "= Notes\njust words\n")
    put("List", list)
    TestApplication.resetMemoryCaches()
  }

  override def afterAll(): Unit = {
    TestApplication.resetMemoryCaches()
    actorSystem.terminate()
    super.afterAll()
  }

  /** A page at revision 1, straight into the tables. */
  private def put(name: String, content: String): Unit = db.withConnection { implicit connection =>
    SQL("DELETE FROM PageMeta WHERE site = 81 AND name = {name}").on("name" -> name).execute()
    SQL("DELETE FROM Page WHERE site = 81 AND name = {name}").on("name" -> name).execute()
    SQL("INSERT INTO Page (site, name, revision, dateTime, `user`, remoteAddress, comment, content) VALUES (81, {name}, 1, NOW(), 1, '127.0.0.1', '', {content})")
      .on("name" -> name, "content" -> content).execute()
    SQL("INSERT INTO PageMeta (site, name, revision) VALUES (81, {name}, 1)").on("name" -> name).execute()
  }

  private def latest(name: String): Page = db.withConnection { implicit connection => Page.selectLastRevision(name).get }

  private def anonymous(method: String, url: String): FakeRequest[AnyContentAsEmpty.type] = FakeRequest(method, url).withHeaders(HOST -> host)

  private def as(nickname: String)(method: String, url: String): FakeRequest[AnyContentAsEmpty.type] = {
    val seq = Map("admin" -> 1, "owner" -> 82, "guest" -> 83, "steward" -> 84)(nickname)
    anonymous(method, url).withSession(SessionLogic.sessionKeySeq -> seq.toString, SessionLogic.sessionKeyNickname -> nickname)
  }

  private def rate(request: FakeRequest[AnyContentAsEmpty.type], name: String, value: String): Future[Result] =
    route(app, request.withFormUrlEncodedBody("name" -> name, "ratingValue" -> value)).get

  private def ratingOf(result: Future[Result]): Option[String] = (contentAsJson(result) \ "ratingValue").asOpt[String]

  "POST /actions/rating" should {
    "give a page its rating, as one more revision of the page" in {
      put("Film", film)
      val result = rate(as("owner")(POST, "/actions/rating"), "Film", "9")
      status(result) mustBe OK
      ratingOf(result) mustBe Some("9.0")
      val page = latest("Film")
      page.revision mustBe 2
      page.content mustBe "= Film\n[[[#!Schema Movie\nname\tFilm\n]]]\n[[[#!Schema Rating\nratingValue\t9.0\n]]]\nSeen once.\n"
      page.comment mustBe "Rating 9.0"
    }

    "save nothing when the rating is the one the page has" in {
      put("Rated", rated)
      val result = rate(as("owner")(POST, "/actions/rating"), "Rated", "9")
      status(result) mustBe OK
      ratingOf(result) mustBe Some("9.0")
      latest("Rated").revision mustBe 1
    }

    "change it, and take it out for an empty one" in {
      put("Rated", rated)
      ratingOf(rate(as("owner")(POST, "/actions/rating"), "Rated", "7.5")) mustBe Some("7.5")
      latest("Rated").content must include("ratingValue\t7.5")
      val removed = rate(as("owner")(POST, "/actions/rating"), "Rated", "")
      status(removed) mustBe OK
      ratingOf(removed) mustBe None
      val page = latest("Rated")
      page.revision mustBe 3
      page.content must not include "Rating"
      page.comment mustBe "Rating removed"
    }

    "say why a value is not a rating, and leave the page" in {
      put("Film", film)
      val result = rate(as("owner")(POST, "/actions/rating"), "Film", "eleven")
      status(result) mustBe BAD_REQUEST
      contentAsString(result) must include("eleven")
      status(rate(as("owner")(POST, "/actions/rating"), "Film", "11")) mustBe BAD_REQUEST
      status(rate(as("owner")(POST, "/actions/rating"), "Notes", "9")) mustBe BAD_REQUEST
      latest("Film").revision mustBe 1
      latest("Notes").revision mustBe 1
    }

    // The same answer for a page that is not there as for one the caller may not edit: which of
    // the two it is, is not theirs to learn.
    "refuse whoever may not edit the page" in {
      put("Film", film)
      status(rate(anonymous(POST, "/actions/rating"), "Film", "9")) mustBe FORBIDDEN
      status(rate(as("guest")(POST, "/actions/rating"), "Film", "9")) mustBe FORBIDDEN
      status(rate(as("steward")(POST, "/actions/rating"), "Film", "9")) mustBe FORBIDDEN
      status(rate(as("owner")(POST, "/actions/rating"), "NoSuchPage", "9")) mustBe FORBIDDEN
      latest("Film").revision mustBe 1
    }

    "let an admin rate the one page it may edit" in {
      put("Rated", rated)
      status(rate(as("steward")(POST, "/actions/rating"), "Rated", "8")) mustBe OK
      latest("Rated").content must include("ratingValue\t8.0")
    }

    // The rating is the site's. An account that may edit the page may still write the line in the
    // editor, as it may any other line; it is not asked for the site's rating here.
    "refuse an account that may edit the page and is not one of the site's admins" in {
      put("Rated", rated)
      status(rate(as("guest")(POST, "/actions/rating"), "Rated", "8")) mustBe FORBIDDEN
      latest("Rated").revision mustBe 1
      latest("Rated").content mustBe rated
    }

    "answer a request without its form as the caller's mistake" in {
      status(route(app, as("owner")(POST, "/actions/rating").withFormUrlEncodedBody("ratingValue" -> "9")).get) mustBe BAD_REQUEST
    }
  }

  "a rating in a #!Query list" should {
    def buttons(request: FakeRequest[AnyContentAsEmpty.type]) = {
      put("Rated", rated)
      Jsoup.parse(contentAsString(route(app, request).get)).select(".InterpreterQuery button.ratingEdit")
    }

    "be something to press for each page the reader may edit" in {
      val found = buttons(as("owner")(GET, "/w/List"))
      found.eachAttr("data-page") must contain theSameElementsAs Seq("Film", "Rated")
      found.select("[data-page=Rated]").attr("data-rating") mustBe "9.0"
      found.select("[data-page=Rated]").text mustBe "9.0"
      // An empty button, so the column still sorts an unrated page as one with no value.
      found.select("[data-page=Film]").attr("data-rating") mustBe ""
      found.select("[data-page=Film]").text mustBe ""
    }

    "be that for the one page only, for an admin that may edit one" in {
      buttons(as("steward")(GET, "/w/List")).eachAttr("data-page") must contain theSameElementsAs Seq("Rated")
    }

    // The owner of a wiki is often this one: the instance's administrator, whom no site lists.
    "be that for the instance's administrator, who is in no site's list of admins" in {
      buttons(as("admin")(GET, "/w/List")).eachAttr("data-page") must contain theSameElementsAs Seq("Rated")
      put("Rated", rated)
      status(rate(as("admin")(POST, "/actions/rating"), "Rated", "8.5")) mustBe OK
      latest("Rated").content must include("ratingValue\t8.5")
    }

    "be a number for an account that may edit the page and is not an admin" in {
      buttons(as("guest")(GET, "/w/List")).size mustBe 0
      Jsoup.parse(contentAsString(route(app, as("guest")(GET, "/w/List")).get)).select(".InterpreterQuery tbody td").eachText must contain("9.0")
    }

    "be a number and nothing more for a reader who may not" in {
      buttons(anonymous(GET, "/w/List")).size mustBe 0
      put("Rated", rated)
      val cells = Jsoup.parse(contentAsString(route(app, anonymous(GET, "/w/List")).get)).select(".InterpreterQuery tbody td")
      cells.eachText must contain("9.0")
      cells.select("a[href=/w/9.0]").size mustBe 0
    }
  }

  // Not a rating's matter either, but this site has the rows. A column is as narrow as its longest
  // word on a phone, and a cell of several names had one word of a name to a line: the stylesheet
  // gives such a cell a width, and has to be told which it is.
  "a cell of a #!Query table" should {
    "say that it holds several values when it does, and no other cell" in {
      put("Cast", "= Cast\n[[[#!Query Movie\nshow\tactor\tratingValue\n]]]\n")
      put("Rated", rated)
      val result = route(app, as("owner")(GET, "/w/Cast")).get
      status(result) mustBe OK
      val table = Jsoup.parse(contentAsString(result)).select(".InterpreterQuery table")
      def cells(page: String) = table.select(s"tbody tr:has(td:first-child a[href=/w/$page]) td")

      cells("Film").get(1).text mustBe "An Actor, Another Actor"
      cells("Film").get(1).hasClass("several") mustBe true
      cells("Rated").get(1).text mustBe "An Actor"
      cells("Rated").get(1).hasClass("several") mustBe false
      // Not the name, and not the rating, which is a button here.
      table.select("td.several").size() mustBe 1
    }

    // What a page is, as a column (`class`, 2026-12-25). Of the classes the query names it is the
    // ones the page declares: Rated has a Rating block too, and in a list of films and articles
    // it is a film. A query that names no class is told every one.
    "say what the row's page is, with a link to the class's own page" in {
      put("Kinds", "= Kinds\n[[[#!Query Movie Article\nshow\tclass\n]]]\n")
      put("EveryKind", "= EveryKind\n[[[#!Query\nwhere\tcountryOfOrigin\t=\tKR\nshow\tclass\n]]]\n")
      def table(list: String) = {
        val result = route(app, anonymous(GET, s"/w/$list")).get
        status(result) mustBe OK
        Jsoup.parse(contentAsString(result)).select(".InterpreterQuery table")
      }
      def cells(list: String, page: String) = table(list).select(s"tbody tr:has(td:first-child a[href=/w/$page]) td")

      table("Kinds").select("thead tr:first-child th").eachText().toArray.toSeq mustBe Seq("Name", "class")
      cells("Kinds", "Film").get(1).text mustBe "Movie"
      cells("Kinds", "Film").get(1).select("a").attr("href") mustBe "/w/schema:Movie"
      // The cell says that it is one, and the link which class's: the stylesheet keeps the link
      // whole and draws the class's mark before it (wiki.less; test/manual/rating-edit/).
      cells("Kinds", "Film").get(1).hasClass("queryClass") mustBe true
      cells("Kinds", "Film").get(1).select("a").hasClass("schema-movie") mustBe true
      cells("Kinds", "Rated").get(1).text mustBe "Movie"
      cells("Kinds", "Notes").get(1).text mustBe "Article"

      cells("EveryKind", "Film").get(1).text mustBe "Movie"
      cells("EveryKind", "Rated").get(1).text mustBe "Movie, Rating"
      cells("EveryKind", "Rated").get(1).hasClass("several") mustBe true
      cells("EveryKind", "Notes").get(1).text mustBe "Article"
    }
  }

  // As above, this site has the rows for it. The browser sorts and filters the table, and what it
  // does with these tbodies is test/manual/table-data-bars/'s: headings and pages were one tbody
  // until 2026-12-26, and a click on a column's heading scattered the groups.
  "a #!Query with groups" should {
    def drawn(name: String, lines: String) = {
      put(name, s"= $name\n[[[#!Query Movie\n$lines\n]]]\n")
      put("Rated", rated)
      val result = route(app, anonymous(GET, s"/w/$name")).get
      status(result) mustBe OK
      Jsoup.parse(contentAsString(result)).select(".InterpreterQuery")
    }

    "have each group's pages in a tbody of their own, under its heading in one that is not sorted" in {
      val table = drawn("Grouped", "show\tactor\ngroup\tdatePublished").select("table")
      val bodies = table.select("tbody")
      bodies.eachText().toArray.toSeq mustBe Seq("2019-05-30", "Rated An Actor", "—", "Film An Actor, Another Actor")
      // tablesorter's own name for a tbody it leaves where it is.
      bodies.asScala.map(_.className).toSeq mustBe Seq("tablesorter-infoOnly", "", "tablesorter-infoOnly", "")
      table.select("tbody.tablesorter-infoOnly > tr.queryGroup > th").eachAttr("colspan").toArray.toSeq mustBe Seq("2", "2")
      // By name inside each, for the column to be marked.
      table.attr("data-sorted-column") mustBe "0"
      table.attr("data-sorted-order") mustBe "0"
    }

    "have each group's pages in a list of their own, in the list view" in {
      val query = drawn("GroupedList", "group\tdatePublished\nview\tlist")
      query.select("h4.queryGroup, ul").asScala.map(e => e.tagName -> e.text).toSeq mustBe
        Seq("h4" -> "2019-05-30", "ul" -> "Rated", "h4" -> "—", "ul" -> "Film")
    }

    "be one tbody and one list without them" in {
      drawn("Ungrouped", "show\tactor").select("tbody").eachText().toArray.toSeq mustBe Seq("Film An Actor, Another Actor Rated An Actor")
      drawn("UngroupedList", "view\tlist").select("ul").eachText().toArray.toSeq mustBe Seq("Film Rated")
    }
  }

  // Nobody saves such a page: it is made up from its name (DefaultPageLogic), and until 2026-12-18
  // it was three columns of names, so a list of one country's films with their ratings had to be
  // written by hand, as a page of its own, for each country.
  private def rows(request: FakeRequest[AnyContentAsEmpty.type]) = {
    val result = route(app, request).get
    status(result) mustBe OK
    Jsoup.parse(contentAsString(result)).select(".InterpreterQuery table")
  }

  "the schema page of a class's pages that share a value" should {
    "be a table of them, the rated ones first, with when and by whom" in {
      put("Rated", rated)
      val table = rows(anonymous(GET, "/w/schema:Movie:countryOfOrigin:KR"))
      table.select("thead th").eachText().toArray.toSeq mustBe Seq("Name", "★", "datePublished", "director")
      table.select("tbody tr").eachText().toArray.toSeq mustBe Seq("Rated 9.0 2019-05-30", "Film")
      table.select("button.ratingEdit").size() mustBe 0
      // The rating column's heading is a star, narrow on a phone, with the property for its name.
      table.select("thead th.ratingHeading").attr("title") mustBe "ratingValue"
      table.select("thead th.ratingHeading").attr("aria-label") mustBe "ratingValue"
    }

    "have each rating to press, for an admin who may edit that row's page" in {
      rows(as("owner")(GET, "/w/schema:Movie:countryOfOrigin:KR")).select("button.ratingEdit").eachAttr("data-page").toArray.toSeq mustBe Seq("Rated", "Film")
      rows(as("steward")(GET, "/w/schema:Movie:countryOfOrigin:KR")).select("button.ratingEdit").eachAttr("data-page").toArray.toSeq mustBe Seq("Rated")
      rows(as("guest")(GET, "/w/schema:Movie:countryOfOrigin:KR")).select("button.ratingEdit").size() mustBe 0
    }
  }

  // A rating is in a block of its own, with a class of its own, so until 2026-12-26 no page met these two.
  "the schema page of a class's pages that share a value and a rating" should {
    "be a table of them, whichever block says each" in {
      put("Rated", rated)
      val table = rows(anonymous(GET, "/w/schema:Movie:countryOfOrigin:KR:ratingValue:9.0"))
      // Without the column in which every row would say the 9.0 asked for.
      table.select("tbody tr").eachText().toArray.toSeq mustBe Seq("Rated 2019-05-30")
      val none = Jsoup.parse(contentAsString(route(app, anonymous(GET, "/w/schema:Movie:countryOfOrigin:KR:ratingValue:1.0")).get))
      none.select(".InterpreterQuery table").size() mustBe 0
    }
  }

  // `schema:countryOfOrigin:KR`: whatever is from there, a heading for each class. Until 2026-12-18
  // each was names, and the table was a click away on the class's own page.
  "the schema page of every class's pages that share a value" should {
    "have under a rated class's heading the table that class's own page has, and names under any other" in {
      put("Rated", rated)
      val result = route(app, anonymous(GET, "/w/schema:countryOfOrigin:KR")).get
      status(result) mustBe OK
      val page = Jsoup.parse(contentAsString(result))

      page.select("h2").eachText().toArray.toSeq.map(_.toString.replaceFirst("""^[\d. ]+""", "")) mustBe Seq("Article", "Movie")
      val table = page.select(".InterpreterQuery table")
      table.size() mustBe 1
      table.select("thead th").eachText().toArray.toSeq mustBe Seq("Name", "★", "datePublished", "director")
      table.select("tbody tr").eachText().toArray.toSeq mustBe Seq("Rated 9.0 2019-05-30", "Film")
      page.select(".WikiColumns a[href=/w/Notes]").size() mustBe 1
      page.select(".WikiColumns a[href=/w/Film]").size() mustBe 0
    }

    "have each rating to press, for an admin who may edit that row's page" in {
      rows(as("owner")(GET, "/w/schema:countryOfOrigin:KR")).select("button.ratingEdit").eachAttr("data-page").toArray.toSeq mustBe Seq("Rated", "Film")
      rows(as("steward")(GET, "/w/schema:countryOfOrigin:KR")).select("button.ratingEdit").eachAttr("data-page").toArray.toSeq mustBe Seq("Rated")
      rows(as("guest")(GET, "/w/schema:countryOfOrigin:KR")).select("button.ratingEdit").size() mustBe 0
    }
  }

  // `schema:countryOfOrigin` and `schema:Movie:countryOfOrigin`: the values in use. Not a rating's
  // matter, but these are the pages that lead to the tables above, and this site has the rows.
  // Until 2026-12-19 each value was a heading over its pages' names.
  "the schema page of a property" should {
    def drawn(url: String) = {
      val result = route(app, anonymous(GET, url)).get
      status(result) mustBe OK
      Jsoup.parse(contentAsString(result))
    }

    "list each class's values with how many pages hold them, and name no page" in {
      val page = drawn("/w/schema:countryOfOrigin")
      page.select("h2").eachText().toArray.toSeq.map(_.toString.replaceFirst("""^[\d. ]+""", "")) mustBe Seq("Article", "Movie")
      page.select("h3").size() mustBe 0
      page.select(".WikiColumns li:has(a[href=/w/schema:Movie:countryOfOrigin:KR])").text mustBe "KR (2)"
      page.select(".WikiColumns li:has(a[href=/w/schema:Article:countryOfOrigin:KR])").text mustBe "KR (1)"
      page.select(".WikiColumns a[href=/w/Film]").size() mustBe 0
    }

    // schema.org's own words for the property name two other terms, each in [[ ]].
    "link the terms its description names, and draw no bracket" in {
      val page = drawn("/w/schema:countryOfOrigin")
      page.select("a[href=/w/schema:CreativeWork]").eachText().toArray.toSeq mustBe Seq("CreativeWork")
      page.select("a[href=/w/schema:contentLocation]").eachText().toArray.toSeq mustBe Seq("contentLocation")
      page.select("div[role=main], .wikiContent").text must not include "[["
    }

    "list one class's values the same way" in {
      val page = drawn("/w/schema:Movie:countryOfOrigin")
      page.select("h2").size() mustBe 0
      page.select(".WikiColumns li:has(a[href=/w/schema:Movie:countryOfOrigin:KR])").text mustBe "KR (2)"
      page.select(".WikiColumns a[href=/w/Film]").size() mustBe 0
    }

    // The quoted form of a link, which these pages write, ends at a quote. The first day such a
    // value was text with nowhere to go, and a wiki of films had 57 in `character` alone.
    "link a value that holds a quote, to the page that lists its pages" in {
      val items = drawn("/w/schema:Movie:character").select(".WikiColumns li")
      items.eachText().toArray.toSeq mustBe Seq("Benjamin \"Ben\" Whittaker (1)")
      items.select("a").attr("href") mustBe "/w/schema:Movie:character:Benjamin%20%22Ben%22%20Whittaker"

      val listed = rows(anonymous(GET, "/w/schema:Movie:character:Benjamin%20%22Ben%22%20Whittaker"))
      listed.select("tbody tr").eachText().toArray.toSeq mustBe Seq("Film")
    }
  }

  // `schema:Movie`: every film. The same table, for the same classes.
  "the schema page of a class" should {
    "be a table of its pages, the rated ones first, when the class is one this wiki rates" in {
      put("Rated", rated)
      val table = rows(anonymous(GET, "/w/schema:Movie"))
      table.select("thead th").eachText().toArray.toSeq mustBe Seq("Name", "★", "datePublished", "director")
      table.select("tbody tr").eachText().toArray.toSeq mustBe Seq("Rated 9.0 2019-05-30", "Film")
      rows(as("owner")(GET, "/w/schema:Movie")).select("button.ratingEdit").eachAttr("data-page").toArray.toSeq mustBe Seq("Rated", "Film")
    }

    "list its pages by name when it is not" in {
      val result = route(app, anonymous(GET, "/w/schema:Article")).get
      status(result) mustBe OK
      val page = Jsoup.parse(contentAsString(result))
      page.select(".InterpreterQuery").size() mustBe 0
      page.select("a[href=/w/Notes]").size() must be > 0
    }
  }

  "a page's own Rating block" should {
    def block(request: FakeRequest[AnyContentAsEmpty.type]) = {
      put("Rated", rated)
      Jsoup.parse(contentAsString(route(app, request).get)).select("dl[typeof=Rating] [property=ratingValue]")
    }

    "be something to press for an admin who may edit the page" in {
      val value = block(as("owner")(GET, "/w/Rated"))
      value.select("button.ratingEdit").attr("data-page") mustBe "Rated"
      value.select("button.ratingEdit").attr("data-rating") mustBe "9.0"
      block(as("steward")(GET, "/w/Rated")).select("button.ratingEdit").size mustBe 1
    }

    "be the number for an account that may edit the page and is not an admin" in {
      val value = block(as("guest")(GET, "/w/Rated"))
      value.text mustBe "9.0"
      value.select("button").size mustBe 0
    }

    // Until 2026-12-18 it was a link to a page called 9.0, which nobody had written.
    "be the number for one who may not, and a link to nothing" in {
      val value = block(anonymous(GET, "/w/Rated"))
      value.text mustBe "9.0"
      value.select("button").size mustBe 0
      value.select("a").size mustBe 0
    }

    "be only shown in a preview, where the editor has the text" in {
      val result = route(app, as("owner")(POST, "/preview").withFormUrlEncodedBody("name" -> "Rated", "text" -> rated)).get
      status(result) mustBe OK
      val document = Jsoup.parse(contentAsString(result))
      document.select("dl[typeof=Rating] [property=ratingValue]").text mustBe "9.0"
      document.select("button.ratingEdit").size mustBe 0
    }
  }

  "a page's list of the pages that point at it" should {
    // Under a page, a section names, by class and property, the pages whose schema values are this
    // page. A property schema.org has links to its schema: page, and so does one this wiki defines
    // in public/schema.org/custom.jsonld, as designer. One neither has -- a label copied from an
    // infobox, as Services -- has no such page, and until 2026-12-19 was a link to a 404 all the
    // same. It is a word now, as the #!Schema box shows it.
    "link a schema.org property and the wiki's own, and name an unknown one without a link" in {
      // Rows of their own, on a class nothing above lists.
      db.withConnection { implicit connection =>
        SQL("INSERT INTO CalculatedSchemaOrg (site, page, cls, prop, value) VALUES (81, 'Gadget', 'Product', 'brand', 'A Maker')").execute()
        SQL("INSERT INTO CalculatedSchemaOrg (site, page, cls, prop, value) VALUES (81, 'Gadget', 'Product', 'designer', 'A Maker')").execute()
        SQL("INSERT INTO CalculatedSchemaOrg (site, page, cls, prop, value) VALUES (81, 'Gadget', 'Product', 'Services', 'A Maker')").execute()
      }
      put("Gadget", "= Gadget\nmade by A Maker\n")
      put("A Maker", "= A Maker\nwho makes things\n")
      TestApplication.resetMemoryCaches()
      // The pages a reader may see are kept from the cases above, without these two; the page of a
      // property lists only the rows of pages among them.
      app.injector.instanceOf[SyncCacheApi].asInstanceOf[TestApplication.TestSyncCacheApi].clear()
      val result = route(app, anonymous(GET, "/w/A%20Maker")).get
      status(result) mustBe OK
      val html = contentAsString(result)
      html must include("href=\"/w/schema:brand\"")
      html must include("href=\"/w/schema:designer\"")
      html must not include "href=\"/w/schema:Services\""
      Jsoup.parse(html).text() must include("Services of Gadget")

      // And the page designer links to is there: what the wiki means by it, that it is the wiki's
      // own and which class it is for -- not a link to schema.org, where it is a 404 -- and its
      // values with how many pages hold each.
      val page = route(app, anonymous(GET, "/w/schema:designer")).get
      status(page) mustBe OK
      val property = contentAsString(page)
      property must include("이 위키가 정의한 property")
      property must include("href=\"/w/schema:ComputerLanguage\"")
      property must not include "https://schema.org/designer"
      Jsoup.parse(property).text() must include("A Maker (1)")
    }
  }
}
