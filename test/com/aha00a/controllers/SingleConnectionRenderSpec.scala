package com.aha00a.controllers

import anorm.SQL
import com.aha00a.tests.TestApplication
import com.aha00a.tests.TestSchema
import logics.SessionLogic
import org.jsoup.Jsoup
import org.scalatest.BeforeAndAfterAll
import org.scalatestplus.play.PlaySpec
import org.scalatestplus.play.guice.GuiceOneAppPerSuite
import play.api.Application
import play.api.cache.SyncCacheApi
import play.api.inject.bind
import play.api.inject.guice.GuiceApplicationBuilder
import play.api.libs.json.Json
import play.api.test.CSRFTokenHelper._
import play.api.test.FakeRequest
import play.api.test.Helpers._

import scala.jdk.CollectionConverters._

/** A page view has to get by on the one connection it already holds.
  *
  * The view opens a connection and renders inside it. Macros used to open a second one for
  * themselves. With a pool of ten that is invisible until ten views are being drawn at once: each
  * holds one connection and waits for another that nobody can give back. Every macro then waited
  * out the pool's timeout and failed, pages took 20 to 47 seconds, and every other request got a
  * 500 -- three times in the week before 2026-10-03, each when one crawler opened many pages
  * together.
  *
  * A pool of one, which every spec has (TestApplication.baseConfiguration), makes that
  * deterministic: any second connection asked for while the first is held can never arrive.
  *
  * The site has a seq and host of its own, because the memory caches are shared by every spec in
  * the JVM and keyed by site. */
class SingleConnectionRenderSpec extends PlaySpec with GuiceOneAppPerSuite with BeforeAndAfterAll {

  private val dbName = TestApplication.randomDbName("single_connection")
  private val host = "single-connection.test"
  // A day this year: the calendar runs only as far as the dates the site uses, and this one has none.
  private val dayThisYear = s"/w/${java.time.LocalDate.now().getYear}-01-01"

  override def fakeApplication(): Application =
    GuiceApplicationBuilder()
      .configure(TestApplication.baseConfiguration(dbName) ++ Map(
        // Without them a #!Map block draws an error box instead of the map. The address is in
        // GeocodeCache below, so nothing asks Google for it -- an address missing there would.
        "AhaWiki.google.credentials.api.Geocoding.key" -> "spec-only",
        "AhaWiki.google.credentials.api.MapsJavaScriptAPI.key" -> "spec-only",
      ))
      .overrides(bind[SyncCacheApi].toInstance(new TestApplication.TestSyncCacheApi))
      .build()

  private val pageContent =
    """= Pool
      |pool-marker
      |
      |[[Backlinks]]
      |
      |[[SimilarPages]]
      |
      |[[TwinPages]]
      |
      |[[Include(Other)]]
      |
      |[[Years]]
      |
      |[[PageMap]]
      |
      |[[AhaWikiSiteList]]
      |
      |[User:writer]
      |
      |[[[#!Schema
      |Person
      |name	Writer
      |]]]
      |""".stripMargin

  private val mapContent = Seq(
    "#!Map home=Pool",
    Seq("Name", "Address", "Category", "Comment", "Score").mkString("\t"),
    Seq("Pool", "Somewhere 1", "Place", "map-marker", "10").mkString("\t"),
  ).mkString("\n")

  // A #!Query drawn as a map (view map, 2026-12-22): it reads the pages' facts and then draws as a
  // #!Map does, two uses of the connection one after the other.
  private val eateryContent = Seq(
    "[[[#!Schema Restaurant",
    "address\tSomewhere 1",
    "keywords\tlunch\tdinner",
    "openingHours\tSa,Su 12:00-23:00\tMo-Fr 17:00-23:00\tirregular",
    "]]]",
    "[[[#!Schema Rating",
    "ratingValue\t7.5",
    "reviewBody\tquery-map-marker",
    "]]]",
  ).mkString("\n")
  private val eateriesContent = Seq(
    "[[[#!Query Restaurant",
    "show\tratingValue\tkeywords\treviewBody\topeningHours",
    "sort\tratingValue\tdesc",
    "view\tmap",
    "]]]",
  ).mkString("\n")

  override def beforeAll(): Unit = {
    super.beforeAll()
    app.injector.instanceOf[play.api.db.Database].withConnection { implicit connection =>
      TestSchema.createAll()
      Seq(
        "INSERT INTO Site (seq, name, abbr, mainDomain) VALUES (61, 'SingleConnection', 'SingleConnection', 'single-connection.test')",
        "INSERT INTO SiteDomain (site, domain) VALUES (61, 'single-connection.test')",
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (61, '', 'All', '', 'All', 255)",
        "INSERT INTO `User` (seq, nickname) VALUES (61, 'writer')",
        "INSERT INTO Page (site, name, revision, dateTime, `user`, remoteAddress, comment, content) VALUES (61, 'Other', 1, NOW(), 61, '127.0.0.1', '', 'other-marker links to [Pool]')",
        "INSERT INTO PageMeta (site, name, revision) VALUES (61, 'Other', 1)",
      ).foreach(sql => SQL(sql).execute())
      SQL("INSERT INTO Page (site, name, revision, dateTime, `user`, remoteAddress, comment, content) VALUES (61, 'Pool', 1, NOW(), 61, '127.0.0.1', '', {content})")
        .on("content" -> pageContent).execute()
      SQL("INSERT INTO Page (site, name, revision, dateTime, `user`, remoteAddress, comment, content) VALUES (61, 'Pool', 2, NOW(), 61, '127.0.0.1', '', {content})")
        .on("content" -> s"${pageContent}second revision").execute()
      SQL("INSERT INTO PageMeta (site, name, revision) VALUES (61, 'Pool', 2)").execute()
      // A map page: InterpreterMap reads geocodes and link counts while it draws.
      SQL("INSERT INTO Page (site, name, revision, dateTime, `user`, remoteAddress, comment, content) VALUES (61, 'Places', 1, NOW(), 61, '127.0.0.1', '', {content})")
        .on("content" -> mapContent).execute()
      SQL("INSERT INTO PageMeta (site, name, revision) VALUES (61, 'Places', 1)").execute()
      SQL("INSERT INTO GeocodeCache (address, lat, lng) VALUES ('Somewhere 1', 37.55, 126.92)").execute()
      Seq("Eatery" -> eateryContent, "Eateries" -> eateriesContent).foreach { case (name, content) =>
        SQL("INSERT INTO Page (site, name, revision, dateTime, `user`, remoteAddress, comment, content) VALUES (61, {name}, 1, NOW(), 61, '127.0.0.1', '', {content})")
          .on("name" -> name, "content" -> content).execute()
        SQL("INSERT INTO PageMeta (site, name, revision) VALUES (61, {name}, 1)").on("name" -> name).execute()
      }
    }
    TestApplication.resetMemoryCaches()
    // In production the access-log filter resolves the site before the action opens its
    // connection, so the view never loads this cache itself. Specs run without filters.
    logics.AhaWikiCacheMemoryDomainSite.refresh()(app.injector.instanceOf[play.api.db.Database])
    // Each page calculated before anything renders it, as a saved page is in production. A view
    // asks for a calculation only of a page whose last one is old or of an older revision
    // (PageLogic.isCalculatedRecently), so nothing below changes a page between two renders of it.
    // Until 2026-12-01 a calculation stopped at its first query in the specs (H2Functions); when it
    // first ran to the end, one a view had asked for landed between the map case's two renders,
    // and only the second had the See Also its links give.
    implicit val wikiActors: models.WikiActors = app.injector.instanceOf[models.WikiActors]
    val calculator = app.injector.instanceOf[services.ServicePageCalculator]
    val site = models.tables.Site(61, "SingleConnection", "SingleConnection", host)
    Seq("Other", "Pool", "Places", "Eatery", "Eateries").foreach(name => calculator.calculate(site, name))
  }

  override def afterAll(): Unit = {
    TestApplication.resetMemoryCaches()
    super.afterAll()
  }

  // What a macro or block that could not get a connection leaves in the page.
  private def mustNotHaveStarved(html: String): Unit = {
    html must not include "failed - "
    html must not include "Connection is not available"
  }

  private def mustRenderWhole(html: String): Unit = {
    html must include("pool-marker")
    html must include("other-marker")
    mustNotHaveStarved(html)
  }

  private def get(path: String, loggedIn: Boolean, acceptLanguage: String = "") = {
    val request = FakeRequest(GET, path).withHeaders(HOST -> host)
      .withHeaders(Seq(ACCEPT_LANGUAGE -> acceptLanguage).filter(_._2.nonEmpty): _*)
    val withReader = if (loggedIn) request.withSession(SessionLogic.sessionKeySeq -> "61", SessionLogic.sessionKeyNickname -> "writer") else request
    // The edit, rename and delete screens draw a form, and a form wants the token the CSRF filter
    // would have added. Specs run without filters.
    route(app, withReader.withCSRFToken).get
  }

  "a page view" should {
    "render its macros, its include and its caches without asking the pool for a second connection" in {
      val result = get("/w/Pool", loggedIn = false)
      status(result) mustBe OK
      mustRenderWhole(contentAsString(result))
    }

    "do the same for a reader who is logged in" in {
      val result = get("/w/Pool", loggedIn = true)
      status(result) mustBe OK
      mustRenderWhole(contentAsString(result))
    }

    // Crawlers ask for these far more than readers do, and the 2026-09-28 burst had the edit
    // screen among its pool timeouts. Every one of them goes through Wiki.view.
    "draw a map page on the one connection too" in {
      for (loggedIn <- Seq(false, true)) withClue(s"loggedIn=$loggedIn: ") {
        val result = get("/w/Places", loggedIn)
        status(result) mustBe OK
        val html = contentAsString(result)
        html must include("map-marker")
        mustNotHaveStarved(html)
        // Its first line names the place it opens round.
        Jsoup.parse(html).select(".mapPlace.home .placeName").text mustBe "Pool Place"
      }
    }

    "draw a #!Query as a map on the one connection too, its pages placed and their values in the table" in {
      for (loggedIn <- Seq(false, true)) withClue(s"loggedIn=$loggedIn: ") {
        val result = get("/w/Eateries", loggedIn)
        status(result) mustBe OK
        val html = contentAsString(result)
        mustNotHaveStarved(html)
        html must include("query-map-marker")
        html must include("""<a href="/w/Eatery">Eatery</a>""")
        // What its script is told (public/js/AhaWiki.Map.js). It is placed by the stored coordinates
        // of its address, nudged a few metres either way.
        val drawn = Jsoup.parse(html)
        val data = Json.parse(drawn.select("script.mapData").first.data)
        val place = (data \ "places")(0)
        math.abs((place \ "lat").as[Double] - 37.55) must be < 0.0001
        (place \ "score").as[Double] mustBe 7.5
        // Its values, joined in the order a #!Query has them (sorted), and a drop-down whose
        // options are each value by itself.
        html must include("dinner, lunch")
        (data \ "filters" \ "anyOf").as[Map[String, Seq[String]]] mustBe Map("keywords" -> Seq("dinner", "lunch"))
        // Its card in the list: its rating, the page, and the note, the longest of what is shown.
        drawn.select(".mapPlace.score7 .mapBadge").text mustBe "7.5"
        drawn.select(".mapPlace .placeName a").attr("href") mustBe "/w/Eatery"
        drawn.select(".mapPlace .placeNote").text mustBe "query-map-marker"
        drawn.select(".mapTags button").asScala.map(_.attr("data-value")).toSeq mustBe Seq("dinner", "lunch")
        // Opening hours read (OpeningHours): a line for each set of days, Monday's first, what does
        // not read as written; the days it opens for the filter, whose options are the week's days
        // in its order; and when it is open, for «open now».
        html must include("""<td class="openingHours" data-days="1 2 3 4 5 6 7"><span class="openingHoursPart">월–금</span> <span class="openingHoursPart">17:00–23:00</span><br><span class="openingHoursPart">토·일</span> <span class="openingHoursPart">12:00–23:00</span><br>irregular</td>""")
        (data \ "filters" \ "days").as[Seq[String]] mustBe Seq("openingHours")
        (data \ "filters" \ "weekdays").as[Seq[String]] mustBe Seq("월", "화", "수", "목", "금", "토", "일")
        html must include("openingHours filter-select-nosort")
        (place \ "hours").as[Seq[Seq[Int]]].sortBy(_.head) mustBe (1 to 5).map(Seq(_, 17 * 60, 23 * 60)) ++ (6 to 7).map(Seq(_, 12 * 60, 23 * 60))
        html must include("1 page(s)")
        // Sorted by the rating, downwards: the table says so, for its column to be marked.
        html must include("""data-sorted-column="1" data-sorted-order="1"""")
      }
    }

    "draw a place's opening hours read, each hours the value it came from for RDFa" in {
      val html = contentAsString(get("/w/Eatery", loggedIn = false))
      html must include("""<span class="openingHoursPart">월–금</span> <span""")
      html must include("""content="Mo-Fr 17:00-23:00"""")
      html must include("""<span class="openingHoursPart">17:00–23:00</span></span></dd>""")
      html must include("""<span class="openingHoursPart">토·일</span> <span""")
      html must include("""content="Sa,Su 12:00-23:00"""")
      // What does not read is shown as written, and is not a link to a page of that name.
      html must include(">irregular</dd>")
      html must not include "/w/irregular"
      html must not include "/w/Mo-Fr"
      // The JSON-LD has the values as written: they are schema.org's own form.
      html must include("\"openingHours\":[\"Sa,Su 12:00-23:00\",\"Mo-Fr 17:00-23:00\",\"irregular\"]")
    }

    // scripts/compare-instances.sh sets aside a page that differs from itself, so until 2026-10-03,
    // when the map drew a dashless id and moved its markers at random, no page with a map had ever
    // been compared between two releases. The mask is the script's canon() rule, in Scala.
    "draw the same map on every render, apart from the per-render id" in {
      def render(): String = contentAsString(get("/w/Places", loggedIn = false))
        .replaceAll("[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}", "UUID")
      render() mustBe render()
    }

    "draw every other screen of a page on the one connection too" in {
      val screens = Seq(
        "/w/Pool?revision=1" -> OK,
        "/w/Pool?action=history" -> OK,
        "/w/Pool?action=diff&after=2" -> OK,
        "/w/Pool?action=blame" -> OK,
        "/w/Pool?action=raw" -> OK,
        "/w/Pool?action=edit" -> OK,
        "/w/Pool?action=edit&lineStart=1&lineEnd=3" -> OK,
        "/w/Pool?action=rename" -> OK,
        "/w/Pool?action=delete" -> OK,
        "/w/NoSuchPage" -> NOT_FOUND,
        dayThisYear -> OK,
        "/w/1001-01-01" -> NOT_FOUND,
        "/w/WikiStatistics" -> OK,
        "/w/NoSuchPage?action=edit" -> OK,
      )
      for ((path, expected) <- screens; loggedIn <- Seq(false, true)) withClue(s"$path loggedIn=$loggedIn: ") {
        val result = get(path, loggedIn)
        status(result) mustBe expected
        mustNotHaveStarved(contentAsString(result))
      }
    }

    // The editor's formatting help draws its examples with the renderer on every edit screen
    // (EditHelp.scala); what each one draws is EditHelpUnit's. Here: that they reach the page.
    // AHAWIKI_RENDER_DUMP writes the screen there, to look at it without a server.
    "put a drawn example of each formatting in the editor's help" in {
      val html = contentAsString(get("/w/Pool?action=edit", loggedIn = true, acceptLanguage = "ko-KR,ko;q=0.9,en;q=0.8"))
      Option(System.getenv("AHAWIKI_RENDER_DUMP")).filter(_.nonEmpty).foreach { path =>
        java.nio.file.Files.write(java.nio.file.Paths.get(path), html.getBytes("UTF-8"))
      }
      "class=\"editHelpRow\"".r.findAllIn(html).size mustBe logics.EditHelp.examples.size
      html must include("""data-markup=" * 항목""")
      html must include("""data-block="true"""")
      html must include("""data-kind="kanban"""")
      html must include("editHelpSearch")
      html must include("AhaWiki.EditHelpContext.js")
    }

    // In the browser's language, as the names of days are (MacroWeekdayName): Korean for a Korean
    // browser, English for any other. The search reads both, whichever is shown.
    // The frame every page wears, and a page view's own words (FrameText), in the same language.
    "write the navigation and a page's frame in the browser's language" in {
      val korean = contentAsString(get("/w/Pool", loggedIn = true, acceptLanguage = "ko-KR,ko;q=0.9"))
      val english = contentAsString(get("/w/Pool", loggedIn = true, acceptLanguage = "en-US,en;q=0.9"))
      korean must include("""<i class="fas fa-search"></i>찾기""")
      korean must include("만든 사람")
      korean must include(""""js.edit":"편집"""")
      english must include("""<i class="fas fa-search"></i>Search""")
      english must include("created by")
      english must include(""""js.edit":"Edit"""")
      english must not include "만든 사람"
      // The generated sections keep their ids whatever their titles say.
      if (english.contains("See-Also-Generated")) {
        english must include("See Also")
        korean must include("이어진 문서")
        korean must include("See-Also-Generated")
      }
    }

    "write the edit screen and its help in the browser's language" in {
      val korean = contentAsString(get("/w/Pool?action=edit", loggedIn = true, acceptLanguage = "ko-KR,ko;q=0.9"))
      korean must include("""<details class="editHelp" lang="ko">""")
      korean must include("서식 도움말")
      korean must include("""data-markup=" * 항목""")
      // The rest of the screen too (EditScreen), and the script's words handed to it.
      korean must include("""<input type="submit" value="저장"/>""")
      korean must include("<h1>편집 - ")
      korean must include(""""save.sameContent":"바뀐 내용이 없습니다."""")

      Option(System.getenv("AHAWIKI_RENDER_DUMP_EN")).filter(_.nonEmpty).foreach { path =>
        java.nio.file.Files.write(java.nio.file.Paths.get(path), contentAsString(get("/w/Pool?action=edit", loggedIn = true, acceptLanguage = "en-US,en;q=0.9")).getBytes("UTF-8"))
      }
      for (acceptLanguage <- Seq("en-US,en;q=0.9", "ja-JP,ja;q=0.9")) withClue(acceptLanguage) {
        val other = contentAsString(get("/w/Pool?action=edit", loggedIn = true, acceptLanguage = acceptLanguage))
        other must include("""<details class="editHelp" lang="en">""")
        other must include("Formatting help")
        other must include("""data-markup=" * item""")
        other must not include "서식 도움말"
        other must include("""data-search="표 table""")
        other must include("""<input type="submit" value="Save"/>""")
        other must include("<h1>Edit - ")
        other must not include "편집 요약"
      }
    }

    // What goes between the text and a grid, a link over a section opened by its Edit link and a
    // button in the editor of a whole page: the script shows it, with its words, where the text
    // is a block a grid opens (showGridSwitch of Wiki/edit.page.js; test/manual/editor-grid/
    // presses it). Until 2026-12-29 the page wrote the link there to see, as «Switch to Table
    // Editor», over text no grid opens; a whole page had none until the day after.
    "write the way to a grid hidden, one to a screen, for the script to show" in {
      val korean = contentAsString(get("/w/Pool?action=edit&lineStart=1&lineEnd=3", loggedIn = true, acceptLanguage = "ko-KR,ko;q=0.9"))
      korean must include("부분 편집 (L")
      korean must include("""<a href="#" class="toggleTableEditor" rel="nofollow" hidden></a>""")
      korean must include(""""switchToTable":"표 편집기로"""")
      val english = contentAsString(get("/w/Pool?action=edit&lineStart=1&lineEnd=3", loggedIn = true, acceptLanguage = "en-US,en;q=0.9"))
      english must include("Partial edit mode (L")
      english must include(""""switchToTable":"Switch to Table Editor"""")
      "class=\"toggleTableEditor\"".r.findAllIn(korean).size mustBe 1
      val whole = contentAsString(get("/w/Pool?action=edit", loggedIn = true))
      whole must include("""<button type="button" class="toggleTableEditor" hidden></button>""")
      "class=\"toggleTableEditor\"".r.findAllIn(whole).size mustBe 1
    }
  }

  "a page with no revision" should {
    "be indexed if it ships with the engine, and kept out if its name made it up" in {
      header("X-Robots-Tag", get("/w/WikiStatistics", loggedIn = false)) mustBe None
      header("X-Robots-Tag", get(dayThisYear, loggedIn = false)) mustBe Some("noindex, nofollow")
      header("X-Robots-Tag", get("/w/schema:Movie", loggedIn = false)) mustBe Some("noindex, nofollow")
    }

    // 2026-11-08 a scraper that ignores nofollow walked day pages into 2042 and back into 1992.
    "be not found if it is a date far from every date the site uses" in {
      val next = java.time.LocalDate.now().getYear + 1
      for (path <- Seq(s"/w/$next-12-31", s"/w/${next + 1}-01-01", s"/w/${next + 1}-01", s"/w/${next + 1}", "/w/1001-01-01"))
        withClue(s"$path: ") {
          status(get(path, loggedIn = false)) mustBe (if (path.contains(s"/$next-")) OK else NOT_FOUND)
        }
      status(get("/w/--01-01", loggedIn = false)) mustBe OK
    }
  }

  // What a browser asks for after a page, and what a crawler asks for besides pages.
  "the requests around a page view" should {
    "be answered on one connection as well" in {
      val paths = Seq(
        "/api/links/Pool",
        "/api/pagePreview/Pool",
        "/api/pageRevision/Pool",
        "/api/pageNames",
        "/api/pageMap",
        "/api/statistics",
        // Not /search and /api/change: their SQL is MySQL's and H2 will not run it. Both build
        // their context the same way, holding the connection. /api/statistics was the third
        // until 2026-11-21, when its counting moved out of SQL.
        "/sitemap.xml",
        "/robots.txt",
        "/r",
      )
      // Collected rather than stopping at the first, so that one run names every path that starves.
      val starved = for {
        path <- paths
        loggedIn <- Seq(false, true)
        problem <- scala.util.Try {
          val result = get(path, loggedIn)
          val body = contentAsString(result)
          if (status(result) >= INTERNAL_SERVER_ERROR) Some(s"answered ${status(result)}")
          else if (body.contains("failed - ") || body.contains("Connection is not available")) Some("drew a failure")
          else None
        }.recover { case e => Some(e.toString.take(80)) }.get
      } yield s"$path loggedIn=$loggedIn: $problem"

      starved mustBe empty
    }

    "draw the editor's preview on one connection" in {
      val result = route(app, FakeRequest(POST, "/preview").withHeaders(HOST -> host)
        .withFormUrlEncodedBody("name" -> "Pool", "text" -> pageContent)).get
      status(result) mustBe OK
      mustRenderWhole(contentAsString(result))
    }
  }

  // The five that write. Each opens a connection -- delete, deleteLastRevision and rename a
  // transaction -- and builds a context holding it, which reads permissions and the user through
  // the caches.
  "the requests that write" should {
    def post(path: String, form: (String, String)*) =
      route(app, FakeRequest(POST, path).withHeaders(HOST -> host)
        .withSession(SessionLogic.sessionKeySeq -> "61", SessionLogic.sessionKeyNickname -> "writer")
        .withFormUrlEncodedBody(form: _*)).get

    def lastRevision(name: String): Option[Int] =
      app.injector.instanceOf[play.api.db.Database].withConnection { implicit connection =>
        SQL("SELECT MAX(revision) FROM Page WHERE site = 61 AND name = {name}").on("name" -> name)
          .as(anorm.SqlParser.scalar[Int].singleOpt)
      }

    "save, append to the diary, rename and delete on one connection" in {
      // Each with the caches empty, as after a restart: the views above have filled them, and a
      // warm cache asks for no connection at all.
      def cold[A](f: => A): A = {
        TestApplication.resetMemoryCaches()
        logics.AhaWikiCacheMemoryDomainSite.refresh()(app.injector.instanceOf[play.api.db.Database])
        f
      }
      def save(revision: Int, text: String) =
        cold(status(post("/w/Written", "revision" -> revision.toString, "text" -> text, "comment" -> "spec")))

      save(0, "first") mustBe OK
      save(1, "second") mustBe OK
      lastRevision("Written") mustBe Some(2)

      cold(status(post("/actions/deleteLastRevision", "name" -> "Written"))) mustBe OK
      lastRevision("Written") mustBe Some(1)

      cold(status(post("/actions/rename", "name" -> "Written", "newName" -> "Moved"))) mustBe OK
      lastRevision("Moved") mustBe Some(1)

      cold(status(post("/actions/delete", "name" -> "Moved"))) mustBe OK
      lastRevision("Moved") mustBe None

      cold(status(post("/diary", "q" -> "diary-marker"))) mustBe SEE_OTHER
      lastRevision(java.time.LocalDate.now().toString) mustBe Some(1)
    }
  }
}
