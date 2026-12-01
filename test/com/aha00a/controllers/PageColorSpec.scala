package com.aha00a.controllers

import anorm.SQL
import com.aha00a.tests.TestApplication
import com.aha00a.tests.TestSchema
import logics.PageColor
import logics.wikis.interpreters.InterpreterSchema
import logics.wikis.interpreters.InterpreterSchema.ParseResult
import org.scalatest.BeforeAndAfterAll
import org.scalatestplus.play.PlaySpec
import org.scalatestplus.play.guice.GuiceOneAppPerSuite
import play.api.Application
import play.api.cache.SyncCacheApi
import play.api.inject.bind
import play.api.inject.guice.GuiceApplicationBuilder
import play.api.libs.json.JsArray
import play.api.test.FakeRequest
import play.api.test.Helpers._

/** A page's own colour, written as `themeColor` in its #!Schema block (logics.PageColor), and the
  * two endpoints that hand it to the browser: /api/links for the adjacent-pages graph and
  * /api/pagePreview for the link preview. Both read the rows the page calculation writes
  * (CalculatedSchemaOrg), so the spec writes those rows directly. A site of its own, because the
  * memory caches are shared by every spec in the JVM and keyed by site. */
class PageColorSpec extends PlaySpec with GuiceOneAppPerSuite with BeforeAndAfterAll {

  private val host = "page-color.test"

  override def fakeApplication(): Application =
    GuiceApplicationBuilder()
      .configure(TestApplication.baseConfiguration(TestApplication.randomDbName("page_color")))
      .overrides(bind[SyncCacheApi].toInstance(new TestApplication.TestSyncCacheApi))
      .build()

  override def beforeAll(): Unit = {
    super.beforeAll()
    app.injector.instanceOf[play.api.db.Database].withConnection { implicit connection =>
      TestSchema.createAll()
      Seq(
        s"INSERT INTO Site (seq, name, abbr, mainDomain) VALUES (63, 'PageColor', 'PageColor', '$host')",
        s"INSERT INTO SiteDomain (site, domain) VALUES (63, '$host')",
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (63, '', 'All', '', 'All', 255)",
        "INSERT INTO `User` (seq, nickname) VALUES (63, 'pagecolor')",
      ).foreach(sql => SQL(sql).execute())
      // Calculated just now, as far as a view can tell. The calculation's rows below are written by
      // hand, and a view asks for the calculation of a page not calculated recently
      // (PageLogic.isCalculatedRecently), which would replace them with what the page's text gives:
      // nothing, for most of these. Until 2026-12-01 the calculation stopped at its first query in
      // the specs; when it first ran to the end, Red's colour went before Film's page was drawn.
      def calculatedJustNow(name: String): Unit =
        SQL("INSERT INTO PageMeta (site, name, revision, dateUpdated) VALUES (63, {name}, 1, NOW())").on("name" -> name).execute()
      Seq("Hub", "Red", "Plain", "Broken", "Film", "Episode", "OwnFilm", "Grandchild", "Twin", "Amber", "LoopA", "LoopB", "Classy", "ClassyPart", "Booky").foreach { name =>
        SQL("INSERT INTO Page (site, name, revision, dateTime, `user`, remoteAddress, comment, content) VALUES (63, {name}, 1, NOW(), 63, '127.0.0.1', '', {name})")
          .on("name" -> name).execute()
        calculatedJustNow(name)
      }
      // Pages whose block is drawn: the infobox reads isPartOf from the block, not from stored rows.
      Seq(
        "Somewhere" -> "[[[#!Schema Movie\nname\tSomewhere\nisPartOf\tRed\n]]]",
        "Nowhere" -> "[[[#!Schema Movie\nname\tNowhere\nisPartOf\tPlain\n]]]",
        "Uncoloured" -> "[[[#!Schema Thing\nname\tUncoloured\nisPartOf\tPlain\n]]]",
      ).foreach { case (name, content) =>
        SQL("INSERT INTO Page (site, name, revision, dateTime, `user`, remoteAddress, comment, content) VALUES (63, {name}, 1, NOW(), 63, '127.0.0.1', '', {content})")
          .on("name" -> name, "content" -> content).execute()
        calculatedJustNow(name)
      }
      Seq("Red", "Plain", "Broken").foreach { name =>
        SQL("INSERT INTO CalculatedLink (site, src, dst, alias) VALUES (63, 'Hub', {name}, '')").on("name" -> name).execute()
      }
      // Hub declares two classes, so the calculation writes its colour once per class.
      Seq(
        ("Hub", "Person", "#0A0"),
        ("Hub", "Thing", "#00aa00"),
        ("Red", "Movie", "#E60012"),
        ("Broken", "Movie", "red; background: url(x)"),
      ).foreach { case (page, cls, value) =>
        SQL("INSERT INTO CalculatedSchemaOrg (site, page, cls, prop, value) VALUES (63, {page}, {cls}, 'themeColor', {value})")
          .on("page" -> page, "cls" -> cls, "value" -> value).execute()
      }
      // Inheritance: Film and Episode take Red's colour, OwnFilm keeps its own, Grandchild gets
      // nothing from Film (whose colour is inherited), Twin has two coloured parents and takes the
      // first by name, and LoopA and LoopB name each other without either having a colour.
      Seq(
        ("Film", "isPartOf", "Red"),
        ("Episode", "partOfSeries", "Red"),
        ("OwnFilm", "isPartOf", "Red"),
        ("OwnFilm", "themeColor", "#123456"),
        ("Grandchild", "isPartOf", "Film"),
        ("Twin", "isPartOf", "Red"),
        ("Twin", "isPartOf", "Amber"),
        ("Amber", "themeColor", "#ffbf00"),
        ("LoopA", "isPartOf", "LoopB"),
        ("LoopB", "isPartOf", "LoopA"),
      ).foreach { case (page, prop, value) =>
        SQL("INSERT INTO CalculatedSchemaOrg (site, page, cls, prop, value) VALUES (63, {page}, 'Movie', {prop}, {value})")
          .on("page" -> page, "prop" -> prop, "value" -> value).execute()
      }
      // The class layer: Movie has a colour (PageColor.ClassColours), Thing has none. Classy is
      // only a Movie, ClassyPart is a Movie that is part of Red (the topic wins), Booky is a Thing.
      Seq(("Classy", "Movie"), ("ClassyPart", "Movie"), ("Booky", "Thing")).foreach { case (page, cls) =>
        SQL("INSERT INTO CalculatedSchemaOrg (site, page, cls, prop, value) VALUES (63, {page}, {cls}, '', {value})")
          .on("page" -> page, "cls" -> cls, "value" -> s"schema:$cls").execute()
      }
      SQL("INSERT INTO CalculatedSchemaOrg (site, page, cls, prop, value) VALUES (63, 'ClassyPart', 'Movie', 'isPartOf', 'Red')").execute()
    }
    TestApplication.resetMemoryCaches()
    logics.AhaWikiCacheMemoryDomainSite.refresh()(app.injector.instanceOf[play.api.db.Database])
  }

  override def afterAll(): Unit = {
    TestApplication.resetMemoryCaches()
    super.afterAll()
  }

  "PageColor" should {
    "take #rgb and #rrggbb, lower-cased and long, and nothing else" in {
      PageColor.parse("#E60012") mustBe Some("#e60012")
      PageColor.parse(" #0a0 ") mustBe Some("#00aa00")
      PageColor.parse("red") mustBe None
      PageColor.parse("#e60012; background: url(x)") mustBe None
      PageColor.parse("#e6001") mustBe None
      PageColor.parse("rgb(1,2,3)") mustBe None
    }

    "give colours only to classes the vocabulary has, as valid colours" in {
      PageColor.ClassColours.keys.filterNot(logics.CalculatedSchemaOrg.mapClass.isDefinedAt).toSeq.sorted mustBe Seq()
      PageColor.ClassColours.values.filterNot(c => PageColor.parse(c).contains(c)).toSeq mustBe Seq()
    }

    "resolve own, then parents by name, then classes by name, asking for parents only when needed" in {
      val parentColour = Map("A" -> "#aaaaaa", "B" -> "#bbbbbb")
      PageColor.resolve(Some("#123456"), Seq("A"), _ => fail("asked for a parent's colour"), Seq("Movie")) mustBe Some("#123456")
      PageColor.resolve(None, Seq("B", "A"), parentColour.get, Seq("Movie")) mustBe Some("#aaaaaa")
      PageColor.resolve(None, Seq("C"), parentColour.get, Seq("Thing", "Person", "Movie")) mustBe PageColor.ClassColours.get("Movie")
      PageColor.resolve(None, Seq(), parentColour.get, Seq("Thing")) mustBe None
    }

    "take the first valid themeColor of a block" in {
      PageColor.fromFields(Seq(Seq("name", "x"), Seq("themeColor", "nope", "#123"), Seq("themeColor", "#456"))) mustBe Some("#112233")
      PageColor.fromFields(Seq(Seq("name", "x"))) mustBe None
    }
  }

  "A #!Schema block" should {
    "leave themeColor out of the JSON-LD: schema.org has no such property" in {
      val json = InterpreterSchema.toJsonLdObject(ParseResult("Movie", Seq(Seq("name", "x"), Seq("themeColor", "#e60012")))).get
      (json \ "themeColor").toOption mustBe None
      (json \ "name").as[String] mustBe "x"
    }
  }

  "/api/links" should {
    "give each page's colour, and none for a page without a valid one" in {
      val result = route(app, FakeRequest(GET, "/api/links/Hub").withHeaders("Host" -> host)).get
      status(result) mustBe OK
      val links = contentAsJson(result).as[JsArray].value
      links.foreach(link => (link \ "srcColor").as[String] mustBe "#00aa00")
      links.map(link => (link \ "dst").as[String] -> (link \ "dstColor").as[String]).toMap mustBe Map(
        "Red" -> "#e60012",
        "Plain" -> "",
        "Broken" -> "",
      )
    }
  }

  "/api/pagePreview" should {
    "give the page's colour" in {
      (contentAsJson(route(app, FakeRequest(GET, "/api/pagePreview/Red").withHeaders("Host" -> host)).get) \ "color").as[String] mustBe "#e60012"
      (contentAsJson(route(app, FakeRequest(GET, "/api/pagePreview/Plain").withHeaders("Host" -> host)).get) \ "color").as[String] mustBe ""
    }

    "give the colour a page inherits from the page it is part of, one step only" in {
      def colour(page: String) =
        (contentAsJson(route(app, FakeRequest(GET, s"/api/pagePreview/$page").withHeaders("Host" -> host)).get) \ "color").as[String]
      colour("Film") mustBe "#e60012"
      colour("Episode") mustBe "#e60012"
      colour("OwnFilm") mustBe "#123456"
      colour("Grandchild") mustBe ""
      colour("Twin") mustBe "#ffbf00"
      colour("LoopA") mustBe ""
    }

    "give a page that has no colour and inherits none its class's colour" in {
      def colour(page: String) =
        (contentAsJson(route(app, FakeRequest(GET, s"/api/pagePreview/$page").withHeaders("Host" -> host)).get) \ "color").as[String]
      colour("Classy") mustBe PageColor.ClassColours("Movie")
      colour("ClassyPart") mustBe "#e60012"
      colour("Booky") mustBe ""
    }
  }

  "The infobox" should {
    "draw the colour inherited through the block's own isPartOf, else its class's" in {
      def page(name: String) = contentAsString(route(app, FakeRequest(GET, s"/w/$name").withHeaders("Host" -> host)).get)
      page("Somewhere") must include ("""data-page-color="#e60012"""")
      // Its parent has no colour, so its class's; a Thing has none.
      page("Nowhere") must include (s"""data-page-color="${PageColor.ClassColours("Movie")}"""")
      page("Uncoloured") must not include ("data-page-color")
    }
  }

  "A page view" should {
    "name the page's colour as the browser's theme colour, and none when it has none" in {
      def page(name: String) = contentAsString(route(app, FakeRequest(GET, s"/w/$name").withHeaders("Host" -> host)).get)
      page("Red") must include ("""<meta name="theme-color" content="#e60012">""")
      page("Film") must include ("""<meta name="theme-color" content="#e60012">""")
      page("Plain") must not include ("theme-color")
    }
  }
}
