package com.aha00a.controllers

import anorm.SQL
import com.aha00a.tests.HarnessFixture
import com.aha00a.tests.TestApplication
import com.aha00a.tests.TestSchema
import logics.AhaWikiCache
import logics.ApplicationConf
import logics.wikis.RenderingMode
import logics.wikis.interpreters.InterpreterQuery
import logics.wikis.interpreters.Interpreters
import models.ContextWikiPage
import models.RequestWrapper
import models.WikiActors
import models.tables.Site
import org.jsoup.Jsoup
import org.jsoup.nodes.Document
import org.scalatest.BeforeAndAfterAll
import org.scalatestplus.play.PlaySpec
import org.scalatestplus.play.guice.GuiceOneAppPerSuite
import play.api.Application
import play.api.cache.SyncCacheApi
import play.api.db.Database
import play.api.inject.bind
import play.api.inject.guice.GuiceApplicationBuilder
import play.api.libs.json.Json
import play.api.test.FakeRequest
import play.api.test.Helpers._

import java.nio.file.Paths
import scala.jdk.CollectionConverters._

/** The small map under a page that says where it is (MacroNearbyPlaces, since 2026-12-28): of the page's own
  * place and of the places near it, which nobody has to write. Which pages are near is the server's, and is
  * here; what the map does in a browser is `test/manual/map-layout/`'s, which draws what this writes.
  *
  * A site of its own, since the memory caches are the JVM's and keyed by site. Every address has its
  * coordinates in GeocodeCache, so nothing asks Google for one: a page whose address has none would, when
  * it is viewed, which is why no such page is here. */
class NearbyPlacesSpec extends PlaySpec with GuiceOneAppPerSuite with BeforeAndAfterAll {
  private implicit val site: Site = Site(97, "NearbyPlaces", "NearbyPlaces", "nearby-places.test")

  override def fakeApplication(): Application =
    GuiceApplicationBuilder()
      .configure(TestApplication.baseConfiguration(TestApplication.randomDbName("nearby_places")) ++ Map(
        "AhaWiki.google.credentials.api.Geocoding.key" -> "spec-only",
        "AhaWiki.google.credentials.api.MapsJavaScriptAPI.key" -> "spec-only",
      ))
      .overrides(bind[SyncCacheApi].toInstance(new TestApplication.TestSyncCacheApi))
      .build()

  private def db: Database = app.injector.instanceOf[Database]

  private val home = "가람 식당"
  // Where the home is, and a metre north and a metre east of it in degrees.
  private val (lat, lng, north, east) = (37.549, 126.913, 1 / 111195.0, 1 / 88157.0)

  // Page, class, how many metres north and east of the home it is, and its other values. Every one of them is made up.
  private val places: Seq[(String, String, Int, Int, Seq[(String, String)])] = Seq(
    (home, "Restaurant", 0, 0, Seq("ratingValue" -> "8.5", "servesCuisine" -> "한식")),
    ("나래 국수", "Restaurant", 35, 20, Seq("ratingValue" -> "9", "servesCuisine" -> "국수", "keywords" -> "밥", "reviewBody" -> "국물이 맑다",
      "openingHours" -> "Tu-Su 11:00-21:00", "url" -> "https://narae.example/")),
    ("다솜 카페", "CafeOrCoffeeShop", -90, 60, Seq("ratingValue" -> "7")),
    ("라온 이자카야 본점", "BarOrPub", 150, -140, Seq("ratingValue" -> "8", "servesCuisine" -> "일식")),
    ("마루 상사", "Corporation", -260, -180, Seq()),
    ("바다빛깔고운 돈까스집", "Restaurant", 380, 150, Seq("ratingValue" -> "6.5", "servesCuisine" -> "돈까스")),
    // Out of business, and nobody wrote down since when (InterpreterSchema.UnknownDate).
    ("폐업한 식당", "Restaurant", -500, -100, Seq("ratingValue" -> "8.2", "dissolutionDate" -> "?")),
    ("아라 부엌", "Restaurant", -300, 420, Seq("ratingValue" -> "9.9", "servesCuisine" -> "양식")),
    ("자람 빵집", "Bakery", 610, -90, Seq("ratingValue" -> "5")),
    ("차오름 서점", "BookStore", -700, -250, Seq()),
    ("하늘 공원", "Park", 850, 300, Seq()),
    // The tenth within a kilometre that is still there, the eleventh, and the first beyond it.
    ("소문난 분식", "Restaurant", 940, -260, Seq("ratingValue" -> "7.5", "servesCuisine" -> "분식")),
    ("끝자리 식당", "Restaurant", -700, -700, Seq("ratingValue" -> "7")),
    ("먼 식당", "Restaurant", 1100, 300, Seq("ratingValue" -> "8")),
    // Near, and not for a map: one the reader may not read, and a person.
    ("숨은 식당", "Restaurant", 60, 60, Seq("ratingValue" -> "9.5")),
    ("어느 사람", "Person", 20, -20, Seq()),
    // In another city.
    ("외딴 식당", "Restaurant", -266000, 198000, Seq("ratingValue" -> "7")),
  )
  private def addressOf(name: String): String = s"서울특별시 마포구 양화로 ${places.indexWhere(_._1 == name) * 7 + 11} (합정동)"

  override def beforeAll(): Unit = {
    super.beforeAll()
    db.withConnection { implicit connection =>
      TestSchema.createAll()
      Seq(
        "INSERT INTO Site (seq, name, abbr, mainDomain) VALUES (97, 'NearbyPlaces', 'NearbyPlaces', 'nearby-places.test')",
        "INSERT INTO SiteDomain (site, domain) VALUES (97, 'nearby-places.test')",
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (97, '', 'All', '', 'All', 1)",
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (97, '숨은 식당', 'Exact', '', 'All', 0)",
        "INSERT INTO `User` (seq, nickname) VALUES (97, 'nearbyplaces')",
      ).foreach(sql => SQL(sql).execute())
      // Calculated just now, as far as a view can tell, so that no view calculates them again and
      // replaces the rows below with what their text gives.
      for (name <- places.map(_._1) :+ "글만 있는 문서") {
        SQL("INSERT INTO Page (site, name, revision, dateTime, `user`, remoteAddress, comment, content) VALUES (97, {name}, 1, NOW(), 97, '127.0.0.1', '', 'words')")
          .on("name" -> name).execute()
        SQL("INSERT INTO PageMeta (site, name, revision, dateUpdated) VALUES (97, {name}, 1, NOW())").on("name" -> name).execute()
      }
      for ((name, cls, metresNorth, metresEast, values) <- places) {
        val address = addressOf(name)
        // A Korean address is kept with each of its beginnings (InterpreterSchema): the place is at the longest.
        for ((prop, value) <- Seq("address" -> "서울특별시", "address" -> "서울특별시 마포구", "address" -> address) ++ values)
          SQL("INSERT INTO CalculatedSchemaOrg (site, page, cls, prop, value) VALUES (97, {page}, {cls}, {prop}, {value})")
            .on("page" -> name, "cls" -> cls, "prop" -> prop, "value" -> value).execute()
        SQL("INSERT INTO GeocodeCache (address, lat, lng) VALUES ({address}, {lat}, {lng})")
          .on("address" -> address, "lat" -> (lat + metresNorth * north), "lng" -> (lng + metresEast * east)).execute()
      }
    }
    TestApplication.resetMemoryCaches()
    logics.AhaWikiCacheMemoryDomainSite.refresh()(db)
  }

  override def afterAll(): Unit = {
    TestApplication.resetMemoryCaches()
    super.afterAll()
  }

  private def request(path: String, language: String) =
    FakeRequest(GET, path).withHeaders(HOST -> site.mainDomain, ACCEPT_LANGUAGE -> language, "X-Forwarded-Proto" -> "https")

  private def view(name: String, language: String = "ko"): Document =
    Jsoup.parse(contentAsString(route(app, request(s"/w/$name", language)).get))

  /** What `[[NearbyPlaces]]` writes on a page, as the engine draws it there. */
  private def macroOn(name: String): String = drawnOn(name, "[[NearbyPlaces]]\n")

  /** A text as the engine draws it on a page. */
  private def drawnOn(name: String, text: String): String = {
    val context = new ContextWikiPage(Seq(name), RenderingMode.Normal)(
      db, WikiActors(null, null), app.injector.instanceOf[ApplicationConf], app.injector.instanceOf[AhaWikiCache],
      RequestWrapper()(request(s"/w/$name", "ko")), site)
    Interpreters.toHtmlString(text)(context)
  }

  private def names(page: Document): Seq[String] = page.select(".interpreterMap.mini .mapPlace .placeName > :first-child").asScala.map(_.text).toSeq

  private val near = Seq("나래 국수", "다솜 카페", "라온 이자카야 본점", "마루 상사", "바다빛깔고운 돈까스집", "아라 부엌", "자람 빵집", "차오름 서점", "하늘 공원", "소문난 분식")

  "a page of a place" should {
    "have under it a small map of its place and of the places near it, the nearest first and ten of them" in {
      val page = view(home)
      page.select("h3#Nearby-Places-Generated").text must endWith("주변 지도")
      page.select(".interpreterMap.mini").size mustBe 1
      page.select(".interpreterMap.mini.alone").size mustBe 0
      // The page's own place first, which the map opens round; then by how far they are.
      names(page) mustBe home +: near
      val data = Json.parse(page.select("script.mapData").first.data)
      (data \ "mini").as[Boolean] mustBe true
      (data \ "home").as[Int] mustBe 0
      page.select(".mapPlace").first.className mustBe "mapPlace home"
      page.select(".mapPlace.home .mapBadge").attr("aria-label") must startWith(s"$home 이 페이지의 장소")
    }

    "not have on it a place a kilometre away and more, the eleventh of those that are nearer, a person, or a page the reader may not read" in {
      val html = view(home).select(".interpreterMapBox").outerHtml
      for (absent <- Seq("먼 식당", "끝자리 식당", "어느 사람", "숨은 식당", "외딴 식당")) withClue(absent) { html must not include absent }
      InterpreterQuery.NearbyMetres mustBe 1000
      InterpreterQuery.NearbyAtMost mustBe near.size
    }

    // They are places to go on to from here. Until the night of 2026-12-28 one out of business was among the ten, in another's place.
    "nor one that has gone out of business, which is nearer than four of the ten; its own page has its map all the same" in {
      view(home).select(".interpreterMapBox").outerHtml must not include "폐업한 식당"
      val page = view("폐업한 식당")
      names(page).head mustBe "폐업한 식당"
      page.select(".mapPlace").first.className mustBe "mapPlace home"
      names(page).size must be > 1
    }

    "be drawn as out of business on a map of pages, where it is one of them: by its dissolutionDate, a day or none known" in {
      val page = Jsoup.parse(drawnOn(home, "[[[#!Query Restaurant\nview\tmap\n]]]\n"))
      page.select(".mapPlace.defunct .placeName > :first-child").asScala.map(_.text).toSeq mustBe Seq("폐업한 식당")
      // None is a place to visit yet: these are pages, and 아라 부엌's 9.9 is its rating.
      page.select(".mapKinds > button").asScala.map(_.text).toSeq mustBe Seq("모두 8", "가 본 곳 8", "폐업한 곳 1")
    }

    "draw each as a map draws it: by its rating, 9.9 too, and an organization with no rating as a place with none" in {
      val looks = view(home).select(".mapPlace").asScala.map(card => card.select(".placeName > :first-child").text -> card.className.stripPrefix("mapPlace ")).toMap
      looks("나래 국수") mustBe "score9"
      looks("아라 부엌") mustBe "score9"
      looks("마루 상사") mustBe "unscored"
    }

    "say so in the reader's language" in {
      view(home, "en").select("h3#Nearby-Places-Generated").text must endWith("Nearby on the Map")
    }

    "have the map alone when no place is near it" in {
      val page = view("외딴 식당")
      page.select(".interpreterMap.mini.alone").size mustBe 1
      names(page) mustBe Seq("외딴 식당")
    }

    "be near the places that are near it: what is the eleventh from one is the nearest from another" in {
      names(view("먼 식당")).take(3) mustBe Seq("먼 식당", "하늘 공원", "소문난 분식")
    }

    "be what the harness draws" in {
      val html = macroOn(home)
      val id = "data-map-id=\"([^\"]+)\"".r.findFirstMatchIn(html).get.group(1)
      // The id is another each time, and the space between the lines is the template's.
      val written = html.replace(id, "nearby").trim.replaceAll("\\s*\\n\\s*", "\n") + "\n"
      withClue(HarnessFixture.writeAgain(this)) {
        written mustBe HarnessFixture.read(Paths.get("test", "manual", "map-layout", "nearby.html"), written)
      }
    }
  }

  // One map of a table's rows and of the pages of a class (InterpreterMap.withPages, since 2026-12-28): the owner's restaurants
  // were a table read from a sheet, with a page beside it for each of those gone to often, and a second map of the pages.
  "a #!Map that names a class" should {
    lazy val page = {
      val table = Seq(
        Seq("Name", "Score", "Tag", "Category", "Address", "Comment", "영업시간", "Video", "Web"),
        // Yet to be visited, and with no page: a row is all there is of it.
        Seq("표에만 있는 곳", "", "술", "이자카야", addressOf("마루 상사"), "가 보고 싶다", "매일 17~24", "", "https://a.example/only"),
        // A row of a place that has a page too, which says other things of it.
        Seq("나래 국수", "1", "술", "옛 분류", addressOf("차오름 서점"), "옛 글", "", "https://a.example/video", "https://a.example/old"),
      ).map(_.mkString("\t")).mkString("\n")
      Jsoup.parse(drawnOn(home, s"[[[#!Map pages=Restaurant\n$table\n]]]\n"))
    }
    def listed: Seq[String] = page.select(".mapList > .mapPlace .placeName > :first-child").asScala.map(_.text).toSeq
    def row(name: String): Seq[String] =
      page.select(".tableArea tbody tr").asScala.find(_.child(0).text == name).map(_.children.asScala.map(_.text).toSeq).getOrElse(Seq.empty)

    "draw its rows and those pages on one map, each place once, and no page the reader may not read" in {
      listed.sorted mustBe (Seq("표에만 있는 곳", home, "나래 국수", "바다빛깔고운 돈까스집", "폐업한 식당", "아라 부엌", "소문난 분식", "끝자리 식당", "먼 식당", "외딴 식당")).sorted
      page.select(".tableArea tbody tr").size mustBe listed.size
    }

    "draw a place that is both a row and a page by its page, under the table's columns" in {
      // Name, Score, Tag, Category, Address, Comment, 영업시간, Video, Web.
      row("나래 국수").take(7) mustBe Seq("나래 국수", "9", "밥", "국수", addressOf("나래 국수"), "국물이 맑다", "화–일 11:00–21:00")
      val links = page.select(".tableArea tbody tr").asScala.find(_.child(0).text == "나래 국수").get.select("a[href^=http]").asScala.map(_.attr("href")).toSeq
      links must contain ("https://narae.example/")
      links must not contain ("https://a.example/old")
      page.select(".mapList > .mapPlace.score9 .placeName > :first-child").asScala.map(_.text).toSeq must contain ("나래 국수")
    }

    "read the hours of each as it writes them: a page's as schema.org does, a row's in its shorthand" in {
      val places = (Json.parse(page.select("script.mapData").first.data) \ "places").as[Seq[play.api.libs.json.JsValue]]
      def hoursOf(name: String) = (places(page.select(".mapList > .mapPlace").asScala.find(_.select(".placeName > :first-child").text == name).get.attr("data-i").toInt) \ "hours").asOpt[Seq[Seq[Int]]]
      // Tuesday to Sunday, from eleven to nine.
      hoursOf("나래 국수").map(_.map(_.head)) mustBe Some(Seq(2, 3, 4, 5, 6, 7))
      hoursOf("나래 국수").map(_.head.tail) mustBe Some(Seq(660, 1260))
      hoursOf("표에만 있는 곳").map(_.size) mustBe Some(7)
      hoursOf(home) mustBe None
    }

    "keep a row that has no page as it is written: one yet to visit, with its link" in {
      row("표에만 있는 곳").take(7) mustBe Seq("표에만 있는 곳", "", "술", "이자카야", addressOf("마루 상사"), "가 보고 싶다", "매일 17~24")
      // The row alone: a page with no rating and no visit that no row names is not one, and neither is 아라 부엌 with its 9.9.
      page.select(".mapList > .mapPlace.wish .placeName > :first-child").asScala.map(_.text).toSeq mustBe Seq("표에만 있는 곳")
      page.select(".tableArea tbody tr .circle.wish").size mustBe 1
    }

    "say which of the pages has gone out of business, and count the kinds over both" in {
      page.select(".mapList > .mapPlace.defunct .placeName > :first-child").asScala.map(_.text).toSeq mustBe Seq("폐업한 식당")
      page.select(".mapKinds > button").asScala.map(_.text).toSeq mustBe Seq("모두 9", "가 본 곳 8", "가 볼 곳 1", "폐업한 곳 1")
    }

    "draw a row whose page says no address by the row: the page is nowhere on a map" in {
      // A person's page has an address in the fixture; one with none is made of a page of words.
      db.withConnection { implicit connection =>
        SQL("INSERT INTO CalculatedSchemaOrg (site, page, cls, prop, value) VALUES (97, '글만 있는 문서', 'Restaurant', 'ratingValue', '3')").execute()
      }
      try {
        val text = "[[[#!Map pages=Restaurant\nName\tScore\tAddress\n글만 있는 문서\t8\t" + addressOf("마루 상사") + "\n]]]\n"
        val drawn = Jsoup.parse(drawnOn(home, text))
        val row = drawn.select(".tableArea tbody tr").asScala.find(_.child(0).text == "글만 있는 문서").map(_.children.asScala.map(_.text).toSeq.take(3))
        row mustBe Some(Seq("글만 있는 문서", "8", addressOf("마루 상사")))
      } finally db.withConnection { implicit connection =>
        SQL("DELETE FROM CalculatedSchemaOrg WHERE site = 97 AND page = '글만 있는 문서'").execute()
      }
    }

    // Since 2026-12-30: the owner had a page written for a bar not been to yet, and the map drew it as one been to.
    "draw a page yet to be visited as one, when the table has a row of its name with no score" in {
      val (name, address) = ("글만 있는 문서", addressOf("마루 상사"))
      def page(values: (String, String)*): Unit = db.withConnection { implicit connection =>
        SQL("DELETE FROM CalculatedSchemaOrg WHERE site = 97 AND page = {page}").on("page" -> name).execute()
        for ((prop, value) <- ("address" -> address) +: values)
          SQL("INSERT INTO CalculatedSchemaOrg (site, page, cls, prop, value) VALUES (97, {page}, 'Restaurant', {prop}, {value})")
            .on("page" -> name, "prop" -> prop, "value" -> value).execute()
      }
      def drawn(rows: String*): Document =
        Jsoup.parse(drawnOn(home, "[[[#!Map pages=Restaurant\n" + ("Name\tScore\tAddress" +: rows).mkString("\n") + "\n]]]\n"))
      def look(rows: String*): Seq[String] = {
        val map = drawn(rows: _*)
        // Once, by its page: the row's own address is another, which the page's place is not drawn at.
        map.select(".tableArea tbody tr").asScala.filter(_.child(0).text == name).map(_.child(2).text).toSeq mustBe Seq(address)
        map.select(".mapList > .mapPlace").asScala.filter(_.select(".placeName > :first-child").text == name).map(_.className).toSeq
      }
      val unscoredRow = name + "\t\t" + addressOf("차오름 서점")
      try {
        page()
        look(unscoredRow) mustBe Seq("mapPlace wish")
        // The mark of it in the table too, where the page's rating is set.
        drawn(unscoredRow).select(".tableArea tbody tr").asScala.find(_.child(0).text == name).map(_.select(".circle.wish").size) mustBe Some(1)
        // No row, or a row with a score: the page is as it was, one nobody has scored.
        look() mustBe Seq("mapPlace unscored")
        look(name + "\t8\t" + address) mustBe Seq("mapPlace unscored")
        // A rating on the page, and it has been visited.
        page("ratingValue" -> "7")
        look(unscoredRow) mustBe Seq("mapPlace score7")
        // Gone out of business: no place to go to.
        page("dissolutionDate" -> "?")
        look(unscoredRow) mustBe Seq("mapPlace defunct")
      } finally db.withConnection { implicit connection =>
        SQL("DELETE FROM CalculatedSchemaOrg WHERE site = 97 AND page = {page}").on("page" -> name).execute()
      }
    }

    "be the table alone when it names no class, or a class no page is of" in {
      val alone = Jsoup.parse(drawnOn(home, "[[[#!Map\nName\tScore\tAddress\n표에만 있는 곳\t8\t" + addressOf("마루 상사") + "\n]]]\n"))
      alone.select(".mapList > .mapPlace .placeName > :first-child").asScala.map(_.text).toSeq mustBe Seq("표에만 있는 곳")
      val none = Jsoup.parse(drawnOn(home, "[[[#!Map pages=NoSuchClass\nName\tScore\tAddress\n표에만 있는 곳\t8\t" + addressOf("마루 상사") + "\n]]]\n"))
      none.select(".mapList > .mapPlace .placeName > :first-child").asScala.map(_.text).toSeq mustBe Seq("표에만 있는 곳")
    }
  }

  "no such map" should {
    "be under a person's page, whose address is a home" in {
      view("어느 사람").select("#Nearby-Places-Generated, .interpreterMap").size mustBe 0
    }

    "nor under a page that says nothing of where it is, which is drawn as it was" in {
      view("글만 있는 문서").select("#Nearby-Places-Generated, .interpreterMap, #See-Also-Generated").size mustBe 0
    }

    "nor where the macro is written on such a page" in {
      macroOn("글만 있는 문서") must not include "interpreterMap"
    }
  }

  // Until 2026-12-30 only a view asked where a page is, so a page with a new address had its map from the
  // view after that one: of ten pages whose address was put right that day, each was opened twice to see it.
  "a page's calculation" should {
    val asked = new java.util.concurrent.LinkedBlockingQueue[Any]()
    lazy val geocode = app.actorSystem.actorOf(org.apache.pekko.actor.Props(new org.apache.pekko.actor.Actor {
      override def receive: Receive = { case message => asked.add(message) }
    }))

    def calculate(name: String, text: String): Unit = db.withConnection { implicit connection =>
      SQL("INSERT INTO Page (site, name, revision, dateTime, `user`, remoteAddress, comment, content) VALUES (97, {name}, 1, NOW(), 97, '127.0.0.1', '', {text})")
        .on("name" -> name, "text" -> text).execute()
      try logics.wikis.PageLogic.calculate(name)(
        db, connection, app.injector.instanceOf[ApplicationConf], app.injector.instanceOf[AhaWikiCache], WikiActors(null, geocode),
        RequestWrapper()(request(s"/w/$name", "ko")), play.api.Logger(getClass), site)
      finally Seq("PageMeta" -> "name", "CalculatedSchemaOrg" -> "page", "CalculatedLink" -> "src", "Page" -> "name").foreach { case (table, column) =>
        SQL(s"DELETE FROM $table WHERE site = 97 AND $column = {name}").on("name" -> name).execute()
      }
    }

    "ask where the page says it is, when nobody knows yet" in {
      calculate("새로 생긴 식당", "[[[#!Schema Restaurant\naddress\t서울특별시 마포구 새로난길 1\n]]]\n")
      Option(asked.poll(5, java.util.concurrent.TimeUnit.SECONDS)) mustBe Some(actors.ActorGeocode.Geocode("서울특별시 마포구 새로난길 1"))
    }

    "ask nothing for an address that is known, for a person's, or for a page that says none" in {
      calculate("아는 곳의 식당", s"[[[#!Schema Restaurant\naddress\t${addressOf(home)}\n]]]\n")
      calculate("새로 온 사람", "[[[#!Schema Person\naddress\t서울특별시 마포구 새로난길 2\n]]]\n")
      calculate("글뿐인 새 문서", "words\n")
      Option(asked.poll(1, java.util.concurrent.TimeUnit.SECONDS)) mustBe None
    }
  }
}
