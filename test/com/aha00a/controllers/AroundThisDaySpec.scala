package com.aha00a.controllers

import anorm.SQL
import com.aha00a.tests.HarnessFixture
import com.aha00a.tests.TestApplication
import com.aha00a.tests.TestSchema
import logics.AhaWikiCache
import logics.ApplicationConf
import logics.wikis.RenderingMode
import logics.wikis.interpreters.Interpreters
import models.ContextWikiPage
import models.RequestWrapper
import models.WikiActors
import models.tables.CalculatedLink
import models.tables.CalculatedSchemaOrg
import models.tables.Site
import org.jsoup.Jsoup
import org.jsoup.nodes.Document
import org.jsoup.nodes.Element
import org.scalatest.BeforeAndAfterAll
import org.scalatestplus.play.PlaySpec
import org.scalatestplus.play.guice.GuiceOneAppPerSuite
import play.api.Application
import play.api.cache.SyncCacheApi
import play.api.db.Database
import play.api.inject.bind
import play.api.inject.guice.GuiceApplicationBuilder
import play.api.test.FakeRequest
import play.api.test.Helpers._

import java.nio.file.Paths
import java.time.LocalDate
import scala.jdk.CollectionConverters._

/** `[[AroundThisDay]]` from the rows to the page: on a front page of a day of the spec's choosing, and under
  * the See Also of a day page, where nobody has to write it. Nothing of a page the reader may not read is
  * in either, not even a day page's year.
  *
  * What it draws of the two is what `test/manual/around-this-day/` measures in a browser (HarnessFixture).
  * How a row becomes a line, without a database, is MacroAroundThisDaySpec's.
  *
  * A site of its own, since the memory caches are the JVM's and keyed by site. */
class AroundThisDaySpec extends PlaySpec with GuiceOneAppPerSuite with BeforeAndAfterAll {
  private implicit val site: Site = Site(98, "AroundThisDay", "AroundThisDay", "around-this-day.test")
  private val directory = Paths.get("test", "manual", "around-this-day")

  override def fakeApplication(): Application =
    GuiceApplicationBuilder()
      .configure(TestApplication.baseConfiguration(TestApplication.randomDbName("around_this_day")))
      .overrides(bind[SyncCacheApi].toInstance(new TestApplication.TestSyncCacheApi))
      .build()

  private def db: Database = app.injector.instanceOf[Database]

  // Page, class, its dates, its picture. Every one of them is made up.
  private val pages: Seq[(String, String, Seq[(String, String)], Option[String])] = Seq(
    ("The Long Serial of Many Words: Season Two", "TVSeason", Seq("startDate" -> "2026-03-24"), Some("https://pictures.test/poster.png")),
    ("Same Day Film", "Movie", Seq("datePublished" -> "2019-03-24"), Some("https://pictures.test/poster.png")),
    ("어느 영화", "Movie", Seq("datePublished" -> "2017-03-24"), Some("https://pictures.test/poster.png")),
    ("Picture Gone", "Article", Seq("datePublished" -> "2011-03-24"), Some("https://pictures.test/gone.png")),
    ("Some System", "OperatingSystem", Seq("datePublished" -> "2001-03-24"), Some("https://pictures.test/logo.svg")),
    ("하루에 나온 소설", "BookSeries", Seq("endDate" -> "1997-03-24", "datePublished" -> "1997-03-24", "startDate" -> "1997-03-24"), None),
    ("Somebody", "Person", Seq("birthDate" -> "--03-24"), None),
    ("Hidden Film", "Movie", Seq("datePublished" -> "2010-03-24"), Some("https://pictures.test/poster.png")),
    ("Not a Date", "Movie", Seq("datePublished" -> "12ab-03-24"), None),
    ("Some Bakery", "Bakery", Seq(), Some("https://pictures.test/bakery.png")),
    ("Yesterday's Film", "Movie", Seq("datePublished" -> "2018-03-23"), Some("https://pictures.test/poster.png")),
    ("A Film Whose Name Is Longer Than a Phone Is Wide", "Movie", Seq("datePublished" -> "2016-03-23"), None),
    ("Tomorrow's Temperature", "Book", Seq("dateCreated" -> "2019-03-25"), None),
  )
  // Day page, its description as PageMeta has it, what it links to.
  private val dayPages: Seq[(String, Option[String], Seq[(String, String)])] = Seq(
    ("2027-03-24", Some("2027-03-24 수 아직 오지 않은 날."), Seq()),
    // As it was made before 2026-12-27, with the dates of the links around it.
    ("2026-03-24", Some("2026-03-21 2026-03-22 2026-03-23 2026-03-24 2026-03-25 2026-03-26 2026-03-27 2026-03-24 2026-03-24 2026-03-24 2026-03-24 2026-03-24 Tue Rain."), Seq()),
    ("2022-03-24", Some("2022-03-24 목 비가 오다. 우산을 두고 나와서 길 건너 가게에서 하나 샀다. 저녁에는 국수를 먹고, 어느 책을 다 읽었다. 다음 권은 아직 도서관에 없다. 내일은 일찍 일어나서 강가를 걸어 볼까 한다. 오래 걸은 지가 언제인지 모르겠다."), Seq("Picture Gone" -> "어느 책")),
    ("2021-03-24", Some("2021-03-24 수 집에서 쉬다. 어느 영화 보다. 저녁에는 비가 그쳐서 강가까지 걸어갔다 왔다. 오는 길에 빵을 샀다."), Seq("Some System" -> "", "Hidden Film" -> "집", "어느 영화" -> "", "Somebody" -> "강가", "Some Bakery" -> "빵")),
    ("2020-03-24", Some("2020-03-24 화 숨긴 글."), Seq()),
    ("2019-03-24", None, Seq()),
    ("2019-03-23", Some("2019-03-23 토 어제의 글."), Seq()),
    ("2018-09-09", Some("2018-09-09 일 걷다."), Seq()),
    ("2019-07-07", Some("2019-07-07 일 걷다."), Seq()),
  )

  override def beforeAll(): Unit = {
    super.beforeAll()
    db.withConnection { implicit connection =>
      TestSchema.createAll()
      Seq(
        "INSERT INTO Site (seq, name, abbr, mainDomain) VALUES (98, 'AroundThisDay', 'AroundThisDay', 'around-this-day.test')",
        "INSERT INTO SiteDomain (site, domain) VALUES (98, 'around-this-day.test')",
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (98, '', 'All', '', 'All', 1)",
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (98, 'Hidden Film', 'Exact', '', 'All', 0)",
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (98, '2020-03-24', 'Exact', '', 'All', 0)",
        "INSERT INTO `User` (seq, nickname) VALUES (98, 'aroundthisday')",
      ).foreach(sql => SQL(sql).execute())
      // Calculated just now, as far as a view can tell, so that no view calculates them again and
      // replaces the rows below with what their text gives.
      (pages.map { case (name, _, _, image) => (name, image, None) } ++ dayPages.map { case (name, description, _) => (name, None, description) }).foreach { case (name, image, description) =>
        SQL("INSERT INTO Page (site, name, revision, dateTime, `user`, remoteAddress, comment, content) VALUES (98, {name}, 1, NOW(), 98, '127.0.0.1', '', 'words')")
          .on("name" -> name).execute()
        SQL("INSERT INTO PageMeta (site, name, revision, dateUpdated, image, description) VALUES (98, {name}, 1, NOW(), {image}, {description})")
          .on("name" -> name, "image" -> image, "description" -> description).execute()
      }
      CalculatedLink.insert(for ((page, _, links) <- dayPages; (to, alias) <- links) yield CalculatedLink(page, to, alias))
      for ((page, cls, dates, _) <- pages; (prop, value) <- dates)
        SQL("INSERT INTO CalculatedSchemaOrg (site, page, cls, prop, value) VALUES (98, {page}, {cls}, {prop}, {value})")
          .on("page" -> page, "cls" -> cls, "prop" -> prop, "value" -> value).execute()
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

  /** The front page of a day: a section of some words and this macro, as the engine draws it that day. */
  private def front(today: LocalDate, language: String = "ko", call: String = "[[AroundThisDay]]"): String = {
    val context = new ContextWikiPage(Seq("FrontPage"), RenderingMode.Normal)(
      db, WikiActors(null, null), app.injector.instanceOf[ApplicationConf], app.injector.instanceOf[AhaWikiCache],
      RequestWrapper()(request("/w/FrontPage", language)), site).at(today)
    Interpreters.toHtmlString(s"== Around This Day\n이맘때\n$call\n\n이 절의 글입니다.\n")(context)
  }

  private def view(name: String, language: String = "ko"): Document =
    Jsoup.parse(contentAsString(route(app, request(s"/w/$name", language)).get))

  private def aroundThisDay(html: String): Element = Jsoup.parse(html).select(".Macro.AroundThisDay").first()
  // Not eachText, which leaves out an element that has none: a year nobody wrote is one.
  private def texts(of: Element, selector: String): Seq[String] = of.select(selector).asScala.map(_.text).toSeq
  // Under each poster's name: the date, when it has a year, and what the day is to the page.
  private def said(of: Element, posters: String): Seq[String] = of.select(posters).asScala.map(texts(_, ".date, .what").mkString(" / ")).toSeq

  private def kept(file: String, html: String): Unit = {
    val committed = HarnessFixture.read(directory.resolve(file), html)
    withClue(HarnessFixture.writeAgain(this)) {
      html mustBe committed
    }
  }

  private val day = LocalDate.of(2026, 3, 24)

  "a front page" should {
    "be what the harness draws" in {
      kept("front.html", front(day))
    }

    "have a picture, a name and what the day is to it for each page on today, the latest first" in {
      val today = aroundThisDay(front(day)).select(".main").first()
      texts(today, ".when") mustBe Seq("오늘 2026-03-24")
      texts(today, ".poster:not(.dayPage) .name") mustBe Seq("The Long Serial of Many Words: Season Two", "Same Day Film", "어느 영화", "Picture Gone", "Some System", "하루에 나온 소설", "Somebody")
      said(today, ".poster:not(.dayPage)") mustBe
        Seq("2026-03-24 / 시작", "2019-03-24 / 공개", "2017-03-24 / 공개", "2011-03-24 / 공개", "2001-03-24 / 공개", "1997-03-24 / 시작·공개·끝", "출생")
      today.select(".poster:not(.dayPage) .picture img").eachAttr("src").asScala.toSeq mustBe
        Seq("poster.png", "poster.png", "poster.png", "gone.png", "logo.svg").map("https://pictures.test/" + _)
      today.select(".poster:not(.dayPage) .picture").last().className mustBe "picture schema-link schema-person"
    }

    "have among them, by year, a poster for each day page of the day: what it says, without its own date" in {
      val drawn = aroundThisDay(front(day))
      val posters = drawn.select(".main .poster.dayPage")
      texts(drawn, ".main .posters > .poster > .name") mustBe Seq("2027-03-24", "The Long Serial of Many Words: Season Two", "2026-03-24", "2022-03-24", "2021-03-24",
        "Same Day Film", "2019-03-24", "어느 영화", "Picture Gone", "Some System", "하루에 나온 소설", "Somebody")
      posters.asScala.map(p => texts(p, ".name, .date, .what")).toSeq mustBe
        Seq(Seq("2027-03-24"), Seq("2026-03-24"), Seq("2022-03-24"), Seq("2021-03-24"), Seq("2019-03-24"))
      posters.get(2).select("a.picture > .words").text must startWith("비가 오다. 우산을")
      // Nothing written: the stylesheet draws a mark in an empty place.
      posters.last().select(".words").size mustBe 0
      posters.last().select(".picture").first().childNodeSize mustBe 0
    }

    "give a day page the picture of the first page it speaks of that has one and the reader may read, and its words under it" in {
      val poster = aroundThisDay(front(day)).select(".main .poster.dayPage").get(3)
      // It speaks of 어느 영화 before the bakery, but that one is on the day itself, with its picture.
      poster.select(".picture img").eachAttr("src").asScala.toSeq mustBe Seq("https://pictures.test/bakery.png")
      poster.select(".picture .words").size mustBe 0
      texts(poster, ".words") mustBe Seq("집에서 쉬다. 어느 영화 보다. 저녁에는 비가 그쳐서 강가까지 걸어갔다 왔다. 오는 길에 빵을 샀다.")
    }

    "have the day before over it and the day after under it, with all that today has" in {
      val days = aroundThisDay(front(day)).select(".days > .day")
      days.eachAttr("class").asScala.toSeq mustBe Seq("day", "day main", "day")
      Seq(days.first(), days.last()).map(_.text) mustBe Seq(
        "어제 2026-03-23 어제의 글. 2019-03-23 Yesterday's Film 2018-03-23 공개 A Film Whose Name Is Longer Than a Phone Is Wide 2016-03-23 공개",
        "내일 2026-03-25 Tomorrow's Temperature 2019-03-25 만듦")
      days.first().select(".picture img").eachAttr("src").asScala.toSeq mustBe Seq("https://pictures.test/poster.png")
      days.last().select(".picture").first().className mustBe "picture schema-link schema-book"
    }

    "have as many days before and after as it asks for, each of them the same" in {
      val drawn = aroundThisDay(front(LocalDate.of(2026, 3, 26), call = "[[AroundThisDay(3)]]"))
      texts(drawn, ".when") mustBe Seq("3일 전 2026-03-23", "그저께 2026-03-24", "어제 2026-03-25")
      texts(drawn, ".poster .name") mustBe texts(aroundThisDay(front(day)), ".poster .name")
    }

    "be about another day when it names one, with those around it" in {
      val drawn = aroundThisDay(front(day, call = "[[AroundThisDay(--03-22, 3)]]"))
      texts(drawn, ".when") mustBe Seq("다음 날 03-23", "2일 뒤 03-24", "3일 뒤 03-25")
      texts(drawn, ".poster .name") mustBe texts(aroundThisDay(front(day)), ".poster .name")
    }

    "be that day's posters and nothing around them when it asks for none beside it" in {
      val drawn = aroundThisDay(front(day, call = "[[AroundThisDay(0)]]"))
      drawn.select(".days, .when").size mustBe 0
      drawn.select(".posters").outerHtml mustBe aroundThisDay(front(day)).select(".main .posters").outerHtml
    }

    "speak the reader's language" in {
      val drawn = aroundThisDay(front(day, "en"))
      texts(drawn, ".when") mustBe Seq("Yesterday 2026-03-23", "Today 2026-03-24", "Tomorrow 2026-03-25")
      said(drawn, ".main .poster:not(.dayPage)").take(2) mustBe Seq("2026-03-24 / began", "2019-03-24 / published")
    }

    "say nothing of a page the reader may not read" in {
      val html = front(day)
      html must not include "Hidden Film"
      html must not include "2020-03-24"
      html must not include "숨긴 글"
    }

    "be the day pages alone on a day that has nothing else, and nothing on one that has neither" in {
      val drawn = aroundThisDay(front(LocalDate.of(2026, 9, 9)))
      drawn.text mustBe "오늘 2026-09-09 걷다. 2018-09-09"
      aroundThisDay(front(LocalDate.of(2026, 1, 5))).text mustBe ""
    }
  }

  "a day page" should {
    "have the same day in other years first under its See Also, and be what the harness draws" in {
      val page = view("2019-03-24")
      page.select("h3[id$=-Generated]").eachAttr("id").asScala.head mustBe "Other-Years-Generated"
      page.select("#Other-Years-Generated").text must endWith("다른 해의 03-24")
      page.outputSettings().prettyPrint(false)
      kept("day.html", page.select(".Macro.AroundThisDay").first().outerHtml)
    }

    "leave out its own year: the page itself, and what the Schema list beside it has" in {
      val page = view("2019-03-24")
      val drawn = page.select(".Macro.AroundThisDay").first()
      drawn.select(".days, .when").size mustBe 0
      texts(drawn, ".poster .name") mustBe
        Seq("2027-03-24", "The Long Serial of Many Words: Season Two", "2026-03-24", "2022-03-24", "2021-03-24", "어느 영화", "Picture Gone", "Some System", "하루에 나온 소설", "Somebody")
      said(drawn, ".poster:not(.dayPage)") mustBe
        Seq("2026-03-24 / 시작", "2017-03-24 / 공개", "2011-03-24 / 공개", "2001-03-24 / 공개", "1997-03-24 / 시작·공개·끝", "출생")
      drawn.select(".dayPage").get(1).select(".words").text mustBe "Rain."
      drawn.text must not include "Same Day Film"
      page.text must include("datePublished of Same Day Film")
      page.html must not include "Hidden Film"
      page.html must not include "2020-03-24"
    }

    "have it in English for an English reader" in {
      view("2019-03-24", "en").select("#Other-Years-Generated").text must endWith("03-24 in Other Years")
    }

    "have it when only other pages have the day, and no graph of pages it is not joined to" in {
      val page = view("2019-03-23")
      texts(page, ".Macro.AroundThisDay .date a") mustBe Seq("2018-03-23", "2016-03-23")
      page.select("#Adjacent-Pages-Generated").size mustBe 0
    }

    "have it before anyone has written the page" in {
      texts(view("2023-03-24"), ".Macro.AroundThisDay .dayPage .name") mustBe Seq("2027-03-24", "2026-03-24", "2022-03-24", "2021-03-24", "2019-03-24")
    }

    "have none when no other year has anything on it" in {
      view("2019-07-07").select("#Other-Years-Generated, #See-Also-Generated").size mustBe 0
    }

    "not bring it into the page of its month" in {
      val month = view("2019-03")
      month.select(".Macro.InlineDays").text must include("words")
      month.select(".Macro.AroundThisDay, #Other-Years-Generated").size mustBe 0
    }
  }

  "any other page" should {
    "have no such section" in {
      view("Somebody").select("#Other-Years-Generated").size mustBe 0
    }
  }

  "the page of a month and day" should {
    "be the card a front page has on that day, but for the words of its days" in {
      val drawn = view("--03-24").select(".Macro.AroundThisDay").first()
      texts(drawn, ".when") mustBe Seq("전날 03-23", "03-24", "다음 날 03-25")
      drawn.select(".days > .day").eachAttr("class").asScala.toSeq mustBe Seq("day", "day main", "day")
      texts(drawn, ".poster .name") mustBe texts(aroundThisDay(front(day)), ".poster .name")
      drawn.select(".main .posters").outerHtml mustBe aroundThisDay(front(day)).select(".main .posters").outerHtml
      texts(view("--03-24", "en"), ".Macro.AroundThisDay .when") mustBe Seq("The Day Before 03-23", "03-24", "The Day After 03-25")
    }
  }

  "the rows of several days" should {
    "be asked for at once, and none for no day" in {
      db.withConnection { implicit connection =>
        CalculatedSchemaOrg.selectWhereDateOn(Seq("03-23", "03-25")).map(_.page).toSet mustBe
          Set("Yesterday's Film", "A Film Whose Name Is Longer Than a Phone Is Wide", "Tomorrow's Temperature")
        CalculatedSchemaOrg.selectWhereDateOn(Seq()) mustBe Seq()
      }
    }
  }
}
