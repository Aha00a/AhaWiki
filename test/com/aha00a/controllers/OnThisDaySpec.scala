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

/** `[[OnThisDay]]` from the rows to the page: on a front page of a day of the spec's choosing, and under
  * the See Also of a day page, where nobody has to write it. Nothing of a page the reader may not read is
  * in either, not even a day page's year.
  *
  * What it draws of the two is what `test/manual/on-this-day/` measures in a browser (HarnessFixture).
  * How a row becomes a line, without a database, is MacroOnThisDaySpec's.
  *
  * A site of its own, since the memory caches are the JVM's and keyed by site. */
class OnThisDaySpec extends PlaySpec with GuiceOneAppPerSuite with BeforeAndAfterAll {
  private implicit val site: Site = Site(98, "OnThisDay", "OnThisDay", "on-this-day.test")
  private val directory = Paths.get("test", "manual", "on-this-day")

  override def fakeApplication(): Application =
    GuiceApplicationBuilder()
      .configure(TestApplication.baseConfiguration(TestApplication.randomDbName("on_this_day")))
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
    ("Yesterday's Film", "Movie", Seq("datePublished" -> "2018-03-23"), Some("https://pictures.test/poster.png")),
    ("A Film Whose Name Is Longer Than a Phone Is Wide", "Movie", Seq("datePublished" -> "2016-03-23"), None),
    ("Tomorrow's Temperature", "Book", Seq("dateCreated" -> "2019-03-25"), None),
  )
  private val dayPages = Seq("2027-03-24", "2026-03-24", "2022-03-24", "2021-03-24", "2020-03-24", "2019-03-24", "2019-03-23", "2018-09-09", "2019-07-07")

  override def beforeAll(): Unit = {
    super.beforeAll()
    db.withConnection { implicit connection =>
      TestSchema.createAll()
      Seq(
        "INSERT INTO Site (seq, name, abbr, mainDomain) VALUES (98, 'OnThisDay', 'OnThisDay', 'on-this-day.test')",
        "INSERT INTO SiteDomain (site, domain) VALUES (98, 'on-this-day.test')",
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (98, '', 'All', '', 'All', 1)",
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (98, 'Hidden Film', 'Exact', '', 'All', 0)",
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (98, '2020-03-24', 'Exact', '', 'All', 0)",
        "INSERT INTO `User` (seq, nickname) VALUES (98, 'onthisday')",
      ).foreach(sql => SQL(sql).execute())
      // Calculated just now, as far as a view can tell, so that no view calculates them again and
      // replaces the rows below with what their text gives.
      (pages.map { case (name, _, _, image) => name -> image } ++ dayPages.map(_ -> None)).foreach { case (name, image) =>
        SQL("INSERT INTO Page (site, name, revision, dateTime, `user`, remoteAddress, comment, content) VALUES (98, {name}, 1, NOW(), 98, '127.0.0.1', '', 'words')")
          .on("name" -> name).execute()
        SQL("INSERT INTO PageMeta (site, name, revision, dateUpdated, image) VALUES (98, {name}, 1, NOW(), {image})")
          .on("name" -> name, "image" -> image).execute()
      }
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

  /** The front page of a day: a section that is this macro and some words, as the engine draws it that day. */
  private def front(today: LocalDate, language: String = "ko"): String = {
    val context = new ContextWikiPage(Seq("FrontPage"), RenderingMode.Normal)(
      db, WikiActors(null, null), app.injector.instanceOf[ApplicationConf], app.injector.instanceOf[AhaWikiCache],
      RequestWrapper()(request("/w/FrontPage", language)), site).at(today)
    Interpreters.toHtmlString("== 오늘 있었던 일\n[[OnThisDay]]\n\n이 절의 글입니다.\n")(context)
  }

  private def view(name: String, language: String = "ko"): Document =
    Jsoup.parse(contentAsString(route(app, request(s"/w/$name", language)).get))

  private def onThisDay(html: String): Element = Jsoup.parse(html).select(".Macro.OnThisDay").first()
  // Not eachText, which leaves out an element that has none: a year nobody wrote is one.
  private def texts(of: Element, selector: String): Seq[String] = of.select(selector).asScala.map(_.text).toSeq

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
      val today = onThisDay(front(day)).select(".today").first()
      texts(today, ".when") mustBe Seq("오늘 03-24")
      texts(today, ".poster .name") mustBe Seq("The Long Serial of Many Words: Season Two", "Same Day Film", "어느 영화", "Picture Gone", "Some System", "하루에 나온 소설", "Somebody")
      texts(today, ".poster .what").map(_.replace('\u00a0', ' ')) mustBe
        Seq("시작 · 올해", "공개 · 7년 전", "공개 · 9년 전", "공개 · 15년 전", "공개 · 25년 전", "시작·공개·끝 · 29년 전", "출생")
      today.select(".poster .picture img").eachAttr("src").asScala.toSeq mustBe
        Seq("poster.png", "poster.png", "poster.png", "gone.png", "logo.svg").map("https://pictures.test/" + _)
      today.select(".poster .picture").last().className mustBe "picture schema-link schema-person"
    }

    "have the day pages of the years before this one" in {
      texts(onThisDay(front(day)), ".today .dayPages") mustBe Seq("지난 기록 2022 2021 2019")
    }

    "have the day before and the day after beside it, with all that today has of a page" in {
      val days = onThisDay(front(day)).select(".days > .day")
      days.eachAttr("class").asScala.toSeq mustBe Seq("day", "day today", "day")
      Seq(days.first(), days.last()).map(_.text.replace('\u00a0', ' ')) mustBe Seq(
        "어제 03-23 Yesterday's Film 공개 · 8년 전 A Film Whose Name Is Longer Than a Phone Is Wide 공개 · 10년 전",
        "내일 03-25 Tomorrow's Temperature 만듦 · 7년 전")
      days.first().select(".picture img").eachAttr("src").asScala.toSeq mustBe Seq("https://pictures.test/poster.png")
      days.last().select(".picture").first().className mustBe "picture schema-link schema-book"
    }

    "speak the reader's language" in {
      val drawn = onThisDay(front(day, "en"))
      texts(drawn, ".when") mustBe Seq("yesterday 03-23", "today 03-24", "tomorrow 03-25")
      texts(drawn, ".today .poster .what").map(_.replace('\u00a0', ' ')).take(2) mustBe Seq("began · this year", "published · 7 years ago")
      texts(drawn, ".today .dayPages .label") mustBe Seq("Past days")
    }

    "say nothing of a page the reader may not read" in {
      val html = front(day)
      html must not include "Hidden Film"
      html must not include "2020-03-24"
    }

    "be the day pages alone on a day that has nothing else, and nothing on one that has neither" in {
      val drawn = onThisDay(front(LocalDate.of(2026, 9, 9)))
      drawn.text mustBe "오늘 09-09 지난 기록 2018"
      drawn.select(".posters").size mustBe 0
      onThisDay(front(LocalDate.of(2026, 1, 5))).text mustBe ""
    }
  }

  "a day page" should {
    "have the same day in other years first under its See Also, and be what the harness draws" in {
      val page = view("2019-03-24")
      page.select("h3[id$=-Generated]").eachAttr("id").asScala.head mustBe "Other-Years-Generated"
      page.select("#Other-Years-Generated").text must endWith("다른 해의 03-24")
      page.outputSettings().prettyPrint(false)
      kept("day.html", page.select(".Macro.OnThisDay").first().outerHtml)
    }

    "leave out its own year: the page itself, and what the Schema list beside it has" in {
      val page = view("2019-03-24")
      val drawn = page.select(".Macro.OnThisDay").first()
      texts(drawn, ".dayPages") mustBe Seq("날짜 문서 2027 2026 2022 2021")
      texts(drawn, "li .year") mustBe Seq("2026", "2017", "2011", "2001", "1997", "")
      texts(drawn, "li .title").map(_.replace('\u00a0', ' ').trim).last mustBe "Somebody 출생"
      drawn.text must not include "Same Day Film"
      page.text must include("datePublished of Same Day Film")
      page.html must not include "Hidden Film"
      page.html must not include "2020-03-24"
    }

    "have it in English for an English reader" in {
      view("2019-03-24", "en").select("#Other-Years-Generated").text must endWith("03-24 in other years")
    }

    "have it when only other pages have the day, and no graph of pages it is not joined to" in {
      val page = view("2019-03-23")
      texts(page, ".Macro.OnThisDay li .year") mustBe Seq("2018", "2016")
      page.select("#Adjacent-Pages-Generated").size mustBe 0
    }

    "have it before anyone has written the page" in {
      texts(view("2023-03-24"), ".Macro.OnThisDay .dayPages") mustBe Seq("날짜 문서 2027 2026 2022 2021 2019")
    }

    "have none when no other year has anything on it" in {
      view("2019-07-07").select("#Other-Years-Generated, #See-Also-Generated").size mustBe 0
    }

    "not bring it into the page of its month" in {
      val month = view("2019-03")
      month.select(".Macro.InlineDays").text must include("words")
      month.select(".Macro.OnThisDay, #Other-Years-Generated").size mustBe 0
    }
  }

  "any other page" should {
    "have no such section" in {
      view("Somebody").select("#Other-Years-Generated").size mustBe 0
    }
  }

  "the list of one day" should {
    "have every year, on the page of the day" in {
      val drawn = view("--03-24").select(".Macro.OnThisDay").first()
      texts(drawn, ".dayPages") mustBe Seq("날짜 문서 2027 2026 2022 2021 2019")
      texts(drawn, "li .year") mustBe Seq("2026", "2019", "2017", "2011", "2001", "1997", "")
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
