package com.aha00a.controllers

import anorm.SQL
import com.aha00a.tests.TestApplication
import com.aha00a.tests.TestSchema
import logics.wikis.macros.MacroPageMap
import org.jsoup.Jsoup
import org.scalatest.BeforeAndAfterAll
import org.scalatestplus.play.PlaySpec
import org.scalatestplus.play.guice.GuiceOneAppPerSuite
import play.api.Application
import play.api.cache.SyncCacheApi
import play.api.inject.bind
import play.api.inject.guice.GuiceApplicationBuilder
import play.api.libs.json.Json
import play.api.test.FakeRequest
import play.api.test.Helpers._

/** What `[[PageMap]]` puts on a page: a small wiki whole, and a large one by its most linked pages,
  * saying so. Which pages those are is MacroPageMapSpec's.
  *
  * Two sites of their own, since the memory caches are the JVM's and keyed by site. */
class PageMapDrawnSpec extends PlaySpec with GuiceOneAppPerSuite with BeforeAndAfterAll {
  private val small = "small-map.test"
  private val large = "large-map.test"

  override def fakeApplication(): Application =
    GuiceApplicationBuilder()
      .configure(TestApplication.baseConfiguration(TestApplication.randomDbName("page_map")))
      .overrides(bind[SyncCacheApi].toInstance(new TestApplication.TestSyncCacheApi))
      .build()

  override def beforeAll(): Unit = {
    super.beforeAll()
    app.injector.instanceOf[play.api.db.Database].withConnection { implicit connection =>
      TestSchema.createAll()
      SQL("INSERT INTO `User` (seq, nickname) VALUES (21, 'writer')").execute()
      Seq(93 -> small, 94 -> large).foreach { case (seq, host) =>
        SQL(s"INSERT INTO Site (seq, name, abbr, mainDomain) VALUES ($seq, 'Map$seq', 'Map$seq', '$host')").execute()
        SQL(s"INSERT INTO SiteDomain (site, domain) VALUES ($seq, '$host')").execute()
        SQL(s"INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES ($seq, '', 'All', '', 'All', 1)").execute()
      }
      SQL("INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (94, 'Private', 'Exact', '', 'All', 0)").execute()

      def page(site: Int, name: String): Unit = {
        SQL("INSERT INTO Page (site, name, revision, dateTime, `user`, remoteAddress, comment, content) VALUES ({site}, {name}, 1, NOW(), 21, '127.0.0.1', '', '')")
          .on("site" -> site, "name" -> name).execute()
        SQL("INSERT INTO PageMeta (site, name, revision) VALUES ({site}, {name}, 1)").on("site" -> site, "name" -> name).execute()
      }
      def link(site: Int, src: String, dst: String): Unit =
        SQL("INSERT INTO CalculatedLink (site, src, dst, alias) VALUES ({site}, {src}, {dst}, '')").on("site" -> site, "src" -> src, "dst" -> dst).execute()

      page(93, "Hub"); page(93, "2026-12-26")
      link(93, "Hub", "2026-12-26"); link(93, "Hub", "Not Written")

      // Two hubs, more pages under each than are drawn, and enough unwritten names to be a large wiki.
      Seq("Hub", "Other Hub", "Private", "2026-12-26").foreach(page(94, _))
      (1 to MacroPageMap.PagesOfLargeWiki + 20).foreach { i =>
        val name = f"Page $i%03d"
        page(94, name); link(94, "Hub", name); link(94, name, "Other Hub"); link(94, "2026-12-26", name); link(94, "Private", name)
        link(94, name, s"Not Written $i")
      }
    }
    TestApplication.resetMemoryCaches()
  }

  override def afterAll(): Unit = {
    TestApplication.resetMemoryCaches()
    super.afterAll()
  }

  /** The names on the map, and what its box says in words. */
  private def drawn(host: String, language: String): (Set[String], String) = {
    val result = route(app, FakeRequest(GET, "/w/PageMap").withHeaders(HOST -> host, ACCEPT_LANGUAGE -> language)).get
    status(result) mustBe OK
    val box = Jsoup.parse(contentAsString(result)).select(".BlockMacro.PageMap").first()
    val links = (Json.parse(box.select("script.wikiGraphData").first().data()) \ "links").as[Seq[Seq[String]]]
    (links.flatten.toSet, box.select("> p").text)
  }

  "a small wiki" should {
    "be drawn whole, days and unwritten pages too, with nothing said" in {
      drawn(small, "ko") mustBe ((Set("Hub", "2026-12-26", "Not Written"), ""))
    }
  }

  "a large wiki" should {
    "be drawn by its most linked pages, and say so" in {
      val (names, said) = drawn(large, "ko")
      names.size mustBe MacroPageMap.PagesOfLargeWiki
      names must contain allOf ("Hub", "Other Hub", "Page 001")
      // Hub, Other Hub, the pages under them and the day: the page this reader may not read is not counted.
      said must startWith(s"문서 ${MacroPageMap.PagesOfLargeWiki + 23}개 가운데 서로 많이 이어진 ${MacroPageMap.PagesOfLargeWiki}개입니다.")
      drawn(large, "en")._2 must startWith(s"The ${MacroPageMap.PagesOfLargeWiki} pages most linked with each other")
    }

    "leave out days, unwritten pages and a page the reader may not read, however much they link" in {
      val (names, _) = drawn(large, "ko")
      names must contain noneOf ("2026-12-26", "Private")
      names.filter(_.startsWith("Not Written")) mustBe empty
    }
  }
}
