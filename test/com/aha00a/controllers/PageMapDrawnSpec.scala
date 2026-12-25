package com.aha00a.controllers

import anorm.SQL
import com.aha00a.tests.TestApplication
import com.aha00a.tests.TestSchema
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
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

/** What `[[PageMap]]` puts on a page, through the router: the groups and links as data for the script,
  * a line that says how many pages those are, and nothing of a page the reader may not read. Which
  * pages are chosen is MacroPageMapSpec's.
  *
  * Two sites of their own, since the memory caches are the JVM's and keyed by site. */
class PageMapDrawnSpec extends PlaySpec with GuiceOneAppPerSuite with BeforeAndAfterAll {
  private val linked = "linked-map.test"
  private val unlinked = "unlinked-map.test"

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
      Seq(93 -> linked, 94 -> unlinked).foreach { case (seq, host) =>
        SQL(s"INSERT INTO Site (seq, name, abbr, mainDomain) VALUES ($seq, 'Map$seq', 'Map$seq', '$host')").execute()
        SQL(s"INSERT INTO SiteDomain (site, domain) VALUES ($seq, '$host')").execute()
        SQL(s"INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES ($seq, '', 'All', '', 'All', 1)").execute()
      }
      SQL("INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (93, 'Private', 'Exact', '', 'All', 0)").execute()

      def page(site: Int, name: String): Unit = {
        SQL("INSERT INTO Page (site, name, revision, dateTime, `user`, remoteAddress, comment, content) VALUES ({site}, {name}, 1, NOW(), 21, '127.0.0.1', '', '')")
          .on("site" -> site, "name" -> name).execute()
        SQL("INSERT INTO PageMeta (site, name, revision) VALUES ({site}, {name}, 1)").on("site" -> site, "name" -> name).execute()
      }
      def link(site: Int, src: String, dst: String): Unit =
        SQL("INSERT INTO CalculatedLink (site, src, dst, alias) VALUES ({site}, {src}, {dst}, '')").on("site" -> site, "src" -> src, "dst" -> dst).execute()

      Seq("Hub", "A \"quoted\" name</script>", "Private", "2026-12-26", ".footer", "Film").foreach(page(93, _))
      link(93, "Hub", "A \"quoted\" name</script>"); link(93, "Hub", "2026-12-26"); link(93, "Hub", "Not Written")
      link(93, "Hub", "Private"); link(93, ".footer", "Hub")
      // A film tied by its actor alone, and what the private page says of the same actor.
      Seq("Film", "Private", "Hub").foreach { name =>
        SQL("INSERT INTO CalculatedSchemaOrg (site, page, cls, prop, value) VALUES (93, {page}, 'Movie', 'actor', 'Kim')").on("page" -> name).execute()
      }
      page(94, "Alone"); link(94, "Alone", "Not Written")
    }
    TestApplication.resetMemoryCaches()
  }

  override def afterAll(): Unit = {
    TestApplication.resetMemoryCaches()
    super.afterAll()
  }

  private def box(host: String, language: String): Element = {
    val result = route(app, FakeRequest(GET, "/w/PageMap").withHeaders(HOST -> host, ACCEPT_LANGUAGE -> language)).get
    status(result) mustBe OK
    Jsoup.parse(contentAsString(result)).select(".BlockMacro.PageMap").first()
  }

  "the map of a wiki" should {
    "be the readable pages tied to each other, by name, whatever the name holds" in {
      val data = Json.parse(box(linked, "ko").select("script.pageMapData").first().data())
      (data \ "groups").as[Seq[Seq[String]]] mustBe Seq(Seq("Hub", "A \"quoted\" name</script>", "Film"))
      (data \ "links").as[Seq[Seq[Int]]].map(_.toSet) mustBe Seq(Set(0, 1))
      (data \ "shared").as[Seq[Seq[Int]]].map(_.toSet) mustBe Seq(Set(0, 2))
      (data \ "weights").as[Seq[Int]] mustBe Seq(2, 1, 1)
      (data \ "kinds").as[Seq[String]].size mustBe 1
      (data \ "titles").as[Seq[String]] mustBe Seq("")
    }

    "say how many pages it shows of how many, in the reader's language, not counting what the reader may not read" in {
      box(linked, "ko").select("> p").text must startWith("문서 3개 가운데 서로 이어진 3개를")
      box(linked, "en").select("> p").text must startWith("3 of 3 pages")
      box(linked, "ko").select("canvas").attr("aria-label") must startWith("문서 3개")
    }
  }

  "a wiki whose pages are not linked with each other" should {
    "say so, and have no map" in {
      val said = box(unlinked, "ko")
      said.text mustBe "서로 이어진 문서가 아직 없습니다."
      said.select("canvas, script").size mustBe 0
    }
  }
}
