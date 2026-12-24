package com.aha00a.controllers

import anorm.SQL
import com.aha00a.tests.TestApplication
import com.aha00a.tests.TestSchema
import filters.FilterAccessLog
import org.scalatest.BeforeAndAfterAll
import org.scalatestplus.play.PlaySpec
import org.scalatestplus.play.guice.GuiceOneAppPerSuite
import play.api.Application
import play.api.cache.SyncCacheApi
import play.api.inject.bind
import play.api.inject.guice.GuiceApplicationBuilder
import play.api.mvc.Result
import play.api.test.FakeRequest
import play.api.test.Helpers._

import scala.concurrent.Future

/** The page socket holds a crawler to robots.txt by itself.
  *
  * No filter sees a request for a socket, so the 403 that FilterAccessLog gives a crawler for what
  * robots.txt disallows never reached `/ws/`, which the file disallows too. Until 2026-12-25 a
  * crawler that runs a page's scripts was given the socket: meta-webindexer opened 6,573 of them
  * in a day.
  *
  * The requests name an address of their own, since the loopback -- a spec's -- is always
  * whitelisted, and a whitelisted address is held to nothing.
  *
  * The site has a seq and host of its own, because the memory caches are shared by every spec in
  * the JVM and keyed by site. */
class WikiRealtimeCrawlerSpec extends PlaySpec with GuiceOneAppPerSuite with BeforeAndAfterAll {

  private val host = "socket-crawler.test"

  override def fakeApplication(): Application =
    GuiceApplicationBuilder()
      .configure(TestApplication.baseConfiguration(TestApplication.randomDbName("socket_crawler")))
      .overrides(bind[SyncCacheApi].toInstance(new TestApplication.TestSyncCacheApi))
      .build()

  override def beforeAll(): Unit = {
    super.beforeAll()
    app.injector.instanceOf[play.api.db.Database].withConnection { implicit connection =>
      TestSchema.createAll()
      Seq(
        "INSERT INTO Site (seq, name, abbr, mainDomain) VALUES (82, 'SocketCrawler', 'SocketCrawler', 'socket-crawler.test')",
        "INSERT INTO SiteDomain (site, domain) VALUES (82, 'socket-crawler.test')",
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (82, '', 'All', '', 'All', 255)",
        "INSERT INTO `User` (seq, nickname) VALUES (82, 'writer')",
        "INSERT INTO Page (site, name, revision, dateTime, `user`, remoteAddress, comment, content) VALUES (82, 'Page', 1, NOW(), 82, '127.0.0.1', '', 'text')",
        "INSERT INTO PageMeta (site, name, revision) VALUES (82, 'Page', 1)",
      ).foreach(sql => SQL(sql).execute())
    }
    TestApplication.resetMemoryCaches()
  }

  override def afterAll(): Unit = {
    TestApplication.resetMemoryCaches()
    super.afterAll()
  }

  // User-Agents as the production access log has them.
  private val Crawler = "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/159.0.0.0 Safari/537.36 (compatible; meta-webindexer/1.1 (+https://developers.facebook.com/docs/sharing/webmasters/crawler))"
  private val Browser = "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/143.0.0.0 Safari/537.36"

  /** What the socket's handshake is answered: a refusal, or nothing when the socket opens. */
  private def refusal(userAgent: String, address: Option[String]): Option[Result] = {
    val headers = Seq(HOST -> host, USER_AGENT -> userAgent) ++ address.map("X-Real-IP" -> _)
    val socket = app.injector.instanceOf[controllers.WikiRealtime].watch("Page")
    await(socket(FakeRequest(GET, "/ws/w/Page").withHeaders(headers: _*))).left.toOption
  }

  "the page socket" should {
    "refuse a crawler that names itself, as robots.txt asks, and say why" in {
      val answer = refusal(Crawler, Some("203.0.113.40"))
      answer.map(_.header.status) mustBe Some(FORBIDDEN)
      answer.map(result => contentAsString(Future.successful(result))) mustBe Some(FilterAccessLog.RobotsTxtRefusal)
    }

    "open for a browser" in {
      refusal(Browser, Some("203.0.113.41")) mustBe None
    }

    "open for a crawler's name from a whitelisted address, which the filter holds to nothing either" in {
      refusal(Crawler, None) mustBe None
    }
  }
}
