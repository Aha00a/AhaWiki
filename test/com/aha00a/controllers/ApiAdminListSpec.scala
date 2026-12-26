package com.aha00a.controllers

import anorm.SQL
import com.aha00a.tests.TestApplication
import com.aha00a.tests.TestSchema
import logics.SessionLogic
import org.scalatest.BeforeAndAfterAll
import org.scalatestplus.play.PlaySpec
import org.scalatestplus.play.guice.GuiceOneAppPerSuite
import play.api.Application
import play.api.cache.SyncCacheApi
import play.api.db.Database
import play.api.inject.bind
import play.api.inject.guice.GuiceApplicationBuilder
import play.api.libs.json.JsValue
import play.api.test.FakeRequest
import play.api.test.Helpers._

/**
 * What the admin's two long lists, of users and of requests, are asked for in their address: which page of
 * the list, how long a page is, words to look for and an order. The order goes into the SQL as a column's
 * name, so only the names each list knows may get there.
 */
class ApiAdminListSpec extends PlaySpec with GuiceOneAppPerSuite with BeforeAndAfterAll {

  override def fakeApplication(): Application =
    GuiceApplicationBuilder()
      .configure(TestApplication.baseConfiguration(TestApplication.randomDbName("admin_list")))
      .overrides(bind[SyncCacheApi].toInstance(new TestApplication.TestSyncCacheApi))
      .build()

  override def beforeAll(): Unit = {
    super.beforeAll()
    app.injector.instanceOf[Database].withConnection { implicit connection =>
      TestSchema.createAll()
      Seq(
        "INSERT INTO Site (seq, name, abbr) VALUES (1, 'SiteA', 'SiteA')",
        "INSERT INTO `User` (seq, nickname, created) VALUES (1, 'superadmin', '2020-01-01'), (2, 'carol', '2020-01-04'), (3, 'bob_b', '2020-01-03'), (4, 'bobcat', '2020-01-02')",
      ).foreach(sql => SQL(sql).execute())
      for (((uri, status), i) <- Seq("/w/One" -> 200, "/w/Two" -> 404, "/w/100%" -> 301, "/w/Four" -> 500).zipWithIndex)
        SQL("INSERT INTO AccessLog (seq, site, method, scheme, host, uri, remoteAddress, userAgent, status, durationMilli) VALUES ({seq}, 1, 'GET', 'https', 'a.test', {uri}, '127.0.0.1', 'spec', {status}, 1)")
          .on("seq" -> (i + 1), "uri" -> uri, "status" -> status).execute()
    }
    TestApplication.resetMemoryCaches()
  }

  private def asked(list: String, query: String): JsValue = {
    val answer = route(app, FakeRequest(GET, s"/api/Admin/$list?$query").withSession(SessionLogic.sessionKeySeq -> "1", SessionLogic.sessionKeyNickname -> "superadmin")).get
    status(answer) mustBe OK
    contentAsJson(answer)
  }

  private def rows(answer: JsValue): Seq[Long] = (answer \ "array" \\ "seq").map(_.as[Long]).toSeq
  private def shape(answer: JsValue): (Int, Int, Long) = ((answer \ "page").as[Int], (answer \ "pageSize").as[Int], (answer \ "count").as[Long])

  for ((list, newest, (word, found), (column, inItsOrder)) <- Seq(
    ("AccessLogs", Seq(4L, 3L, 2L, 1L), ("One", Seq(1L)), ("status", Seq(1L, 3L, 2L, 4L))),
    ("Users", Seq(4L, 3L, 2L, 1L), ("carol", Seq(2L)), ("created", Seq(1L, 4L, 3L, 2L))),
  )) {
    s"The list of $list" should {
      "be its first twenty, the newest first, when nothing is asked" in {
        val answer = asked(list, "")
        rows(answer) mustBe newest
        shape(answer) mustBe ((1, 20, 4L))
      }

      "be a page of it, of as many as are asked, from one to a thousand" in {
        rows(asked(list, "page=2&pageSize=3")) mustBe newest.drop(3)
        for ((query, page, pageSize) <- Seq(("page=0&pageSize=0", 1, 1), ("page=-3&pageSize=5000", 1, 1000), ("page=x&pageSize=", 1, 20)))
          shape(asked(list, query)) mustBe ((page, pageSize, 4L))
        rows(asked(list, "page=2147483647&pageSize=1000")) mustBe Seq.empty
      }

      "be what a word is in, and take a percent sign for one" in {
        val answer = asked(list, s"search=+$word+")
        rows(answer) mustBe found
        shape(answer) mustBe ((1, 20, 1L))
        rows(asked(list, "search=%25")) mustBe (if (list == "AccessLogs") Seq(3L) else Seq.empty)
      }

      "be in the order of a column it knows, and of no other" in {
        rows(asked(list, s"sortBy=$column&sortOrder=ASC")) mustBe inItsOrder
        rows(asked(list, s"sortBy=$column")) mustBe inItsOrder.reverse
        rows(asked(list, "sortBy=seq&sortOrder=asc")) mustBe newest.reverse
        rows(asked(list, "sortBy=remote,(SELECT+1)&sortOrder=up")) mustBe newest
      }
    }
  }
}
