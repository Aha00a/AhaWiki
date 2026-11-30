package com.aha00a.controllers

import com.aha00a.tests.TestApplication
import com.aha00a.tests.TestSchema
import org.scalatest.BeforeAndAfterAll
import org.scalatestplus.play.PlaySpec
import org.scalatestplus.play.guice.GuiceOneAppPerSuite
import play.api.Application
import play.api.cache.SyncCacheApi
import play.api.inject.bind
import play.api.inject.guice.GuiceApplicationBuilder
import play.api.test.FakeRequest
import play.api.test.Helpers._

import java.sql.DriverManager

/** Pins the one error envelope, `{"error": "<message>"}`, on the paths that used to answer
  * with something else. Dev ApiResponse records what each of these was and who was checked
  * before the change: every first-party consumer either throws on `!response.ok` without
  * reading the body, or already accepts both the old and the new shape. Envelope bodies had
  * no spec before this — status codes were guarded, shapes were not — which is exactly how
  * three-and-a-half shapes accumulated.
  */
class ApiErrorEnvelopeSpec extends PlaySpec with GuiceOneAppPerSuite with BeforeAndAfterAll {

  private val dbName = TestApplication.randomDbName("api_envelope")

  override def fakeApplication(): Application = {
    GuiceApplicationBuilder()
      .configure(TestApplication.baseConfiguration(dbName))
      .overrides(bind[SyncCacheApi].toInstance(new TestApplication.TestSyncCacheApi))
      .build()
  }

  override def beforeAll(): Unit = {
    super.beforeAll()
    Class.forName("org.h2.Driver")
    val connection = DriverManager.getConnection(TestApplication.h2Url(dbName), "sa", "")
    TestSchema.createAll()(connection)
    // A site everyone may read, so that a missing name is answered as missing. With no Permission
    // row nobody may read anything, and since 2026-12-01 a name nobody may read is denied before
    // whether it is a page is asked (ReaderWithoutPermissionSpec).
    val statement = connection.createStatement()
    Seq(
      "INSERT INTO Site (seq, name, abbr, mainDomain) VALUES (1, 'EnvelopeWiki', 'EnvelopeWiki', 'localhost')",
      "INSERT INTO SiteDomain (site, domain) VALUES (1, 'localhost')",
      "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (1, '', 'All', '', 'All', 1)",
    ).foreach(sql => statement.execute(sql))
    statement.close()
    connection.close()
    TestApplication.resetMemoryCaches()
  }

  "AccessDenied" should {
    "answer an API route with the JSON error envelope" in {
      val result = route(app, FakeRequest(GET, "/api/Admin/Sites")).get
      status(result) mustBe FORBIDDEN
      contentType(result) mustBe Some(JSON)
      (contentAsJson(result) \ "error").as[String] mustBe "Access denied."
    }

    "answer an HTML admin route with the same envelope, deliberately" in {
      // A non-admin navigating to /Admin/Sites directly sees JSON instead of a plain
      // sentence. That is the decision, not an accident: the admin UI never links a
      // non-admin here, and one denial shape beats two.
      val result = route(app, FakeRequest(GET, "/Admin/Sites")).get
      status(result) mustBe FORBIDDEN
      contentType(result) mustBe Some(JSON)
      (contentAsJson(result) \ "error").as[String] mustBe "Access denied."
    }
  }

  "ApiCrawler.get" should {
    "reject an unsafe URL with the error envelope, not {\"message\"}" in {
      val result = route(app, FakeRequest(GET, "/api/crawler?q=http://127.0.0.1/")).get
      status(result) mustBe FORBIDDEN
      contentType(result) mustBe Some(JSON)
      // The refusal itself, not any 403. Until 2026-11-21 nothing refused this URL: the request
      // went out to loopback, and this case passed only because nothing was listening there and
      // the failed connection also answers 403.
      (contentAsJson(result) \ "error").asOpt[String] mustBe Some("Blocked host")
      (contentAsJson(result) \ "message").asOpt[String] mustBe None
    }
  }

  "Api.pagePreview" should {
    // The last endpoint with its own error shape, {"success": false, "message"}, until 2026-11-21.
    "answer a missing page with the error envelope" in {
      val result = route(app, FakeRequest(GET, "/api/pagePreview/NoSuchPageForEnvelopeSpec")).get
      status(result) mustBe NOT_FOUND
      contentType(result) mustBe Some(JSON)
      (contentAsJson(result) \ "error").asOpt[String] mustBe Some("Page not found")
      (contentAsJson(result) \ "success").asOpt[Boolean] mustBe None
    }
  }

  "Api.pageRevision" should {
    "answer a missing page with revision 0 and nothing else" in {
      val result = route(app, FakeRequest(GET, "/api/pageRevision/NoSuchPageForEnvelopeSpec")).get
      status(result) mustBe OK
      contentType(result) mustBe Some(JSON)
      (contentAsJson(result) \ "revision").as[Long] mustBe 0L
      (contentAsJson(result) \ "status").asOpt[String] mustBe None
    }
  }

  "Api.renderAhaMark" should {
    "reject a bodyless request with the error envelope" in {
      val result = route(app, FakeRequest(POST, "/api/renderAhaMark/AnyPage")).get
      status(result) mustBe BAD_REQUEST
      contentType(result) mustBe Some(JSON)
      (contentAsJson(result) \ "error").as[String] mustBe "JSON body is required"
    }
  }
}
