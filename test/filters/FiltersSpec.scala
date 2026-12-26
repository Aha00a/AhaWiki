package filters

import anorm._
import com.aha00a.tests.TestApplication
import com.aha00a.tests.TestSchema
import models.WikiActors
import org.apache.pekko.actor.ActorRef
import org.apache.pekko.actor.ActorSystem
import org.apache.pekko.stream.Materializer
import org.apache.pekko.stream.scaladsl.Source
import org.apache.pekko.util.ByteString
import org.scalatest.BeforeAndAfterAll
import org.scalatestplus.play.PlaySpec
import org.scalatestplus.play.guice.GuiceOneAppPerSuite
import play.api.Application
import play.api.cache.SyncCacheApi
import play.api.db.Database
import play.api.inject.bind
import play.api.inject.guice.GuiceApplicationBuilder
import play.api.mvc.EssentialAction
import play.api.mvc.Result
import play.api.test.FakeRequest
import play.api.test.Helpers._

import scala.concurrent.Future

/**
 * What the filters do about a request's body before any action sees it: whose token is looked for in it
 * (Filters), and how many fields it may have (FilterBodyFields).
 *
 * The whole chain, as the server runs it, over bodies that come in pieces as a network brings them.
 */
class FiltersSpec extends PlaySpec with GuiceOneAppPerSuite with BeforeAndAfterAll {
  private val dbName = TestApplication.randomDbName("filters")
  private val actorSystem = ActorSystem(s"$dbName-actors")
  private val host = "filters.test"

  override def fakeApplication(): Application =
    GuiceApplicationBuilder()
      .configure(TestApplication.baseConfiguration(dbName) ++ Map("play.http.filters" -> "Filters"))
      .overrides(
        bind[SyncCacheApi].toInstance(new TestApplication.TestSyncCacheApi),
        bind[WikiActors].toInstance(WikiActors(actorSystem.deadLetters, actorSystem.deadLetters)),
        bind[ActorRef].qualifiedWith("access-log-actor").toInstance(actorSystem.deadLetters),
      ).build()

  override def beforeAll(): Unit = {
    super.beforeAll()
    app.injector.instanceOf[Database].withConnection { implicit connection =>
      TestSchema.createAll()
      Seq(
        "INSERT INTO Site (seq, name, abbr, mainDomain) VALUES (1, 'Filters', 'Filters', 'filters.test')",
        "INSERT INTO SiteDomain (site, domain) VALUES (1, 'filters.test')",
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (1, '', 'All', '', 'All', 1)",
      ).foreach(sql => SQL(sql).execute())
    }
    TestApplication.resetMemoryCaches()
  }

  override def afterAll(): Unit = {
    TestApplication.resetMemoryCaches()
    actorSystem.terminate()
    super.afterAll()
  }

  // A visitor's session with a token in it, as GET /api/csrf gives anyone, and the token as a page would send it.
  private lazy val (visitor: Seq[(String, String)], token: String) = {
    val answer = route(app, FakeRequest(GET, "/api/csrf").withHeaders(HOST -> host)).get
    (session(answer).data.toSeq, (contentAsJson(answer) \ "value").as[String])
  }

  private val AsForm = "application/x-www-form-urlencoded"
  private val AsUpload = "multipart/form-data; boundary=Boundary"

  /** `body` sent to `path` by a visitor whose browser sends its cookies with everything. */
  private def send(path: String, contentType: String, body: Source[ByteString, _], more: (String, String)*): Future[Result] = {
    implicit val materializer: Materializer = app.materializer
    val request = FakeRequest(POST, path).withHeaders((Seq(HOST -> host, COOKIE -> "a=b", CONTENT_TYPE -> contentType, TRANSFER_ENCODING -> "chunked") ++ more): _*).withSession(visitor: _*)
    val (tagged, handler) = app.requestHandler.handlerForRequest(request)
    handler.asInstanceOf[EssentialAction](tagged).run(body)
  }

  // Seven bytes at a time, so that nothing that is looked for in a body comes whole.
  private def pieces(body: String): Source[ByteString, _] = Source(ByteString(body).grouped(7).toList)

  private def part(name: String, value: String): String =
    s"--Boundary\r\nContent-Disposition: form-data; name=\"$name\"\r\n\r\n$value\r\n"
  private def file(content: String): String =
    s"--Boundary\r\nContent-Disposition: form-data; name=\"file\"; filename=\"a.txt\"\r\nContent-Type: text/plain\r\n\r\n$content\r\n"
  private val End = "--Boundary--\r\n"

  private val NotOneOfOurs = "pageName and file are required"

  "an upload" should {
    "be let in by the token in its header" in {
      val answer = send("/api/uploadAttachment", AsUpload, pieces(part("a", "b") + End), "Csrf-Token" -> token)
      status(answer) mustBe BAD_REQUEST
      contentAsString(answer) mustBe NotOneOfOurs
    }

    "not be let in by a token in its body, which is not waited for" in {
      status(send("/api/uploadAttachment", AsUpload, pieces(part("csrfToken", token) + End))) mustBe FORBIDDEN
      status(send("/api/uploadAttachment", AsUpload, Source.maybe[ByteString])) mustBe FORBIDDEN
      status(send("/api/uploadAttachment", AsUpload, Source.maybe[ByteString], "Csrf-Token" -> "another")) mustBe FORBIDDEN
    }
  }

  "a form" should {
    def form(fields: Int): Source[ByteString, _] =
      pieces(s"csrfToken=${java.net.URLEncoder.encode(token, "UTF-8")}&name=Somewhere&text=written" + (4 to fields).map(i => s"&a$i=b").mkString)
    def upload(parts: Int): Source[ByteString, _] = pieces((1 to parts).map(i => part(s"a$i", "b")).mkString + End)

    "be read as far as a thousand fields, however its body is written" in {
      val preview = send("/preview", AsForm, form(1000))
      status(preview) mustBe OK
      contentAsString(preview) must include("written")
      contentAsString(send("/api/uploadAttachment", AsUpload, upload(999), "Csrf-Token" -> token)) mustBe NotOneOfOurs
    }

    "be refused when it has more" in {
      Seq(
        send("/preview", AsForm, form(1002)),
        send("/api/uploadAttachment", AsUpload, upload(1001), "Csrf-Token" -> token),
        // Where nobody is asked for a token, as here for want of one, it is the same.
        send("/api/v1/pages/metadata", AsForm, form(1002)),
      ).foreach { answer =>
        status(answer) mustBe BAD_REQUEST
        contentAsString(answer) mustBe FilterBodyFields.Refusal
      }
    }

    "not have the lines of a file for its fields" in {
      val lines = file("--\n--Bound\r\n\n--Boundar\r\n" * 2000)
      contentAsString(send("/api/uploadAttachment", AsUpload, pieces(part("a", "b") + lines + End), "Csrf-Token" -> token)) mustBe NotOneOfOurs
    }
  }
}
