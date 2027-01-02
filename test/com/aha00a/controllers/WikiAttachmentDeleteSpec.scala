package com.aha00a.controllers

import anorm.SqlParser.str
import anorm._
import com.aha00a.tests.TestApplication
import com.aha00a.tests.TestSchema
import logics.SessionLogic
import models.WikiActors
import models.tables.Page
import org.apache.pekko.actor.ActorSystem
import org.scalatest.BeforeAndAfterAll
import org.scalatest.concurrent.Eventually.eventually
import org.scalatestplus.play.PlaySpec
import org.scalatestplus.play.guice.GuiceOneAppPerSuite
import play.api.Application
import play.api.cache.SyncCacheApi
import play.api.db.Database
import play.api.inject.bind
import play.api.inject.guice.GuiceApplicationBuilder
import play.api.mvc.Result
import play.api.test.FakeRequest
import play.api.test.Helpers._

import java.time.LocalDateTime
import scala.concurrent.Future

/**
 * What `POST /api/deleteAttachment` deletes. Since 2026-12-01 a file the page's latest text still
 * names is kept, with 409, unless the request says `evenIfNamed=true` (WikiAttachment.deleteAttachment).
 * Until then any attachment of the page was deleted on request, and a Kanban board asked for every
 * file a deleted card listed -- other cards' files among them -- before the card's removal was saved.
 *
 * And what a delete does since 2027-01-02: it keeps the file, its row Trashed and nothing asked of
 * S3, for a site admin to restore (AttachmentLogic.trashAlone). S3 is not configured here, and until
 * that day a delete that got past the check failed at it with 500 and left its row Uploaded.
 */
class WikiAttachmentDeleteSpec extends PlaySpec with GuiceOneAppPerSuite with BeforeAndAfterAll {

  private val dbName = TestApplication.randomDbName("attachment_delete")
  private lazy val actorSystem = ActorSystem("attachment-delete-spec")
  // The pages the calculator was asked for, in the place of the calculator.
  private val asked = new java.util.concurrent.ConcurrentLinkedQueue[String]()
  private lazy val calculator = actorSystem.actorOf(org.apache.pekko.actor.Props(new org.apache.pekko.actor.Actor {
    def receive: Receive = { case calculate: actors.ActorPageCalculator.Calculate => asked.add(calculate.name); () }
  }))

  override def fakeApplication(): Application =
    GuiceApplicationBuilder()
      .configure(TestApplication.baseConfiguration(dbName) ++ Map(
        // Blank already; said here because what the cases mean depends on it.
        "AhaWiki.aws.AWS_REGION" -> "",
        "AhaWiki.aws.s3.bucket" -> "",
      ))
      .overrides(
        bind[SyncCacheApi].toInstance(new TestApplication.TestSyncCacheApi),
        bind[WikiActors].toInstance(WikiActors(calculator, actorSystem.deadLetters)),
      )
      .build()

  private def db: Database = app.injector.instanceOf[Database]

  private implicit val site: models.tables.Site = models.tables.Site(1, "TestWiki", "TestWiki", "localhost")

  override def beforeAll(): Unit = {
    super.beforeAll()
    db.withConnection { implicit connection =>
      TestSchema.createAll()
      Seq(
        "INSERT INTO Site (seq, name, abbr, mainDomain) VALUES (1, 'TestWiki', 'TestWiki', 'localhost')",
        "INSERT INTO SiteDomain (site, domain) VALUES (1, 'localhost')",
        "INSERT INTO User (seq, nickname) VALUES (1, 'owner')",
        "INSERT INTO UserEmail (`user`, email, isPrimary) VALUES (1, 'owner@example.com', TRUE)",
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (1, '', 'All', '', 'Login', 255)",
      ).foreach(sql => SQL(sql).execute())
    }
    TestApplication.resetMemoryCaches()
  }

  override def afterAll(): Unit = {
    actorSystem.terminate()
    super.afterAll()
  }

  private def insertPage(name: String, content: String): Unit =
    db.withConnection { implicit connection =>
      Page.insert(Page(name, 1, LocalDateTime.now(), None, Some(1), "127.0.0.1", "r1", isMinorEdit = false, content))
    }

  private def insertAttachment(pageName: String, objectKey: String): Unit =
    db.withConnection { implicit connection =>
      SQL"""
        INSERT INTO Attachment (site, pageName, originalFilename, storedFilename, bucket, objectKey, contentType, fileSize, status)
        VALUES (1, $pageName, 'a.png', 'a.png', 'test-bucket', $objectKey, 'image/png', 10, 'Uploaded')
      """.executeUpdate()
    }

  private def statusOf(objectKey: String): String =
    db.withConnection { implicit connection =>
      SQL"SELECT status FROM Attachment WHERE objectKey = $objectKey".as(str("status").single)
    }

  private def delete(pageName: String, objectKey: String, more: (String, String)*): Future[Result] =
    route(app, FakeRequest(POST, "/api/deleteAttachment")
      .withSession(SessionLogic.sessionKeySeq -> "1", SessionLogic.sessionKeyNickname -> "owner")
      .withFormUrlEncodedBody(Seq("pageName" -> pageName, "objectKey" -> objectKey) ++ more: _*)).get

  // A board with one card left, which names the file the deleted card named too.
  private def board(argument: String): String =
    Seq("[[[#!Kanban", "=== ToDo", "==== Keeper ==== #keeper", "===== Property", s" * Attachment: [[Attachment($argument)]]", "===== Activity", "]]]").mkString("\n")

  "Deleting an attachment" should {
    "keep a file the page still names, and say so with 409" in {
      insertPage("Named", board("a.png/a.2026-12-01T10-00-00.png"))
      insertAttachment("Named", "Attachment/1/Named/a.png/a.2026-12-01T10-00-00.png")

      val result = delete("Named", "a.png/a.2026-12-01T10-00-00.png")

      status(result) mustBe CONFLICT
      contentAsString(result) must include("still names")
      statusOf("Attachment/1/Named/a.png/a.2026-12-01T10-00-00.png") mustBe "Uploaded"
    }

    "keep it whichever spelling of the key the request and the page use" in {
      insertPage("Whole", board("Attachment/1/Whole/b.png/b.2026-12-01T10-00-00.png"))
      insertAttachment("Whole", "Attachment/1/Whole/b.png/b.2026-12-01T10-00-00.png")

      status(delete("Whole", "b.png/b.2026-12-01T10-00-00.png")) mustBe CONFLICT
      status(delete("Whole", "Attachment/1/Whole/b.png/b.2026-12-01T10-00-00.png")) mustBe CONFLICT
    }

    // Deleting keeps the file since 2027-01-02: its row Trashed and nothing asked of S3, which is
    // not configured here and answered 500 for these three until then.
    "go on to delete a file the page no longer names, which keeps it for a site admin to restore" in {
      insertPage("Unnamed", board("other.png/other.2026-12-01T10-00-00.png"))
      insertAttachment("Unnamed", "Attachment/1/Unnamed/c.png/c.2026-12-01T10-00-00.png")

      status(delete("Unnamed", "c.png/c.2026-12-01T10-00-00.png")) mustBe OK
      statusOf("Attachment/1/Unnamed/c.png/c.2026-12-01T10-00-00.png") mustBe "Trashed"
      // It is not the page's any more: a second request finds no such attachment.
      status(delete("Unnamed", "c.png/c.2026-12-01T10-00-00.png")) mustBe NOT_FOUND
    }

    "go on to delete a file of a page that was never saved, which names nothing" in {
      insertAttachment("NeverSaved", "Attachment/1/NeverSaved/d.png/d.2026-12-01T10-00-00.png")

      status(delete("NeverSaved", "d.png/d.2026-12-01T10-00-00.png")) mustBe OK
      statusOf("Attachment/1/NeverSaved/d.png/d.2026-12-01T10-00-00.png") mustBe "Trashed"
    }

    "go on to delete a file the page still names when the request says evenIfNamed, as the editor's list does" in {
      insertPage("Picked", board("e.png/e.2026-12-01T10-00-00.png"))
      insertAttachment("Picked", "Attachment/1/Picked/e.png/e.2026-12-01T10-00-00.png")

      status(delete("Picked", "e.png/e.2026-12-01T10-00-00.png", "evenIfNamed" -> "false")) mustBe CONFLICT
      status(delete("Picked", "e.png/e.2026-12-01T10-00-00.png", "evenIfNamed" -> "true")) mustBe OK
      statusOf("Attachment/1/Picked/e.png/e.2026-12-01T10-00-00.png") mustBe "Trashed"
    }

    // The object is still in S3, so a text that names the file could go on handing it out.
    "not draw a kept file where a text still names it, and leave it out of the page's list" in {
      insertPage("StillNamed", "before\n\n[[Attachment(f.png/f.2026-12-01T10-00-00.png)]]\n\nafter")
      insertAttachment("StillNamed", "Attachment/1/StillNamed/f.png/f.2026-12-01T10-00-00.png")
      def page() = contentAsString(route(app, FakeRequest(GET, "/w/StillNamed").withSession(SessionLogic.sessionKeySeq -> "1", SessionLogic.sessionKeyNickname -> "owner")).get)
      page() must not include "- deleted."

      status(delete("StillNamed", "f.png/f.2026-12-01T10-00-00.png", "evenIfNamed" -> "true")) mustBe OK

      page() must include("Attachment(f.png/f.2026-12-01T10-00-00.png) - deleted.")
      val list = route(app, FakeRequest(GET, "/api/pageAttachments?pageName=StillNamed").withSession(SessionLogic.sessionKeySeq -> "1", SessionLogic.sessionKeyNickname -> "owner")).get
      contentAsString(list) must not include "f.2026-12-01T10-00-00.png"

      // And the same note once it is deleted for good. Until 2027-01-02 an address was signed for a
      // file that was gone, and the page drew a picture that did not come.
      val seq = db.withConnection { implicit connection => SQL"SELECT seq FROM Attachment WHERE objectKey = 'Attachment/1/StillNamed/f.png/f.2026-12-01T10-00-00.png'".as(anorm.SqlParser.long("seq").single) }
      status(route(app, FakeRequest(DELETE, s"/api/Admin/Site/1/DeletedAttachments/$seq").withSession(SessionLogic.sessionKeySeq -> "1", SessionLogic.sessionKeyNickname -> "owner")).get) mustBe OK
      statusOf("Attachment/1/StillNamed/f.png/f.2026-12-01T10-00-00.png") mustBe "Deleted"
      page() must include("Attachment(f.png/f.2026-12-01T10-00-00.png) - deleted.")
    }

    // A page's picture is handed out with every link to the page -- a preview, the graph -- by an
    // address signed for whatever PageMeta.image names. A kept file's object is still there.
    "have the page calculated again, which takes a deleted file out of the page's picture, and a restored one back in" in {
      def calculate(): Unit = app.injector.instanceOf[services.ServicePageCalculator].calculate(site, "Pictured")(app.injector.instanceOf[WikiActors])
      def image(): Option[String] = db.withConnection { implicit connection =>
        SQL"SELECT image FROM PageMeta WHERE site = 1 AND name = 'Pictured'".as(SqlParser.get[Option[String]]("image").singleOpt).flatten.filter(_.nonEmpty)
      }
      def asOwner(method: String, url: String) = FakeRequest(method, url).withSession(SessionLogic.sessionKeySeq -> "1", SessionLogic.sessionKeyNickname -> "owner")
      insertPage("Pictured", "[[[#!Schema Thing\nname\tPictured\nimage\t[[Attachment(g.png/g.2026-12-01T10-00-00.png)]]\n]]]\nwords")
      insertAttachment("Pictured", "Attachment/1/Pictured/g.png/g.2026-12-01T10-00-00.png")
      calculate()
      image() mustBe Some("attachment:Pictured/g.png/g.2026-12-01T10-00-00.png")

      asked.clear()
      status(delete("Pictured", "g.png/g.2026-12-01T10-00-00.png", "evenIfNamed" -> "true")) mustBe OK
      eventually(asked.toArray.toSeq must contain("Pictured"))
      calculate()
      image() mustBe None

      asked.clear()
      val seq = db.withConnection { implicit connection => SQL"SELECT seq FROM Attachment WHERE objectKey = 'Attachment/1/Pictured/g.png/g.2026-12-01T10-00-00.png'".as(SqlParser.long("seq").single) }
      status(route(app, asOwner(POST, s"/api/Admin/Site/1/DeletedAttachments/$seq/restore")).get) mustBe OK
      eventually(asked.toArray.toSeq must contain("Pictured"))
      calculate()
      image() mustBe Some("attachment:Pictured/g.png/g.2026-12-01T10-00-00.png")
    }
  }
}
