package com.aha00a.controllers

import anorm.SQL
import anorm.SqlParser.flatten
import anorm.SqlParser.long
import anorm.SqlParser.str
import com.aha00a.tests.TestApplication
import com.aha00a.tests.TestSchema
import controllers.WikiAttachment
import logics.SessionLogic
import org.scalatest.BeforeAndAfterAll
import org.scalatestplus.play.PlaySpec
import org.scalatestplus.play.guice.GuiceOneAppPerSuite
import play.api.Application
import play.api.cache.SyncCacheApi
import play.api.db.Database
import play.api.inject.bind
import play.api.inject.guice.GuiceApplicationBuilder
import play.api.libs.Files.SingletonTemporaryFileCreator
import play.api.libs.Files.TemporaryFile
import play.api.mvc.Action
import play.api.mvc.MultipartFormData
import play.api.mvc.MultipartFormData.FilePart
import play.api.mvc.Result
import play.api.test.FakeRequest
import play.api.test.Helpers._

import scala.concurrent.Future

/**
 * What the editor's two uploads, a dropped file and a pasted picture, refuse, and what they write down
 * of a file S3 did not take. S3 is not configured here, so none is taken, and nothing leaves the machine.
 *
 * How large a body they take is WikiAttachmentUploadLimitSpec's, and their token FiltersSpec's.
 */
class WikiAttachmentUploadSpec extends PlaySpec with GuiceOneAppPerSuite with BeforeAndAfterAll {

  private val host = "upload.test"

  override def fakeApplication(): Application =
    GuiceApplicationBuilder()
      .configure(TestApplication.baseConfiguration(TestApplication.randomDbName("upload")))
      .overrides(bind[SyncCacheApi].toInstance(new TestApplication.TestSyncCacheApi))
      .build()

  private def db: Database = app.injector.instanceOf[Database]

  override def beforeAll(): Unit = {
    super.beforeAll()
    db.withConnection { implicit connection =>
      TestSchema.createAll()
      Seq(
        s"INSERT INTO Site (seq, name, abbr, mainDomain) VALUES (75, 'Upload', 'Upload', '$host')",
        s"INSERT INTO SiteDomain (site, domain) VALUES (75, '$host')",
        // Anybody reads; who is logged in uploads, though not to Closed.
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (75, '', 'All', '', 'All', 1)",
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (75, '', 'All', '', 'Login', 16)",
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (75, 'Closed', 'Exact', '', 'All', 1)",
        "INSERT INTO `User` (seq, nickname) VALUES (75, 'uploader')",
        "INSERT INTO UserEmail (`user`, email, isPrimary) VALUES (75, 'uploader@example.com', 1)",
      ).foreach(sql => SQL(sql).execute())
    }
    TestApplication.resetMemoryCaches()
    logics.AhaWikiCacheMemoryDomainSite.refresh()(db)
  }

  override def afterAll(): Unit = {
    TestApplication.resetMemoryCaches()
    super.afterAll()
  }

  private val uploader = Seq(
    SessionLogic.sessionKeySeq -> "75", SessionLogic.sessionKeyNickname -> "uploader", SessionLogic.sessionKeyLoginEmail -> "uploader@example.com",
  )

  private def file(name: String, contentType: Option[String]): FilePart[TemporaryFile] =
    FilePart("file", name, contentType, SingletonTemporaryFileCreator.create("upload", "spec"), fileSize = 7)

  private def send(action: Action[MultipartFormData[TemporaryFile]], page: Option[String], part: Option[FilePart[TemporaryFile]], session: Seq[(String, String)] = uploader): Future[Result] =
    action(FakeRequest(POST, "/").withHeaders(HOST -> host).withSession(session: _*)
      .withBody(MultipartFormData[TemporaryFile](page.map(name => "pageName" -> Seq(name)).toMap, part.toSeq, Seq.empty)))

  private def answered(answer: Future[Result]): (Int, String) = (status(answer), contentAsString(answer))

  private def written: Seq[(String, String, String, Long, Long, String)] = db.withConnection { implicit connection =>
    try SQL("SELECT pageName, originalFilename, contentType, fileSize, `user`, status FROM Attachment ORDER BY seq")
      .as((str("pageName") ~ str("originalFilename") ~ str("contentType") ~ long("fileSize") ~ long("user") ~ str("status")).map(flatten).*)
    finally SQL("DELETE FROM Attachment").execute()
  }

  private def controller = app.injector.instanceOf[WikiAttachment]
  private val textFile = file("note.txt", Some("text/plain"))
  private val picture = file("image.png", Some("image/png"))

  for ((what, action, part) <- Seq[(String, () => Action[MultipartFormData[TemporaryFile]], FilePart[TemporaryFile])](
    ("A dropped file", () => controller.uploadAttachment(), textFile),
    ("A pasted picture", () => controller.uploadClipboardImage(), picture),
  )) {
    what should {
      "say which page it is for, and be there" in {
        for ((page, sent) <- Seq((None, Some(part)), (Some(" "), Some(part)), (Some("Notes"), None)))
          answered(send(action(), page, sent)) mustBe ((BAD_REQUEST, "pageName and file are required"))
      }

      "be refused of whoever may not upload to the page" in {
        answered(send(action(), Some("Notes"), Some(part), session = Seq.empty)) mustBe ((FORBIDDEN, "Permission denied."))
        answered(send(action(), Some("Closed"), Some(part))) mustBe ((FORBIDDEN, "Permission denied."))
        written mustBe Seq.empty
      }
    }
  }

  "A dropped file" should {
    "have a name" in {
      answered(send(controller.uploadAttachment(), Some("Notes"), Some(file(" ", Some("text/plain"))))) mustBe ((BAD_REQUEST, "invalid file name"))
      written mustBe Seq.empty
    }

    "be written down as one that failed when S3 does not take it" in {
      answered(send(controller.uploadAttachment(), Some(" Notes "), Some(textFile))) mustBe ((INTERNAL_SERVER_ERROR, "File upload failed."))
      answered(send(controller.uploadAttachment(), Some("Notes"), Some(file("no type", None)))) mustBe ((INTERNAL_SERVER_ERROR, "File upload failed."))
      written mustBe Seq(("Notes", "note.txt", "text/plain", 7L, 75L, "Failed"), ("Notes", "no type", "application/octet-stream", 7L, 75L, "Failed"))
    }
  }

  "A pasted picture" should {
    "be a picture" in {
      for (type_ <- Seq(Some("text/plain"), None))
        answered(send(controller.uploadClipboardImage(), Some("Notes"), Some(file("image.png", type_)))) mustBe ((BAD_REQUEST, "only image is supported"))
      written mustBe Seq.empty
    }

    "be written down as one that failed when S3 does not take it, under a name of its own" in {
      answered(send(controller.uploadClipboardImage(), Some("Notes"), Some(picture))) mustBe ((INTERNAL_SERVER_ERROR, "Image upload failed."))
      written mustBe Seq(("Notes", "clipboard", "image/png", 7L, 75L, "Failed"))
    }
  }
}
