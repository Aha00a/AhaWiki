package com.aha00a.controllers

import anorm.SQL
import com.aha00a.tests.HarnessFixture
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

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Files
import java.nio.file.Paths

/** The previews test/manual/heading-fold/ draws are those `POST /preview` answers.
  *
  * That harness gives the real editor scripts a preview of its `source.txt`, one of its
  * `several.txt` and one of its `blocks.txt`, and checks the folds they set up in them. It has no
  * server to ask, so the previews are files beside the texts, `preview.html`, `several.html` and
  * `blocks.html` (HarnessFixture): the sections, the class `==>` writes, the line numbers the
  * preview follows the cursor by. The second text is for those numbers above all: they are counted
  * from after the `#!` lines it begins with, and the contents, a page it includes and a quote in it
  * have numbers of their own, from 1. The third is for the headings a block has, which start no
  * section of the text's: a quote's start sections of its own, and Markdown's start none.
  *
  * The site has a seq and host of its own, because the memory caches are shared by every spec in
  * the JVM and keyed by site.
  */
class HeadingFoldPreviewSpec extends PlaySpec with GuiceOneAppPerSuite with BeforeAndAfterAll {

  private val dbName = TestApplication.randomDbName("heading_fold")
  private val host = "heading-fold.test"
  private val directory = Paths.get("test", "manual", "heading-fold")

  override def fakeApplication(): Application = {
    GuiceApplicationBuilder()
      .configure(TestApplication.baseConfiguration(dbName))
      .overrides(bind[SyncCacheApi].toInstance(new TestApplication.TestSyncCacheApi))
      .build()
  }

  override def beforeAll(): Unit = {
    super.beforeAll()
    app.injector.instanceOf[play.api.db.Database].withConnection { implicit connection =>
      TestSchema.createAll()
      Seq(
        "INSERT INTO Site (seq, name, abbr, mainDomain) VALUES (91, 'HeadingFold', 'HeadingFold', 'heading-fold.test')",
        "INSERT INTO SiteDomain (site, domain) VALUES (91, 'heading-fold.test')",
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (91, '', 'All', '', 'All', 4)",
        // What several.txt includes.
        "INSERT INTO `User` (seq, nickname) VALUES (91, 'heading-fold')",
        "INSERT INTO Page (site, name, revision, dateTime, `user`, remoteAddress, comment, content) " +
          "VALUES (91, 'HeadingFoldIncluded', 1, NOW(), 91, '127.0.0.1', '', 'Included text.')",
        "INSERT INTO PageMeta (site, name, revision) VALUES (91, 'HeadingFoldIncluded', 1)",
      ).foreach(sql => SQL(sql).execute())
    }
    TestApplication.resetMemoryCaches()
  }

  override def afterAll(): Unit = {
    TestApplication.resetMemoryCaches()
    super.afterAll()
  }

  /** What the server answers for one of the harness's texts, which the file beside it must hold. */
  private def previewOf(text: String, preview: String): String = {
    val source = new String(Files.readAllBytes(directory.resolve(text)), UTF_8)
    val html = contentAsString(route(app, FakeRequest(POST, "/preview").withHeaders(HOST -> host)
      .withFormUrlEncodedBody("name" -> "HeadingFold", "text" -> source)).get)
    val committed = HarnessFixture.read(directory.resolve(preview), html)
    withClue(HarnessFixture.writeAgain(this)) {
      html mustBe committed
    }
    html
  }

  // After each, what the harness counts on, should the file be written again without anyone reading it.
  "the heading-fold harness's previews" should {
    "be what the server answers for its source" in {
      val html = previewOf("source.txt", "preview.html")
      html must include ("sectionCollapsed")
      html must include ("data-line-start=\"6\"")
    }

    "be what it answers for its text of several folded sections" in {
      val html = previewOf("several.txt", "several.html")
      html must include ("<p data-line-start=\"2\">Season text.</p>")
      html must include ("<li data-line-start=\"1\"><a href=\"#Season\">Season</a></li>")
      html must include ("<p data-line-start=\"1\">Included text.</p>")
      html must include ("<p data-line-start=\"1\">Quoted text.</p>")
    }

    "be what it answers for its text of headings in blocks" in {
      val html = previewOf("blocks.txt", "blocks.html")
      html must include ("<div class=\"InterpreterRenderContent\"><h2>Marked</h2>")
      html must include ("<blockquote><div></div><div class=\"HeadingWrapperQuoted\">")
      html must include ("</div><div class=\"HeadingWrapperPart\">")
    }
  }
}
