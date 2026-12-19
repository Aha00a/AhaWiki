package com.aha00a.controllers

import anorm.SQL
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

/** The preview test/manual/heading-fold/ draws is the one `POST /preview` answers.
  *
  * That harness gives the real editor scripts a preview of its `source.txt` and checks the folds
  * they set up in it. It has no server to ask, so the preview is a file beside it, `preview.html`.
  * A copy of the renderer's markup made by hand would go on passing after the renderer changed --
  * the sections, the class `==>` writes, the line numbers the preview follows the cursor by -- so
  * the file is what the server answers, and this fails when the two part. To write it again:
  * `AHAWIKI_WRITE_FIXTURES=1 sbt "testOnly *HeadingFoldPreviewSpec"`.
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
      ).foreach(sql => SQL(sql).execute())
    }
    TestApplication.resetMemoryCaches()
  }

  override def afterAll(): Unit = {
    TestApplication.resetMemoryCaches()
    super.afterAll()
  }

  "the heading-fold harness's preview" should {
    "be what the server answers for its source" in {
      val source = new String(Files.readAllBytes(directory.resolve("source.txt")), UTF_8)
      val html = contentAsString(route(app, FakeRequest(POST, "/preview").withHeaders(HOST -> host)
        .withFormUrlEncodedBody("name" -> "HeadingFold", "text" -> source)).get)
      if (sys.env.get("AHAWIKI_WRITE_FIXTURES").contains("1")) {
        Files.write(directory.resolve("preview.html"), html.getBytes(UTF_8))
      }
      val committed = new String(Files.readAllBytes(directory.resolve("preview.html")), UTF_8)
      withClue("""write it again: AHAWIKI_WRITE_FIXTURES=1 sbt "testOnly *HeadingFoldPreviewSpec" -- """) {
        html mustBe committed
      }
      // What the harness counts on, should the file be written again without anyone reading it.
      html must include ("sectionCollapsed")
      html must include ("data-line-start=\"6\"")
    }
  }
}
