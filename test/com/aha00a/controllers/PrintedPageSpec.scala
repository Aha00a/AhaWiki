package com.aha00a.controllers

import anorm.SQL
import com.aha00a.tests.HarnessFixture
import com.aha00a.tests.TestApplication
import com.aha00a.tests.TestSchema
import logics.SessionLogic
import models.WikiActors
import org.apache.pekko.actor.ActorSystem
import org.scalatest.BeforeAndAfterAll
import org.scalatestplus.play.PlaySpec
import org.scalatestplus.play.guice.GuiceOneAppPerSuite
import play.api.Application
import play.api.cache.SyncCacheApi
import play.api.inject.bind
import play.api.inject.guice.GuiceApplicationBuilder
import play.api.test.FakeRequest
import play.api.test.Helpers._

import java.nio.file.Paths

/** The page `test/manual/print/` draws as a sheet of paper has it: a whole page as the server writes
  * one, from the bar at its top to its footer, kept in `page.html` (HarnessFixture).
  *
  * It is an old revision of a page with a contents box, a table to sort and a block of code, opened
  * by someone who may edit it: what is not for paper -- the bar, the notice over an old revision,
  * the box of who changed the page, the contents' button, the row of filters, the buttons of a
  * block, the button to the top, the footer -- is all on it. Until 2027-01-02 nothing looked at a
  * page in print; that day three `!important` came out of the rules that hide these, and what had
  * measured the result was a script of the day.
  *
  * Two things of a page differ from one run to the next and are taken out of what is kept: the
  * version each stylesheet and script is asked for with, and the time the footer's `[[Uptime]]`
  * says. The harness reads the files of the checkout, whatever their versions.
  *
  * The site has a seq and host of its own, because the memory caches are shared by every spec in
  * the JVM and keyed by site. */
class PrintedPageSpec extends PlaySpec with GuiceOneAppPerSuite with BeforeAndAfterAll {

  private val dbName = TestApplication.randomDbName("printed_page")
  private val host = "printed-page.test"
  private val actorSystem = ActorSystem(s"$dbName-actors")

  override def fakeApplication(): Application =
    GuiceApplicationBuilder()
      .configure(TestApplication.baseConfiguration(dbName))
      .overrides(
        bind[SyncCacheApi].toInstance(new TestApplication.TestSyncCacheApi),
        bind[WikiActors].toInstance(WikiActors(actorSystem.deadLetters, actorSystem.deadLetters)),
      )
      .build()

  private val text = Seq(
    "= Printed",
    "Words before the contents.",
    "== Rows",
    "[[[#!Table tsv 1",
    "Name\tCount",
    "가\t1",
    "나\t2",
    "]]]",
    "== Code",
    // Not a `#!Vim`: that block is drawn by the machine's own vim, and one without it draws the
    // text alone, so the page would be another from one machine to the next. The first day's was,
    // and the spec passed where it was written and failed in CI.
    "[[[#!Text",
    "a line of code",
    "]]]",
    "== Third",
    "Words of the third.",
    "== Fourth",
    "Words of the fourth.",
    // A page has its contents listed from the seventh heading on.
    "== Fifth",
    "Words of the fifth.",
    "== Sixth",
    "Words of the sixth.",
    "== Seventh",
    "Words of the seventh.",
  ).mkString("\n")

  override def beforeAll(): Unit = {
    super.beforeAll()
    app.injector.instanceOf[play.api.db.Database].withConnection { implicit connection =>
      TestSchema.createAll()
      Seq(
        "INSERT INTO Site (seq, name, abbr, mainDomain) VALUES (64, 'PrintedPage', 'PrintedPage', 'printed-page.test')",
        "INSERT INTO SiteDomain (site, domain) VALUES (64, 'printed-page.test')",
        "INSERT INTO `User` (seq, nickname) VALUES (65, 'editor')",
        "INSERT INTO UserEmail (`user`, email, isPrimary) VALUES (65, 'editor@example.com', TRUE)",
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (64, '', 'All', '', 'All', 1)",
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (64, '', 'All', 'editor@example.com', 'Exact', 2)",
      ).foreach(sql => SQL(sql).execute())
      SQL("INSERT INTO Page (site, name, revision, dateTime, `user`, remoteAddress, comment, content) VALUES (64, 'Printed', 1, '2026-09-01 10:00:00', 65, '127.0.0.1', 'first', {text})")
        .on("text" -> text).execute()
      SQL("INSERT INTO Page (site, name, revision, dateTime, `user`, remoteAddress, comment, content) VALUES (64, 'Printed', 2, '2026-09-02 10:00:00', 65, '127.0.0.1', 'second', {text})")
        .on("text" -> (text + "\nA line more.")).execute()
    }
    TestApplication.resetMemoryCaches()
  }

  override def afterAll(): Unit = {
    TestApplication.resetMemoryCaches()
    actorSystem.terminate()
    super.afterAll()
  }

  /** The page as it is kept: without what is another thing on every run. */
  private def steady(html: String): String = html
    .replaceAll("""\?v=[0-9a-f]{10}(?=")""", "")
    .replaceAll("""(<span class="Macro InlineMacro Uptime">)[^<]*(</span>)""", "$1$2")

  "an old revision of a page, opened by someone who may edit it" should {
    "be what the harness draws" in {
      val html = steady(contentAsString(route(app, FakeRequest(GET, "/w/Printed?revision=1")
        .withHeaders(HOST -> host, ACCEPT_LANGUAGE -> "en-US")
        .withSession(SessionLogic.sessionKeySeq -> "65", SessionLogic.sessionKeyNickname -> "editor")).get))
      // What the harness counts on being there, said here too: a page without one of them would be kept
      // as gladly, and the harness would have nothing to find it hidden.
      for (marker <- Seq("""<nav class="topNavbar""", """class="oldRevisionNotice"""", """class="revisionInfo""", """<div class="footer">""",
        """id="backToTop"""", """id="scrollProgressBar"""", """<div class="toc"""", """class="tocToggle"""", "tablesorter", "a line of code"))
        withClue(marker) { html must include(marker) }

      val committed = HarnessFixture.read(Paths.get("test/manual/print").resolve("page.html"), html)
      withClue(HarnessFixture.writeAgain(this)) {
        html mustBe committed
      }
    }
  }
}
