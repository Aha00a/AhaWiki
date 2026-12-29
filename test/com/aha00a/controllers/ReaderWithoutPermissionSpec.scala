package com.aha00a.controllers

import anorm.SQL
import com.aha00a.tests.TestApplication
import com.aha00a.tests.TestSchema
import logics.AhaWikiCacheMemoryPermission
import logics.SessionLogic
import models.tables.UserApiKey
import org.scalatest.BeforeAndAfterAll
import org.scalatestplus.play.PlaySpec
import org.scalatestplus.play.guice.GuiceOneAppPerSuite
import play.api.Application
import play.api.cache.SyncCacheApi
import play.api.db.Database
import play.api.inject.bind
import play.api.inject.guice.GuiceApplicationBuilder
import play.api.libs.json.Json
import play.api.mvc.AnyContentAsEmpty
import play.api.test.FakeRequest
import play.api.test.Helpers._

/**
 * What a wiki tells someone about a page they may not read. Not its text -- every surface checks
 * that -- but whether it is there at all, and what is drawn around the answer.
 *
 * Until 2026-12-01 a name nobody had saved was answered before the permission was asked: a
 * private wiki drew the engine's FrontPage to anyone, and a name that was a page came back denied
 * while one that was not came back missing, so typing names into the address -- or into the
 * page API, whose keys anyone with a Google account can make -- told a stranger which pages a
 * private wiki had. The rule now is that a name the reader may not read is answered as denied,
 * whether or not a page has it. For a name they may read, nothing changed.
 *
 * The footer is drawn on every screen, the denied one too, and was drawn once per site for an
 * hour, as whoever came first could see it. And a page whose every backlink was closed to the
 * reader still had a Backlinks heading, with nothing under it.
 *
 * Two sites. A private one, as SiteRequestLogic.approve makes it: its owner may do anything and
 * nobody else anything. And a public one with one page, and one name nobody has saved, closed
 * to all but one reader.
 */
class ReaderWithoutPermissionSpec extends PlaySpec with GuiceOneAppPerSuite with BeforeAndAfterAll {

  private val dbName = TestApplication.randomDbName("reader_without_permission")
  private val privateHost = "private.test"
  private val mixedHost = "mixed.test"

  // What only the engine's own FrontPage and footer say (conf/Page).
  private val engineFrontPage = "이 위키의 첫 화면입니다"
  private val engineFooter = "Powered by"

  private val cache = new TestApplication.TestSyncCacheApi

  override def fakeApplication(): Application = {
    GuiceApplicationBuilder()
      .configure(TestApplication.baseConfiguration(dbName))
      .overrides(bind[SyncCacheApi].toInstance(cache))
      .build()
  }

  private def db: Database = app.injector.instanceOf[Database]

  private var ownerKey = ""
  private var strangerKey = ""

  override def beforeAll(): Unit = {
    super.beforeAll()
    db.withConnection { implicit connection =>
      TestSchema.createAll()
      // remoteAddress is set for the reason AccessControlFilteringSpec gives; PageMeta is what
      // tells the page lists, and so the backlink filter, that a page exists.
      def page(site: Int, name: String, content: String): Seq[String] = Seq(
        "INSERT INTO Page (site, name, revision, dateTime, `user`, remoteAddress, comment, content) " +
          s"VALUES ($site, '$name', 1, NOW(), 61, '127.0.0.1', '', '$content')",
        s"INSERT INTO PageMeta (site, name, revision) VALUES ($site, '$name', 1)",
      )
      (Seq(
        "INSERT INTO Site (seq, name, abbr, mainDomain) VALUES (51, 'PrivateWiki', 'PrivateWiki', 'private.test')",
        "INSERT INTO SiteDomain (site, domain) VALUES (51, 'private.test')",
        "INSERT INTO Site (seq, name, abbr, mainDomain) VALUES (52, 'MixedWiki', 'MixedWiki', 'mixed.test')",
        "INSERT INTO SiteDomain (site, domain) VALUES (52, 'mixed.test')",
        "INSERT INTO `User` (seq, nickname) VALUES (61, 'owner')",
        "INSERT INTO UserEmail (`user`, email, isPrimary) VALUES (61, 'owner@example.com', TRUE)",
        "INSERT INTO `User` (seq, nickname) VALUES (62, 'stranger')",
        "INSERT INTO UserEmail (`user`, email, isPrimary) VALUES (62, 'stranger@example.com', TRUE)",
        "INSERT INTO `User` (seq, nickname) VALUES (63, 'reader')",
        "INSERT INTO UserEmail (`user`, email, isPrimary) VALUES (63, 'reader@example.com', TRUE)",
        // The private site: the one row approve() writes for one. With no row for anybody else,
        // nobody else may do anything.
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (51, '', 'All', 'owner@example.com', 'Exact', 255)",
        // The public site: everyone reads; PrivatePage and ClosedName, which no page has, only
        // `reader` and nobody, by Exact rows that outrank the All row.
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (52, '', 'All', '', 'All', 1)",
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (52, 'PrivatePage', 'Exact', '', 'All', 0)",
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (52, 'PrivatePage', 'Exact', 'reader@example.com', 'Exact', 1)",
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (52, 'ClosedName', 'Exact', '', 'All', 0)",
        // PublicPage is linked from the closed page and from nowhere else.
        "INSERT INTO CalculatedLink (site, src, dst, alias) VALUES (52, 'PrivatePage', 'PublicPage', '')",
      ) ++ page(51, "SecretPage", "private-secret-marker")
        ++ page(51, "SecretPage2", "private-second-marker")
        ++ page(51, ".footer", "private-footer-marker")
        ++ page(52, "PublicPage", "mixed-public-marker")
        ++ page(52, "PrivatePage", "mixed-private-marker")
        // A footer whose drawing depends on who looks: the closed page's text for `reader`,
        // Permission Denied for anyone else.
        ++ page(52, ".footer", "[[Include(PrivatePage)]]")
        ).foreach(sql => SQL(sql).execute())
      ownerKey = UserApiKey.insert(61, "owner key").rawKey
      strangerKey = UserApiKey.insert(62, "stranger key").rawKey
    }
    TestApplication.resetMemoryCaches()
  }

  override def afterAll(): Unit = {
    TestApplication.resetMemoryCaches()
    super.afterAll()
  }

  private def at(host: String)(method: String, url: String): FakeRequest[AnyContentAsEmpty.type] =
    FakeRequest(method, url).withHeaders(HOST -> host)

  private def as(host: String, seq: Long, nickname: String)(method: String, url: String): FakeRequest[AnyContentAsEmpty.type] =
    at(host)(method, url).withSession(SessionLogic.sessionKeySeq -> seq.toString, SessionLogic.sessionKeyNickname -> nickname)

  private def withKey(host: String, key: String)(method: String, url: String): FakeRequest[AnyContentAsEmpty.type] =
    at(host)(method, url).withHeaders(AUTHORIZATION -> s"Bearer $key")

  private def owner(method: String, url: String) = as(privateHost, 61, "owner")(method, url)
  private def stranger(method: String, url: String) = as(privateHost, 62, "stranger")(method, url)
  private def reader(method: String, url: String) = as(mixedHost, 63, "reader")(method, url)

  "a private wiki, to someone logged out" should {
    "answer every name as denied: a page's, one the engine ships, and one nobody has" in {
      for (name <- Seq("SecretPage", "FrontPage", "NoSuchPage")) {
        val result = route(app, at(privateHost)(GET, s"/w/$name")).get
        withClue(name) {
          status(result) mustBe FORBIDDEN
          val html = contentAsString(result)
          html must include("errorPageLoginButton")
          html must not include engineFrontPage
          html must not include "private-secret-marker"
        }
      }
    }

    "and the same for whatever is asked of the name" in {
      for (name <- Seq("SecretPage", "NoSuchPage"); action <- Seq("raw", "history", "blame", "diff", "edit")) {
        withClue(s"$name?action=$action") {
          status(route(app, at(privateHost)(GET, s"/w/$name?action=$action")).get) mustBe FORBIDDEN
        }
      }
    }

    "draw the engine's footer under it, not the owner's" in {
      val html = contentAsString(route(app, at(privateHost)(GET, "/w/NoSuchPage")).get)
      html must not include "private-footer-marker"
      html must include(engineFooter)
    }
  }

  "a private wiki, to someone logged in without permission" should {
    "answer every name as denied, as it does someone logged out" in {
      for (name <- Seq("SecretPage", "FrontPage", "NoSuchPage")) {
        withClue(name) {
          status(route(app, stranger(GET, s"/w/$name")).get) mustBe FORBIDDEN
        }
      }
    }
  }

  "a private wiki, to its owner" should {
    "be as it was: the page, the engine's FrontPage, a missing name, and the owner's own footer" in {
      contentAsString(route(app, owner(GET, "/w/SecretPage")).get) must include("private-secret-marker")
      val front = route(app, owner(GET, "/w/FrontPage")).get
      status(front) mustBe OK
      contentAsString(front) must include(engineFrontPage)
      contentAsString(front) must include("private-footer-marker")
      status(route(app, owner(GET, "/w/NoSuchPage")).get) mustBe NOT_FOUND
    }
  }

  "the page API, to a key whose owner may not read the name" should {
    "answer a read the same whether the page is there or not" in {
      for (name <- Seq("SecretPage", "NoSuchPage")) {
        withClue(name) {
          status(route(app, withKey(privateHost, strangerKey)(GET, s"/api/v1/page/$name")).get) mustBe FORBIDDEN
        }
      }
    }

    // A wrong revision used to come back as a conflict carrying the right one, before the
    // permission was asked.
    "and a delete, whatever revision it names" in {
      for (name <- Seq("SecretPage", "NoSuchPage"); revision <- Seq(1, 7)) {
        val request = withKey(privateHost, strangerKey)(DELETE, s"/api/v1/page/$name").withJsonBody(Json.obj("revision" -> revision, "confirm" -> true))
        withClue(s"$name@$revision") {
          status(route(app, request).get) mustBe FORBIDDEN
        }
      }
    }

    // The new name too: «already exists» was the answer for a target the caller may not read.
    "and a rename, whether either name is there" in {
      for ((name, newName) <- Seq(("SecretPage", "SecretPage2"), ("SecretPage", "NoSuchPage"), ("NoSuchPage", "SecretPage"), ("NoSuchPage", "NoSuchPage2"))) {
        val request = withKey(privateHost, strangerKey)(POST, "/api/v1/rename").withJsonBody(Json.obj("name" -> name, "newName" -> newName, "revision" -> 1))
        withClue(s"$name -> $newName") {
          status(route(app, request).get) mustBe FORBIDDEN
        }
      }
    }

    "and still tell the owner which pages are missing" in {
      status(route(app, withKey(privateHost, ownerKey)(GET, "/api/v1/page/NoSuchPage")).get) mustBe NOT_FOUND
      status(route(app, withKey(privateHost, ownerKey)(GET, "/api/v1/page/SecretPage")).get) mustBe OK
    }
  }

  "the hover preview" should {
    "answer a name the reader may not read the same whether the page is there or not" in {
      for (name <- Seq("SecretPage", "NoSuchPage")) {
        withClue(name) {
          status(route(app, at(privateHost)(GET, s"/api/pagePreview/$name")).get) mustBe FORBIDDEN
        }
      }
      status(route(app, owner(GET, "/api/pagePreview/NoSuchPage")).get) mustBe NOT_FOUND
    }
  }

  "the screens' own delete and rename" should {
    "answer someone who may not read the names the same whether the pages are there or not" in {
      for (name <- Seq("SecretPage", "NoSuchPage")) {
        withClue(s"deleteLastRevision $name") {
          status(route(app, stranger(POST, "/actions/deleteLastRevision").withFormUrlEncodedBody("name" -> name)).get) mustBe FORBIDDEN
        }
      }
      for ((name, newName) <- Seq(("SecretPage", "SecretPage2"), ("SecretPage", "NoSuchPage"))) {
        withClue(s"rename $name -> $newName") {
          status(route(app, stranger(POST, "/actions/rename").withFormUrlEncodedBody("name" -> name, "newName" -> newName)).get) mustBe FORBIDDEN
        }
      }
    }
  }

  "a public wiki with a closed page" should {
    "answer the closed names as denied, saved or not, and the open ones as before" in {
      status(route(app, at(mixedHost)(GET, "/w/PrivatePage")).get) mustBe FORBIDDEN
      status(route(app, at(mixedHost)(GET, "/w/ClosedName")).get) mustBe FORBIDDEN
      status(route(app, at(mixedHost)(GET, "/w/PublicPage")).get) mustBe OK
      status(route(app, at(mixedHost)(GET, "/w/NoSuchPage")).get) mustBe NOT_FOUND
      status(route(app, at(mixedHost)(GET, "/w/TitleIndex")).get) mustBe OK
    }

    "not head a page with Backlinks when every page that links to it is closed to the reader" in {
      contentAsString(route(app, at(mixedHost)(GET, "/w/PublicPage")).get) must not include "Backlinks-Generated"
      contentAsString(route(app, reader(GET, "/w/PublicPage")).get) must include("Backlinks-Generated")
    }

    "draw the footer for each reader as that reader may see it, whoever came first" in {
      contentAsString(route(app, reader(GET, "/w/PublicPage")).get) must include("mixed-private-marker")
      contentAsString(route(app, at(mixedHost)(GET, "/w/PublicPage")).get) must not include "mixed-private-marker"
      contentAsString(route(app, reader(GET, "/w/PublicPage")).get) must include("mixed-private-marker")
    }

    "draw the engine's footer as soon as `.footer` is closed to the reader" in {
      contentAsString(route(app, at(mixedHost)(GET, "/w/PublicPage")).get) must include("Permission Denied")
      db.withConnection { implicit connection =>
        SQL("INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (52, '.footer', 'Exact', '', 'All', 0)").execute()
      }
      AhaWikiCacheMemoryPermission.invalidate(52)
      try {
        val html = contentAsString(route(app, at(mixedHost)(GET, "/w/PublicPage")).get)
        html must not include "Permission Denied"
        html must include(engineFooter)
      } finally {
        db.withConnection { implicit connection =>
          SQL("DELETE FROM Permission WHERE site = 52 AND target = '.footer'").execute()
        }
        AhaWikiCacheMemoryPermission.invalidate(52)
      }
    }
  }

  // The cache outlives the process, and the engine's footer says when the server started. Until
  // 2026-12-19 a restarted server gave out, for up to an hour, the footers the one before it had
  // drawn, with that one's start in them.
  "a footer" should {
    "be kept under a key that names the process that drew it" in {
      status(route(app, at(mixedHost)(GET, "/w/PublicPage")).get) mustBe OK
      val started = logics.wikis.macros.MacroUptime.startedAt.toEpochMilli.toString
      val footers = cache.keys.filter(_.startsWith("Footer$:"))
      footers must not be empty
      // One of the key's parts: the cache keeps a second entry beside each, with a word after it.
      footers.filterNot(_.split(":").contains(started)) mustBe empty
    }
  }

  "a footer saved a moment ago" should {
    "be drawn at once, for a reader whose footer was already kept" in {
      contentAsString(route(app, owner(GET, "/w/SecretPage")).get) must include("private-footer-marker")
      val save = withKey(privateHost, ownerKey)(POST, "/api/v1/page/.footer")
        .withJsonBody(Json.obj("revision" -> 1, "text" -> "renewed-footer-marker", "comment" -> "footer"))
      status(route(app, save).get) mustBe OK
      val html = contentAsString(route(app, owner(GET, "/w/SecretPage")).get)
      html must include("renewed-footer-marker")
      html must not include "private-footer-marker"
      contentAsString(route(app, at(privateHost)(GET, "/w/SecretPage")).get) must not include "renewed-footer-marker"
    }
  }

  // A rename that rewrites links (LinkRename, since 2026-12-30) finds the pages that link to a page, and
  // one of them may be a page the renamer may not read. It keeps its link, and so the redirect stays;
  // its name is in neither the form nor the answer, as it is in no list of backlinks.
  "a rename asked to rewrite the links" should {
    import play.api.test.CSRFTokenHelper._

    "count a page the renamer may not read, and name it nowhere" in {
      db.withConnection { implicit connection =>
        Seq(
          // `stranger` may do anything on the public site, but for the closed page, whose rows outrank this one.
          "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (52, '', 'All', 'stranger@example.com', 'Exact', 255)",
          "INSERT INTO Page (site, name, revision, dateTime, `user`, remoteAddress, comment, content) VALUES (52, 'LinkedPublic', 1, NOW(), 61, '127.0.0.1', '', 'mixed-linked-marker')",
          "INSERT INTO PageMeta (site, name, revision) VALUES (52, 'LinkedPublic', 1)",
          "INSERT INTO CalculatedLink (site, src, dst, alias) VALUES (52, 'PrivatePage', 'LinkedPublic', '')",
        ).foreach(sql => SQL(sql).execute())
      }
      AhaWikiCacheMemoryPermission.clear()
      TestApplication.resetMemoryCaches()
      try {
        status(route(app, as(mixedHost, 62, "stranger")(GET, "/w/PrivatePage")).get) mustBe FORBIDDEN

        val form = route(app, as(mixedHost, 62, "stranger")(GET, "/w/LinkedPublic?action=rename").withCSRFToken).get
        status(form) mustBe OK
        val html = contentAsString(form)
        html must include("1 page you may not read: their links stay")
        html must include("Some links stay as they are")
        // Of the form: the footer under it includes the closed page, and says it may not.
        org.jsoup.Jsoup.parse(html).select("form").outerHtml must not include "PrivatePage"

        val renamed = route(app, withKey(mixedHost, strangerKey)(POST, "/api/v1/rename").withJsonBody(Json.obj(
          "name" -> "LinkedPublic", "newName" -> "LinkedMoved", "revision" -> 1, "rewriteLinks" -> true,
        ))).get
        status(renamed) mustBe OK
        val json = contentAsJson(renamed)
        (json \ "redirect").as[Boolean] mustBe true
        (json \ "left").as[Seq[String]] mustBe Seq.empty
        (json \ "leftUnnamed").as[Int] mustBe 1
        contentAsString(renamed) must not include "PrivatePage"
      } finally {
        db.withConnection { implicit connection =>
          // The two pages stay: the calculation the rename queued may be writing their rows, and nothing runs after this.
          Seq(
            "DELETE FROM Permission WHERE site = 52 AND actor = 'stranger@example.com'",
            "DELETE FROM CalculatedLink WHERE site = 52 AND dst = 'LinkedPublic'",
          ).foreach(sql => SQL(sql).execute())
        }
        AhaWikiCacheMemoryPermission.clear()
        TestApplication.resetMemoryCaches()
      }
    }
  }
}
