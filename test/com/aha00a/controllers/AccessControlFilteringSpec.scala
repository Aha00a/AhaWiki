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
import play.api.inject.bind
import play.api.inject.guice.GuiceApplicationBuilder
import play.api.libs.json.Json
import play.api.test.FakeRequest
import play.api.test.Helpers._

/** The three surfaces that must apply read permissions, exercised through the router: the
  * page list (`/api/pageNames`), search (`/search`), and `[[Include(...)]]`. Each one calls
  * `WikiPermission.isReadable` itself, so each one can forget to — a page that never renders
  * on its own URL still leaks through a list, a search summary, or an include if any of the
  * three skips the check. AccessControl's row semantics are covered by `PermissionLogicUnit`;
  * this spec covers the surfaces that consume them.
  *
  * The site lives on its own seq and host (`acl.test`): `AhaWikiCacheMemoryPermission` is a
  * JVM-wide singleton keyed by site seq, so sharing seq 1 with the other specs would hand
  * this spec whichever permission rows got cached first.
  */
class AccessControlFilteringSpec extends PlaySpec with GuiceOneAppPerSuite with BeforeAndAfterAll {

  private val dbName = TestApplication.randomDbName("acl_filtering")
  private val host = "acl.test"

  override def fakeApplication(): Application = {
    GuiceApplicationBuilder()
      .configure(TestApplication.baseConfiguration(dbName))
      .overrides(bind[SyncCacheApi].toInstance(new TestApplication.TestSyncCacheApi))
      .build()
  }

  override def beforeAll(): Unit = {
    super.beforeAll()
    // Through the app's own pool, the way ApiV1Spec does it — the include path below reads
    // pages with `Page.selectLastRevision`, whose camelCase column labels only survive when
    // the same connection settings created the schema.
    app.injector.instanceOf[play.api.db.Database].withConnection { implicit connection =>
      TestSchema.createAll()
    Seq(
      "INSERT INTO Site (seq, name, abbr, mainDomain) VALUES (7, 'AclWiki', 'AclWiki', 'acl.test')",
      "INSERT INTO SiteDomain (site, domain) VALUES (7, 'acl.test')",
      "INSERT INTO `User` (seq, nickname) VALUES (21, 'reader')",
      "INSERT INTO UserEmail (`user`, email, isPrimary) VALUES (21, 'reader@example.com', TRUE)",
      // remoteAddress must be set: the schema allows NULL but `rowParserPage` reads it with
      // a non-optional str(), and anorm reports a NULL under a strict parser as
      // "'remoteAddress' not found" — a message that sends you hunting for a column that is
      // right there in its own "available columns" list. Cost this spec an evening's detour.
      // Production is safe from the same trap — measured 2026-08-29: 0 of 22,719 Page rows
      // carry a NULL there, because the application always writes the requester's address.
      "INSERT INTO Page (site, name, revision, dateTime, `user`, remoteAddress, comment, content) " +
        "VALUES (7, 'PublicPage', 1, NOW(), 21, '127.0.0.1', '', 'acl-public-marker searchtoken')",
      "INSERT INTO Page (site, name, revision, dateTime, `user`, remoteAddress, comment, content) " +
        "VALUES (7, 'PrivatePage', 1, NOW(), 21, '127.0.0.1', '', 'acl-private-marker searchtoken')",
      // The page list serves PageMeta, not Page — a page without its meta row is not listed.
      "INSERT INTO PageMeta (site, name, revision) VALUES (7, 'PublicPage', 1)",
      "INSERT INTO PageMeta (site, name, revision) VALUES (7, 'PrivatePage', 1)",
      // Everyone reads by default; PrivatePage is blocked for everyone except one exact
      // actor — the Exact+Exact row outranks the Exact+All block by specificity.
      "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (7, '', 'All', '', 'All', 1)",
      "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (7, 'PrivatePage', 'Exact', '', 'All', 0)",
      "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (7, 'PrivatePage', 'Exact', 'reader@example.com', 'Exact', 1)",
      // What a save's calculation leaves behind, written here by hand: links out of, into and
      // past the private page, and a #!Schema Person row for each page. The third link's target
      // is a name no page has -- a link to a page not written yet is nobody's secret.
      "INSERT INTO CalculatedLink (site, src, dst, alias) VALUES (7, 'PublicPage', 'PrivatePage', 'acl-alias-to-private')",
      "INSERT INTO CalculatedLink (site, src, dst, alias) VALUES (7, 'PrivatePage', 'PublicPage', 'acl-alias-from-private')",
      "INSERT INTO CalculatedLink (site, src, dst, alias) VALUES (7, 'PublicPage', 'NoSuchPage', 'acl-alias-public')",
      "INSERT INTO CalculatedSchemaOrg (site, page, cls, prop, value) VALUES (7, 'PublicPage', 'Person', 'birthPlace', 'Seoul')",
      "INSERT INTO CalculatedSchemaOrg (site, page, cls, prop, value) VALUES (7, 'PrivatePage', 'Person', 'birthPlace', 'Busan')",
    ).foreach(sql => SQL(sql).execute())
    }
    TestApplication.resetMemoryCaches()
  }

  // This suite's requests refill the singletons from its own database; empty them again so
  // a later suite that forgot to defend itself does not read acl.test's sites as the world.
  override def afterAll(): Unit = {
    TestApplication.resetMemoryCaches()
    super.afterAll()
  }

  private def anonymous(method: String, url: String) =
    FakeRequest(method, url).withHeaders(HOST -> host)

  private def asReader(method: String, url: String) =
    anonymous(method, url).withSession(
      SessionLogic.sessionKeySeq -> "21",
      SessionLogic.sessionKeyNickname -> "reader",
    )

  "the page revision endpoint" should {
    // It skipped the read check until 2026-09-12, so its number told anyone that PrivatePage
    // exists and how many times it has been saved.
    "answer a page the caller cannot read as a missing one" in {
      (contentAsJson(route(app, anonymous(GET, "/api/pageRevision/PrivatePage")).get) \ "revision").as[Long] mustBe 0
      (contentAsJson(route(app, anonymous(GET, "/api/pageRevision/PublicPage")).get) \ "revision").as[Long] mustBe 1
    }

    "give the revision to the actor the Exact row admits" in {
      (contentAsJson(route(app, asReader(GET, "/api/pageRevision/PrivatePage")).get) \ "revision").as[Long] mustBe 1
    }
  }

  "the page list" should {
    "leave an unreadable page out for anonymous" in {
      val result = route(app, anonymous(GET, "/api/pageNames")).get
      status(result) mustBe OK
      val names = contentAsJson(result).as[Seq[String]]
      names must contain("PublicPage")
      names must not contain "PrivatePage"
    }

    "include it for the one actor its Exact row admits" in {
      val result = route(app, asReader(GET, "/api/pageNames")).get
      status(result) mustBe OK
      contentAsJson(result).as[Seq[String]] must contain allOf ("PublicPage", "PrivatePage")
    }
  }

  "the page map endpoint" should {
    // It answered ten random links of the site to anyone until 2026-11-21: the names of pages
    // the caller may not read, what they link to, and the words the link was written with --
    // which are words out of the private page's text. `[[PageMap]]` and /api/links, which
    // read the same table, always filtered.
    "leave out every link that touches a page the caller cannot read" in {
      val result = route(app, anonymous(GET, "/api/pageMap")).get
      status(result) mustBe OK
      val body = contentAsString(result)
      // Three rows in all, so the ten it draws at random are every row it is allowed to give.
      body must include("acl-alias-public")
      body must not include "PrivatePage"
      body must not include "acl-alias-to-private"
      body must not include "acl-alias-from-private"
    }

    "give those links to the actor the Exact row admits" in {
      val body = contentAsString(route(app, asReader(GET, "/api/pageMap")).get)
      body must include("acl-alias-to-private")
      body must include("acl-alias-from-private")
      body must include("acl-alias-public")
    }
  }

  "the adjacent links endpoint" should {
    // Its cache is one per app and keyed by site and page, not by reader. Until 2026-11-21 it held
    // the first reader's filtered list: asked anonymously first, it then hid the private
    // neighbour from the reader who may see it, for up to ten minutes.
    "give each reader the links that reader may see, whoever asked first" in {
      def links(request: FakeRequest[play.api.mvc.AnyContentAsEmpty.type]): String = {
        val result = route(app, request).get
        status(result) mustBe OK
        contentAsString(result)
      }
      links(anonymous(GET, "/api/links/PublicPage")) must not include "PrivatePage"
      links(asReader(GET, "/api/links/PublicPage")) must include("PrivatePage")
      links(anonymous(GET, "/api/links/PublicPage")) must not include "PrivatePage"
    }
  }

  "the statistics endpoint" should {
    // The pages-created-per-day series counted every page of the site, while the totals beside
    // it counted only the pages the caller may read.
    "count only the pages the caller can read among those created on a day" in {
      def createdCounts(request: FakeRequest[play.api.mvc.AnyContentAsEmpty.type]): Seq[Long] = {
        val result = route(app, request).get
        status(result) mustBe OK
        (contentAsJson(result) \ "arrayArrayYmdCountOfFirstRevision").as[Seq[(String, Long)]].map(_._2)
      }
      createdCounts(anonymous(GET, "/api/statistics")).sum mustBe 1
      createdCounts(asReader(GET, "/api/statistics")).sum mustBe 2
    }
  }

  "#!Query" should {
    def renderedOf(classes: String)(request: FakeRequest[play.api.mvc.AnyContentAsEmpty.type], lines: String*): String = {
      val header = if (classes.isEmpty) "#!Query" else s"#!Query $classes"
      val result = route(app, request.withJsonBody(Json.obj("comment" -> (s"[[[$header\n" + lines.mkString("\n") + "\n]]]")))).get
      status(result) mustBe OK
      (contentAsJson(result) \ "html").as[String]
    }
    def rendered(request: FakeRequest[play.api.mvc.AnyContentAsEmpty.type], lines: String*): String = renderedOf("Person")(request, lines: _*)

    // The page was left out of the rows from the start, but until 2026-11-21 it was still
    // counted: the line under the table read «2 page(s) (showing 1)».
    "neither list nor count a page the reader cannot see" in {
      val html = rendered(anonymous(POST, "/api/renderAhaMark/SomePage"), "show\tbirthPlace")
      html must include("PublicPage")
      html must include("Seoul")
      html must not include "PrivatePage"
      html must not include "Busan"
      html must include("""<div class="queryCount">1 page(s)</div>""")
    }

    // Sorted by birthPlace the unreadable page comes first. It used to take the one place the
    // limit leaves, and the reader was told nothing matched.
    "give the limit's places to the pages the reader can see" in {
      val html = rendered(anonymous(POST, "/api/renderAhaMark/SomePage"), "show\tbirthPlace", "sort\tbirthPlace", "limit\t1")
      html must include("PublicPage")
      html must include("""<div class="queryCount">1 page(s)</div>""")
    }

    // What the count made possible: `!~` also holds for a page whose value does not hold the
    // text, so two queries whose counts differed answered one yes-or-no question about a page
    // the asker may not read -- and a query can be posted to this endpoint by anyone.
    "answer the same whatever the values of an unreadable page are" in {
      val holdsForThePrivatePage = rendered(anonymous(POST, "/api/renderAhaMark/SomePage"), "where\tbirthPlace\t!~\tnowhere")
      val doesNotHoldForIt = rendered(anonymous(POST, "/api/renderAhaMark/SomePage"), "where\tbirthPlace\t!~\tBusan")
      holdsForThePrivatePage must include("""<div class="queryCount">1 page(s)</div>""")
      doesNotHoldForIt must include("""<div class="queryCount">1 page(s)</div>""")
    }

    "list and count both pages for the actor the Exact row admits" in {
      val html = rendered(asReader(POST, "/api/renderAhaMark/SomePage"), "show\tbirthPlace")
      html must include("PublicPage")
      html must include("PrivatePage")
      html must include("""<div class="queryCount">2 page(s)</div>""")
    }

    // What a page is (`class`, since 2026-12-25) is not one of its properties: it is read apart
    // from them, with the pages of the query's classes, and filtered there.
    "say what a page is, and of no page the reader cannot see" in {
      val html = rendered(anonymous(POST, "/api/renderAhaMark/SomePage"), "show\tclass")
      html must include("PublicPage")
      html must include("""href="/w/schema:Person"""")
      html must not include "PrivatePage"
      html must include("""<div class="queryCount">1 page(s)</div>""")
    }

    // A query that names no class reads every page's classes when it asks for them, which is
    // another read to filter: without it the unreadable page was found by what it is.
    "not find an unreadable page by what it is, in a query that names no class" in {
      val html = renderedOf("")(anonymous(POST, "/api/renderAhaMark/SomePage"), "where\tclass\t=\tPerson")
      html must include("PublicPage")
      html must not include "PrivatePage"
      html must include("""<div class="queryCount">1 page(s)</div>""")
      renderedOf("")(asReader(POST, "/api/renderAhaMark/SomePage"), "where\tclass\t=\tPerson") must include("""<div class="queryCount">2 page(s)</div>""")
    }

    // Since 2026-12-26 a class stands for those under it, and both are Persons, which are Things.
    "not find an unreadable page by a class over the one it is, either" in {
      val html = renderedOf("Thing")(anonymous(POST, "/api/renderAhaMark/SomePage"), "show\tclass\tbirthPlace")
      html must include("PublicPage")
      html must include("schema:Person")
      html must not include "PrivatePage"
      html must not include "Busan"
      html must include("""<div class="queryCount">1 page(s)</div>""")
      renderedOf("Thing")(asReader(POST, "/api/renderAhaMark/SomePage"), "show\tbirthPlace") must include("""<div class="queryCount">2 page(s)</div>""")
      // What a page is stays the class it says: neither says Thing itself.
      renderedOf("Thing")(asReader(POST, "/api/renderAhaMark/SomePage"), "where\tclass\t=\tThing") must include("No pages match")
      renderedOf("Place")(asReader(POST, "/api/renderAhaMark/SomePage")) must include("No pages match")
    }
  }

  // Search is the third surface and is NOT covered here: `Page.pageSearch` forces
  // `COLLATE utf8mb4_general_ci` onto its LIKEs — load-bearing, because the tables are
  // `utf8mb4_bin` and search must not be case-sensitive — and H2 rejects that clause even
  // in MySQL mode. Its permission filter is the same `WikiPermission.isReadable` call the
  // two surfaces below exercise, one line above the summary building (Search.scala).
  // Removing the COLLATE to make this testable would silently make production search
  // case-sensitive; a spec is not worth that trade.

  "[[Include(...)]]" should {
    "render Permission Denied instead of the unreadable page's content" in {
      val result = route(app, anonymous(POST, "/api/renderAhaMark/SomePage")
        .withJsonBody(Json.obj("comment" -> "[[Include(PrivatePage)]]"))).get
      status(result) mustBe OK
      val html = (contentAsJson(result) \ "html").as[String]
      html must include("Permission Denied")
      html must not include "acl-private-marker"
    }

    "render a readable page's content, so the denial above is the permission and not a bug" in {
      val result = route(app, anonymous(POST, "/api/renderAhaMark/SomePage")
        .withJsonBody(Json.obj("comment" -> "[[Include(PublicPage)]]"))).get
      status(result) mustBe OK
      (contentAsJson(result) \ "html").as[String] must include("acl-public-marker")
    }

    "render the private page for the admitted actor" in {
      val result = route(app, asReader(POST, "/api/renderAhaMark/SomePage")
        .withJsonBody(Json.obj("comment" -> "[[Include(PrivatePage)]]"))).get
      status(result) mustBe OK
      (contentAsJson(result) \ "html").as[String] must include("acl-private-marker")
    }
  }
}
