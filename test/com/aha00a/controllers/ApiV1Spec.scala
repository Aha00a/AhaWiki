package com.aha00a.controllers

import anorm.SQL
import com.aha00a.tests.DeadlockVictim
import com.aha00a.tests.TestApplication
import com.aha00a.tests.TestSchema
import anorm.SqlStringInterpolation
import logics.AhaWikiCacheMemoryPermission
import logics.PageCursorHub
import logics.SessionLogic
import models.WikiActors
import models.tables.Page
import models.tables.Site
import models.tables.UserApiKey
import org.apache.pekko.actor.ActorSystem
import org.apache.pekko.stream.Materializer
import org.apache.pekko.stream.OverflowStrategy
import org.apache.pekko.stream.scaladsl.Keep
import org.apache.pekko.stream.scaladsl.Sink
import org.apache.pekko.stream.scaladsl.Source
import org.scalatest.BeforeAndAfterAll
import org.scalatestplus.play.PlaySpec
import org.scalatestplus.play.guice.GuiceOneAppPerSuite
import play.api.Application
import play.api.cache.SyncCacheApi
import play.api.db.Database
import play.api.inject.bind
import play.api.inject.guice.GuiceApplicationBuilder
import play.api.libs.json.Json
import play.api.test.FakeRequest
import play.api.test.Helpers._

import java.time.LocalDateTime
import scala.concurrent.Await
import scala.concurrent.duration._

class ApiV1Spec extends PlaySpec with GuiceOneAppPerSuite with BeforeAndAfterAll {

  private val dbName = TestApplication.randomDbName("bot_api")
  private val actorSystem = ActorSystem(s"$dbName-actors")


  override def fakeApplication(): Application = {
    GuiceApplicationBuilder()
      .configure(TestApplication.baseConfiguration(dbName))
      .overrides(
        bind[SyncCacheApi].toInstance(new TestApplication.TestSyncCacheApi),
        bind[WikiActors].toInstance(WikiActors(actorSystem.deadLetters, actorSystem.deadLetters)),
      )
      .build()
  }

  private def db: Database = app.injector.instanceOf[Database]

  private implicit val site: Site = Site(1, "TestWiki", "TestWiki", "localhost")

  private def setupSchema(): Unit = {
    db.withConnection { implicit connection =>
      TestSchema.createAll()
      Seq(
        "INSERT INTO Site (seq, name, abbr, mainDomain) VALUES (1, 'TestWiki', 'TestWiki', 'localhost')",
        "INSERT INTO SiteDomain (site, domain) VALUES (1, 'localhost')",
        "INSERT INTO User (seq, nickname) VALUES (1, 'alice')",
        "INSERT INTO UserEmail (`user`, email, isPrimary) VALUES (1, 'alice@example.com', TRUE)",
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (1, '', 'All', '', 'Login', 255)",
      ).foreach(sql => SQL(sql).execute())
    }
  }

  private def createApiKey(): UserApiKey.Created =
    db.withConnection { implicit connection =>
      UserApiKey.insert(1, "test key")
    }

  private def replaceLoginPermission(action: Int): Unit = {
    db.withConnection { implicit connection =>
      SQL"DELETE FROM Permission WHERE site = 1".executeUpdate()
      SQL"""
        INSERT INTO Permission (site, target, targetType, actor, actorType, action)
        VALUES (1, '', 'All', '', 'Login', $action)
      """.executeUpdate()
    }
    AhaWikiCacheMemoryPermission.clear()
  }

  // A rule of who may read and change pages: for one page by its name (`Exact`, what the edit screen's
  // «who may read» writes) or for a shape of name. `withRules` puts the site's one rule back after.
  private def insertRule(target: String, targetType: String, actor: String, actorType: String, action: Int): Unit = {
    db.withConnection { implicit connection =>
      SQL"INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (1, $target, $targetType, $actor, $actorType, $action)".executeUpdate()
    }
    AhaWikiCacheMemoryPermission.clear()
  }

  private def insertOwnRules(name: String): Unit = {
    insertRule(name, "Exact", "", "All", 0)
    insertRule(name, "Exact", "alice@example.com", "Exact", 255)
  }

  private def rulesOf(target: String): Seq[String] = db.withConnection { implicit connection =>
    import anorm.SqlParser.str
    SQL"SELECT CONCAT(targetType, ' ', actorType, ' ', actor, ' ', action) AS rule FROM Permission WHERE site = 1 AND target = $target ORDER BY actorType, actor".as(str("rule").*)
  }

  private def withRules[A](block: => A): A = try block finally replaceLoginPermission(255)

  /** An uploaded file of the page, as its row: S3 is not configured here, so there is no file. */
  private def insertAttachment(pageName: String, objectKey: String): Unit = db.withConnection { implicit connection =>
    val originalFilename = objectKey.split('/')(3)
    SQL"""
      INSERT INTO Attachment
        (site, pageName, originalFilename, storedFilename, bucket, objectKey, contentType, fileSize, status)
      VALUES
        (1, $pageName, $originalFilename, $originalFilename, 'test-bucket', $objectKey, 'image/png', 10, 'Uploaded')
    """.executeUpdate()
  }

  private def attachmentsOf(pageName: String): Seq[String] = db.withConnection { implicit connection =>
    import anorm.SqlParser.str
    SQL"SELECT CONCAT(objectKey, ' ', status) AS attachment FROM Attachment WHERE site = 1 AND pageName = $pageName ORDER BY objectKey".as(str("attachment").*)
  }

  private def insertPage(
    name: String,
    revision: Long,
    content: String,
    viaApi: Boolean = false,
    isMinorEdit: Boolean = false,
    dateTime: LocalDateTime = LocalDateTime.now(),
  ): Unit =
    db.withConnection { implicit connection =>
      Page.insert(Page(name, revision, dateTime, None, Some(1), "127.0.0.1", "", isMinorEdit, content, viaApi))
    }

  private def apiV1Request(method: String, url: String, key: String) =
    FakeRequest(method, url).withHeaders(HOST -> "localhost", AUTHORIZATION -> s"Bearer $key")

  private def loginRequest(method: String, url: String) =
    FakeRequest(method, url)
      .withHeaders(HOST -> "localhost")
      .withSession(
        SessionLogic.sessionKeySeq -> "1",
        SessionLogic.sessionKeyNickname -> "alice",
      )

  override def beforeAll(): Unit = {
    super.beforeAll()
    setupSchema()
    TestApplication.resetMemoryCaches()
  }

  override def afterAll(): Unit = {
    actorSystem.terminate()
    super.afterAll()
  }

  "UserApiKey" should {
    "store only a SHA-256 hash and stop authenticating after revoke" in {
      val created = createApiKey()

      created.rawKey must startWith("ahawiki_")
      created.row.keyHash mustBe UserApiKey.hash(created.rawKey)
      created.row.keyHash must not include created.rawKey

      val authenticated = route(app, apiV1Request(GET, "/api/v1/page/Missing", created.rawKey)).get
      status(authenticated) mustBe NOT_FOUND

      db.withConnection { implicit connection =>
        UserApiKey.revoke(created.row.seq)
      }

      val revoked = route(app, apiV1Request(GET, "/api/v1/page/Missing", created.rawKey)).get
      status(revoked) mustBe UNAUTHORIZED

      val missing = route(app, apiV1Request(GET, "/api/v1/page/Missing", "ahawiki_missing")).get
      status(missing) mustBe UNAUTHORIZED
    }
  }

  "GET /api/v1/page/:name" should {
    "return page content for a valid API key user" in {
      val created = createApiKey()
      insertPage("ApiRead", 1, "= ApiRead\ncontent")

      val result = route(app, apiV1Request(GET, "/api/v1/page/ApiRead", created.rawKey)).get

      status(result) mustBe OK
      (contentAsJson(result) \ "name").as[String] mustBe "ApiRead"
      (contentAsJson(result) \ "revision").as[Long] mustBe 1
      (contentAsJson(result) \ "content").as[String] must include("content")
      (contentAsJson(result) \ "viaApi").as[Boolean] mustBe false
    }

    "return 403 when the API key user does not have read permission" in {
      val created = createApiKey()
      insertPage("ApiReadForbidden", 1, "= ApiReadForbidden\ncontent")

      try {
        replaceLoginPermission(0)

        val result = route(app, apiV1Request(GET, "/api/v1/page/ApiReadForbidden", created.rawKey)).get

        status(result) mustBe FORBIDDEN
      } finally {
        replaceLoginPermission(255)
      }
    }

    // Since 2027-01-02. Until then only the browser showed an old revision, and a key does not open it.
    "read an old revision when one is asked for, and say which is the latest" in {
      val created = createApiKey()
      insertPage("ApiReadOld", 1, "= ApiReadOld\nfirst")
      insertPage("ApiReadOld", 2, "= ApiReadOld\nsecond", isMinorEdit = true)
      insertPage("ApiReadOld", 3, "= ApiReadOld\nthird")
      def read(query: String) = route(app, apiV1Request(GET, "/api/v1/page/ApiReadOld" + query, created.rawKey)).get

      val old = read("?revision=2")
      status(old) mustBe OK
      (contentAsJson(old) \ "revision").as[Long] mustBe 2
      (contentAsJson(old) \ "content").as[String] mustBe "= ApiReadOld\nsecond"
      (contentAsJson(old) \ "isMinorEdit").as[Boolean] mustBe true
      (contentAsJson(old) \ "latestRevision").as[Long] mustBe 3
      (contentAsJson(old) \ "contentHash").as[String] must startWith("sha256:")

      // The latest by its number is the latest, and says so the same way.
      val byNumber = read("?revision=3")
      (contentAsJson(byNumber) \ "content").as[String] mustBe "= ApiReadOld\nthird"
      (contentAsJson(byNumber) \ "latestRevision").as[Long] mustBe 3

      // With none asked for, the answer is what it always was.
      val plain = read("")
      (contentAsJson(plain) \ "revision").as[Long] mustBe 3
      (contentAsJson(plain) \ "latestRevision").toOption mustBe None
      (contentAsJson(read("?revision=0")) \ "latestRevision").toOption mustBe None
    }

    "answer 404 for a revision the page has not got, with the latest, and 400 for what is no number of one" in {
      val created = createApiKey()
      insertPage("ApiReadGone", 1, "= ApiReadGone")
      def read(query: String) = route(app, apiV1Request(GET, "/api/v1/page/ApiReadGone" + query, created.rawKey)).get

      val missing = read("?revision=7")
      status(missing) mustBe NOT_FOUND
      (contentAsJson(missing) \ "error").as[String] mustBe "Revision not found. The latest is 1."
      status(read("?revision=-1")) mustBe BAD_REQUEST
      status(read("?revision=two")) mustBe BAD_REQUEST
      // A page that is not there is that, whichever revision is asked for.
      status(route(app, apiV1Request(GET, "/api/v1/page/ApiReadNoSuchPage?revision=1", created.rawKey)).get) mustBe NOT_FOUND
    }

    "refuse an old revision of a page the key's owner may not read, as it refuses the latest" in {
      val created = createApiKey()
      insertPage("ApiReadOldForbidden", 1, "= ApiReadOldForbidden\nfirst")
      insertPage("ApiReadOldForbidden", 2, "= ApiReadOldForbidden\nsecond")

      try {
        replaceLoginPermission(0)
        status(route(app, apiV1Request(GET, "/api/v1/page/ApiReadOldForbidden?revision=1", created.rawKey)).get) mustBe FORBIDDEN
        // Nor does it say whether there is such a revision.
        status(route(app, apiV1Request(GET, "/api/v1/page/ApiReadOldForbidden?revision=9", created.rawKey)).get) mustBe FORBIDDEN
      } finally {
        replaceLoginPermission(255)
      }
    }
  }

  // Since 2027-01-02: a page's revisions under an address of their own. `/api/v1/changes?name=` listed
  // them before, and still does.
  "GET /api/v1/revisions/:name" should {
    def revisionsOf(query: String, key: String) = route(app, apiV1Request(GET, "/api/v1/revisions/" + query, key)).get

    "list a page's revisions, newest first, with when, by whom and why, and say which is the latest" in {
      val created = createApiKey()
      insertPage("ApiRevisions", 1, "= ApiRevisions\nfirst")
      insertPage("ApiRevisions", 2, "= ApiRevisions\nsecond", isMinorEdit = true)
      insertPage("ApiRevisions", 3, "= ApiRevisions\nthird", viaApi = true)

      val result = revisionsOf("ApiRevisions", created.rawKey)
      status(result) mustBe OK
      val json = contentAsJson(result)
      (json \ "name").as[String] mustBe "ApiRevisions"
      (json \ "latestRevision").as[Long] mustBe 3
      val rows = (json \ "revisions").as[Seq[play.api.libs.json.JsObject]]
      rows.map(row => ((row \ "revision").as[Long], (row \ "isMinorEdit").as[Boolean], (row \ "viaApi").as[Boolean])) mustBe
        Seq((3, false, true), (2, true, false), (1, false, false))
      // Every row says when and why, and none the text or the address it was saved from.
      rows.foreach { row =>
        row.keys mustBe Set("revision", "dateTime", "nickname", "comment", "isMinorEdit", "viaApi", "userApiKeyName")
      }
    }

    "give the ones before a number, and no more than it is asked for" in {
      val created = createApiKey()
      for (n <- 1 to 5) insertPage("ApiRevisionsMany", n, s"revision $n")
      def numbers(query: String) = (contentAsJson(revisionsOf("ApiRevisionsMany" + query, created.rawKey)) \ "revisions" \\ "revision").map(_.as[Long])

      numbers("?limit=2") mustBe Seq(5, 4)
      numbers("?beforeRevision=4&limit=2") mustBe Seq(3, 2)
      numbers("?beforeRevision=1") mustBe Seq.empty
      // The latest is said whichever part was asked for.
      (contentAsJson(revisionsOf("ApiRevisionsMany?beforeRevision=2", created.rawKey)) \ "latestRevision").as[Long] mustBe 5
      status(revisionsOf("ApiRevisionsMany?beforeRevision=-1", created.rawKey)) mustBe BAD_REQUEST
    }

    "answer 404 for a name that is no page, and 403 for one the key's owner may not read, page or none" in {
      val created = createApiKey()
      insertPage("ApiRevisionsForbidden", 1, "= ApiRevisionsForbidden")
      status(revisionsOf("ApiRevisionsNoSuchPage", created.rawKey)) mustBe NOT_FOUND

      try {
        replaceLoginPermission(0)
        status(revisionsOf("ApiRevisionsForbidden", created.rawKey)) mustBe FORBIDDEN
        status(revisionsOf("ApiRevisionsNoSuchPage", created.rawKey)) mustBe FORBIDDEN
      } finally {
        replaceLoginPermission(255)
      }
    }
  }

  "GET /api/v1/backlinks/:name" should {
    def link(src: String, dst: String, alias: String = ""): Unit = db.withConnection { implicit connection =>
      SQL"INSERT INTO CalculatedLink (site, src, dst, alias) VALUES (1, $src, $dst, $alias)".executeUpdate()
    }

    "list the readable pages that link to it, once each, even when it does not exist" in {
      val created = createApiKey()
      link("BlSourceB", "BlGone")
      link("BlSourceA", "BlGone")
      link("BlSourceA", "BlGone", "twice, under another label")
      link("BlGone", "BlGone")
      link("BlSecretC", "BlGone")
      link("BlSourceA", "BlOther")

      db.withConnection { implicit connection =>
        SQL"""
          INSERT INTO Permission (site, target, targetType, actor, actorType, action)
          VALUES (1, 'BlSecret.*', 'RegularExpression', '', 'Login', 0)
        """.executeUpdate()
      }
      AhaWikiCacheMemoryPermission.clear()
      try {
        val result = route(app, apiV1Request(GET, "/api/v1/backlinks/BlGone", created.rawKey)).get

        status(result) mustBe OK
        (contentAsJson(result) \ "name").as[String] mustBe "BlGone"
        (contentAsJson(result) \ "backlinks" \\ "name").map(_.as[String]) mustBe Seq("BlSourceA", "BlSourceB")
      } finally {
        replaceLoginPermission(255)
      }
    }

    "return 403 when the page itself is not readable" in {
      val created = createApiKey()
      try {
        replaceLoginPermission(0)
        val result = route(app, apiV1Request(GET, "/api/v1/backlinks/BlGone", created.rawKey)).get
        status(result) mustBe FORBIDDEN
      } finally {
        replaceLoginPermission(255)
      }
    }
  }

  "GET /api/v1/query" should {
    def fact(page: String, prop: String, value: String): Unit = db.withConnection { implicit connection =>
      SQL"INSERT INTO CalculatedSchemaOrg (site, page, cls, prop, value) VALUES (1, $page, 'QMovie', $prop, $value)".executeUpdate()
    }
    def query(text: String, key: String) =
      route(app, apiV1Request(GET, "/api/v1/query?q=" + java.net.URLEncoder.encode(text, "UTF-8"), key)).get

    "answer a #!Query's text with the readable pages it lists and the values it names, the #!Query left out or not" in {
      val created = createApiKey()
      // The facts come from saved pages, and a name that is no page counts as one anyone may see
      // (ContextSite.pageCanSee), so each page is saved too, with the PageMeta row the list of
      // pages is read from -- which a save's calculation writes, and this writes by hand.
      Seq("QFilmA" -> ("KR", "8.5"), "QFilmB" -> ("KR", "7.0"), "QFilmC" -> ("JP", "9.0"), "QSecretD" -> ("KR", "9.5")).foreach {
        case (page, (country, rating)) =>
          insertPage(page, 1, s"[[[#!Schema QMovie\ncountryOfOrigin\t$country\nratingValue\t$rating\n]]]")
          db.withConnection { implicit connection => models.tables.PageMeta.upsert(page, 1, None, None, 0) }
          fact(page, "countryOfOrigin", country); fact(page, "ratingValue", rating)
      }
      app.injector.instanceOf[SyncCacheApi].asInstanceOf[TestApplication.TestSyncCacheApi].clear()
      db.withConnection { implicit connection =>
        SQL"""
          INSERT INTO Permission (site, target, targetType, actor, actorType, action)
          VALUES (1, 'QSecret.*', 'RegularExpression', '', 'Login', 0)
        """.executeUpdate()
      }
      AhaWikiCacheMemoryPermission.clear()
      try {
        for (text <- Seq("QMovie\nwhere\tcountryOfOrigin\t=\tKR\nshow\tratingValue\nsort\tratingValue\tdesc",
                         "#!Query QMovie\nwhere\tcountryOfOrigin\t=\tKR\nshow\tratingValue\nsort\tratingValue\tdesc")) {
          val result = query(text, created.rawKey)
          status(result) mustBe OK
          (contentAsJson(result) \ "total").as[Int] mustBe 2
          (contentAsJson(result) \ "show").as[Seq[String]] mustBe Seq("ratingValue")
          (contentAsJson(result) \ "pages" \\ "name").map(_.as[String]) mustBe Seq("QFilmA", "QFilmB")
          ((contentAsJson(result) \ "pages")(0) \ "values" \ "ratingValue").as[Seq[String]] mustBe Seq("8.5")
        }
        // What each page is comes as one more value when the query asks for it (`class`).
        val kinds = query("QMovie\nwhere\tcountryOfOrigin\t=\tKR\nshow\tclass", created.rawKey)
        status(kinds) mustBe OK
        (contentAsJson(kinds) \ "pages" \\ "name").map(_.as[String]) mustBe Seq("QFilmA", "QFilmB")
        ((contentAsJson(kinds) \ "pages")(0) \ "values" \ "class").as[Seq[String]] mustBe Seq("QMovie")
      } finally {
        replaceLoginPermission(255)
      }
    }

    // A restaurant's page says Restaurant, and not LocalBusiness or Place as well.
    "answer for a class with the pages of those under it, each with the class it says" in {
      val created = createApiKey()
      Seq("QNoodles" -> "Restaurant", "QMoon" -> "Place", "QSomebody" -> "Person").foreach { case (page, cls) =>
        insertPage(page, 1, s"[[[#!Schema $cls\naddress\tQSeoul\n]]]")
        db.withConnection { implicit connection =>
          models.tables.PageMeta.upsert(page, 1, None, None, 0)
          Seq("" -> s"schema:$cls", "address" -> "QSeoul").foreach { case (prop, value) =>
            SQL"INSERT INTO CalculatedSchemaOrg (site, page, cls, prop, value) VALUES (1, $page, $cls, $prop, $value)".executeUpdate()
          }
        }
      }
      app.injector.instanceOf[SyncCacheApi].asInstanceOf[TestApplication.TestSyncCacheApi].clear()
      def found(text: String): Seq[(String, Seq[String])] = {
        val result = query(text + "\nwhere\taddress\t=\tQSeoul\nshow\tclass", created.rawKey)
        status(result) mustBe OK
        (contentAsJson(result) \ "pages").as[Seq[play.api.libs.json.JsValue]].map(page => (page \ "name").as[String] -> (page \ "values" \ "class").as[Seq[String]])
      }

      found("Place") mustBe Seq("QMoon" -> Seq("Place"), "QNoodles" -> Seq("Restaurant"))
      found("Organization") mustBe Seq("QNoodles" -> Seq("Restaurant"))
      found("Restaurant") mustBe Seq("QNoodles" -> Seq("Restaurant"))
      found("Restaurant Person") mustBe Seq("QNoodles" -> Seq("Restaurant"), "QSomebody" -> Seq("Person"))
      // One class alone.
      found("Place\nwhere\tclass\t=\tPlace") mustBe Seq("QMoon" -> Seq("Place"))
    }

    "say what is wrong with a query it cannot read, and ask for one when there is none" in {
      val created = createApiKey()
      val wrong = query("QMovie\nfrobnicate\tx", created.rawKey)
      status(wrong) mustBe BAD_REQUEST
      contentAsString(wrong) must include("Not a line a query knows")
      status(query("  ", created.rawKey)) mustBe BAD_REQUEST
    }
  }

  "GET /api/v1/pages" should {
    "return readable page metadata with content hashes" in {
      val created = createApiKey()
      insertPage("ApiListA", 1, "= ApiListA\ncontent")
      insertPage("ApiListB", 1, "= ApiListB\ncontent")

      val result = route(app, apiV1Request(GET, "/api/v1/pages?prefix=ApiList", created.rawKey)).get

      status(result) mustBe OK
      val pages = (contentAsJson(result) \ "pages").as[Seq[play.api.libs.json.JsValue]]
      pages.map(page => (page \ "name").as[String]) must contain allOf("ApiListA", "ApiListB")
      pages.foreach { page =>
        (page \ "contentHash").as[String] must startWith("sha256:")
        (page \ "content").asOpt[String] mustBe None
        (page \ "revision").as[Long] mustBe 1
      }
    }

    "read the letters of a prefix as themselves" in {
      val created = createApiKey()
      Seq("Api_Like", "Api-Like", "100% of it").foreach(name => insertPage(name, 1, s"= $name"))
      def names(prefix: String): Seq[String] =
        (contentAsJson(route(app, apiV1Request(GET, s"/api/v1/pages?prefix=$prefix", created.rawKey)).get) \ "pages" \\ "name").map(_.as[String]).toSeq

      names("Api_L") mustBe Seq("Api_Like")
      names("100%25") mustBe Seq("100% of it")
      names("%25") mustBe Seq()
      names("%5C") mustBe Seq()
    }

    "name the API key that saved a page, in the list as well" in {
      val created = createApiKey()
      insertPage("ApiListKeyed", 1, "= ApiListKeyed\nold")

      val save = apiV1Request(POST, "/api/v1/page/ApiListKeyed", created.rawKey)
        .withJsonBody(Json.obj("revision" -> 1, "text" -> "= ApiListKeyed\nnew", "comment" -> "bot update"))
      status(route(app, save).get) mustBe OK

      // The list query built Page without the userApiKey column until 2026-09-10, so this
      // field was always null here while GET /api/v1/page/:name answered the name.
      val result = route(app, apiV1Request(GET, "/api/v1/pages?prefix=ApiListKeyed", created.rawKey)).get
      status(result) mustBe OK
      val pages = (contentAsJson(result) \ "pages").as[Seq[play.api.libs.json.JsValue]]
      val listed = pages.find(page => (page \ "name").as[String] == "ApiListKeyed").get
      (listed \ "revision").as[Long] mustBe 2
      (listed \ "viaApi").as[Boolean] mustBe true
      (listed \ "userApiKeyName").as[String] mustBe "test key"
    }
  }

  "POST /api/v1/pages/metadata" should {
    "return metadata for requested pages and report missing pages" in {
      val created = createApiKey()
      insertPage("ApiMetaA", 1, "= ApiMetaA\ncontent")

      val request = apiV1Request(POST, "/api/v1/pages/metadata", created.rawKey)
        .withJsonBody(Json.obj("names" -> Json.arr("ApiMetaA", "ApiMetaMissing")))

      val result = route(app, request).get

      status(result) mustBe OK
      val body = contentAsJson(result)
      val pages = (body \ "pages").as[Seq[play.api.libs.json.JsValue]]
      pages.map(page => (page \ "name").as[String]) mustBe Seq("ApiMetaA")
      (body \ "missing").as[Seq[String]] mustBe Seq("ApiMetaMissing")
    }
  }

  "GET /api/v1/changes" should {
    "return readable changes filtered by prefix and viaApi flag" in {
      val created = createApiKey()
      insertPage("ApiChangeWeb", 1, "= ApiChangeWeb\ncontent", viaApi = false)
      insertPage("ApiChangeViaApi", 1, "= ApiChangeViaApi\ncontent", viaApi = true)

      val result = route(app, apiV1Request(GET, "/api/v1/changes?prefix=ApiChange&includeViaApi=0", created.rawKey)).get

      status(result) mustBe OK
      val changes = (contentAsJson(result) \ "changes").as[Seq[play.api.libs.json.JsValue]]
      changes.map(change => (change \ "name").as[String]) must contain("ApiChangeWeb")
      changes.map(change => (change \ "name").as[String]) must not contain "ApiChangeViaApi"
    }

    "filter by since and minor edit flag" in {
      val created = createApiKey()
      insertPage("ApiChangeOld", 1, "= ApiChangeOld\ncontent", dateTime = LocalDateTime.parse("2026-06-24T09:00:00"))
      insertPage("ApiChangeMajor", 1, "= ApiChangeMajor\ncontent", dateTime = LocalDateTime.parse("2026-06-24T11:00:00"))
      insertPage("ApiChangeMinor", 1, "= ApiChangeMinor\ncontent", isMinorEdit = true, dateTime = LocalDateTime.parse("2026-06-24T12:00:00"))

      val result = route(app, apiV1Request(GET, "/api/v1/changes?prefix=ApiChange&since=2026-06-24T10:00:00&includeMinorEdit=0", created.rawKey)).get

      status(result) mustBe OK
      val names = (contentAsJson(result) \ "changes").as[Seq[play.api.libs.json.JsValue]].map(change => (change \ "name").as[String])
      names must contain("ApiChangeMajor")
      names must not contain "ApiChangeOld"
      names must not contain "ApiChangeMinor"
    }

    "reject afterRevision without an exact page name" in {
      val created = createApiKey()

      val result = route(app, apiV1Request(GET, "/api/v1/changes?prefix=ApiChange&afterRevision=1", created.rawKey)).get

      status(result) mustBe BAD_REQUEST
      (contentAsJson(result) \ "error").as[String] must include("afterRevision requires name")
    }

    "apply afterRevision only to an exact page name" in {
      val created = createApiKey()
      insertPage("ApiChangeOne", 1, "= ApiChangeOne\nold")
      insertPage("ApiChangeOne", 2, "= ApiChangeOne\nnew")
      insertPage("ApiChangeTwo", 1, "= ApiChangeTwo\ncontent")

      val result = route(app, apiV1Request(GET, "/api/v1/changes?name=ApiChangeOne&afterRevision=1", created.rawKey)).get

      status(result) mustBe OK
      val changes = (contentAsJson(result) \ "changes").as[Seq[play.api.libs.json.JsValue]]
      changes.map(change => (change \ "name").as[String]) mustBe Seq("ApiChangeOne")
      changes.map(change => (change \ "revision").as[Long]) mustBe Seq(2)
    }

    "reject invalid since values" in {
      val created = createApiKey()

      val result = route(app, apiV1Request(GET, "/api/v1/changes?since=not-a-date", created.rawKey)).get

      status(result) mustBe BAD_REQUEST
    }
  }

  "POST /api/v1/page/:name" should {
    "save a new revision with viaApi true" in {
      val created = createApiKey()
      insertPage("ApiSave", 1, "= ApiSave\nold")

      val request = apiV1Request(POST, "/api/v1/page/ApiSave", created.rawKey)
        .withJsonBody(Json.obj(
          "revision" -> 1,
          "text" -> "= ApiSave\nnew",
          "comment" -> "bot update",
          "minorEdit" -> true,
        ))

      val result = route(app, request).get

      status(result) mustBe OK
      (contentAsJson(result) \ "revision").as[Long] mustBe 2

      db.withConnection { implicit connection =>
        val page = Page.selectLastRevision("ApiSave").get
        page.revision mustBe 2
        page.content must include("new")
        page.comment mustBe "bot update"
        page.isMinorEdit mustBe true
        page.viaApi mustBe true
        page.userApiKey mustBe Some(created.row.seq)
      }

      val readResult = route(app, apiV1Request(GET, "/api/v1/page/ApiSave", created.rawKey)).get
      status(readResult) mustBe OK
      (contentAsJson(readResult) \ "userApiKeyName").as[String] mustBe "test key"
    }

    // Until 2026-09-25 this path told nobody, so a page a bot had rewritten stayed stale on every
    // screen that had it open. The hub is process-local here (no Redis under test), which is
    // exactly the delivery this asserts: the bus hands the payload to local watchers first.
    "leave out of the text the control characters a wrong key puts in it, and keep the tabs and the lines" in {
      val created = createApiKey()
      insertPage("ApiSaveControl", 1, "= ApiSaveControl\nold")

      val text = "= ApiSaveControl\n[Rice\u001d] and\u0008 wine\u007f\n\n[[[#!Table tsv\nA\tB\n]]]\n참치 \u200d…"
      val request = apiV1Request(POST, "/api/v1/page/ApiSaveControl", created.rawKey)
        .withJsonBody(Json.obj("revision" -> 1, "text" -> text))

      status(route(app, request).get) mustBe OK
      db.withConnection { implicit connection =>
        Page.selectLastRevision("ApiSaveControl").get.content mustBe "= ApiSaveControl\n[Rice] and wine\n\n[[[#!Table tsv\nA\tB\n]]]\n참치 \u200d…"
      }
    }

    "announce the new revision to whoever is watching the page" in {
      val created = createApiKey()
      insertPage("ApiSaveWatched", 1, "= ApiSaveWatched\nold")

      implicit val materializer: Materializer = app.materializer
      val roomKey = PageCursorHub.roomKeyForPage(site.seq, "ApiSaveWatched")
      val (queue, received) = Source.queue[String](8, OverflowStrategy.dropHead).toMat(Sink.seq)(Keep.both).run()
      PageCursorHub.subscribe(roomKey, "watcher-connection", queue)

      val request = apiV1Request(POST, "/api/v1/page/ApiSaveWatched", created.rawKey)
        .withJsonBody(Json.obj("revision" -> 1, "text" -> "= ApiSaveWatched\nnew"))

      try status(route(app, request).get) mustBe OK
      finally PageCursorHub.unsubscribe(roomKey, "watcher-connection") // also completes the queue

      val payloads = Await.result(received, 5.seconds).map(Json.parse)
      payloads.map(payload => (payload \ "type").as[String]) mustBe Seq("page.updated")
      (payloads.head \ "pageName").as[String] mustBe "ApiSaveWatched"
      (payloads.head \ "revision").as[Long] mustBe 2
      (payloads.head \ "editorNickname").as[String] mustBe "alice"
    }

    "return 409 when request revision is stale" in {
      val created = createApiKey()
      insertPage("ApiConflict", 1, "= ApiConflict\nold")

      val request = apiV1Request(POST, "/api/v1/page/ApiConflict", created.rawKey)
        .withJsonBody(Json.obj(
          "revision" -> 0,
          "text" -> "= ApiConflict\nnew",
        ))

      val result = route(app, request).get

      status(result) mustBe CONFLICT
      (contentAsJson(result) \ "latestRevision").as[Long] mustBe 1
    }

    "return 403 when the API key user does not have write permission" in {
      val created = createApiKey()
      insertPage("ApiWriteForbidden", 1, "= ApiWriteForbidden\nold")

      try {
        replaceLoginPermission(1)

        val request = apiV1Request(POST, "/api/v1/page/ApiWriteForbidden", created.rawKey)
          .withJsonBody(Json.obj(
            "revision" -> 1,
            "text" -> "= ApiWriteForbidden\nnew",
          ))

        val result = route(app, request).get

        status(result) mustBe FORBIDDEN
      } finally {
        replaceLoginPermission(255)
      }
    }
  }

  "POST /api/v1/rename" should {
    // A link as the page calculation stores it, which is where a rename learns who links to a page.
    def insertLink(src: String, dst: String): Unit = db.withConnection { implicit connection =>
      SQL"INSERT INTO CalculatedLink (site, src, dst, alias) VALUES (1, $src, $dst, '')".executeUpdate()
    }

    "rename a page and create an API-marked redirect at the old name" in {
      val created = createApiKey()
      insertPage("ApiRename", 1, "= ApiRename\nold")

      val request = apiV1Request(POST, "/api/v1/rename", created.rawKey)
        .withJsonBody(Json.obj(
          "name" -> "ApiRename",
          "newName" -> "ApiRenamed",
          "revision" -> 1,
          "comment" -> "api rename",
        ))

      val result = route(app, request).get

      status(result) mustBe OK
      (contentAsJson(result) \ "newName").as[String] mustBe "ApiRenamed"

      db.withConnection { implicit connection =>
        val renamed = Page.selectLastRevision("ApiRenamed").get
        renamed.content must include("old")
        val redirect = Page.selectLastRevision("ApiRename").get
        redirect.content mustBe "#!redirect ApiRenamed"
        redirect.comment mustBe "api rename"
        redirect.viaApi mustBe true
      }
    }

    // Since 2026-12-30, by the owner's word that of course it does. Until then a renamed page went on
    // calling itself what it had been called.
    "write the heading the page begins with as the new name, when it was the old one, in a revision of its own" in {
      val created = createApiKey()
      insertPage("TitledOld", 3, "#!read all\n= TitledOld\r\nwords about TitledOld\n== TitledOld\n")
      insertPage("TitledOther", 1, "= Something Else\n= TitledOther\n")
      insertPage("TitledMarkup", 1, "= TitledMarkup\n")
      // As most headings are written: a link to the page above, where the two names share their words.
      insertPage("Titled Sub", 1, "= [Titled] Sub\nwords\n")
      def rename(name: String, newName: String, revision: Int) = route(app, apiV1Request(POST, "/api/v1/rename", created.rawKey)
        .withJsonBody(Json.obj("name" -> name, "newName" -> newName, "revision" -> revision))).get

      val titled = rename("TitledOld", "Titled New", 3)
      status(titled) mustBe OK
      (contentAsJson(titled) \ "revision").as[Long] mustBe 4
      // A heading that is not the page's first line, or not its name alone, is the author's own words.
      (contentAsJson(rename("TitledOther", "TitledOtherMoved", 1)) \ "revision").as[Long] mustBe 1
      // And a name that would be read as markup in a heading is not written into one.
      (contentAsJson(rename("TitledMarkup", "Titled [[Br]] Markup", 1)) \ "revision").as[Long] mustBe 1
      (contentAsJson(rename("Titled Sub", "Titled Sub Moved", 1)) \ "revision").as[Long] mustBe 2

      db.withConnection { implicit connection =>
        val page = Page.selectLastRevision("Titled New").get
        page.content mustBe "#!read all\n= Titled New\r\nwords about TitledOld\n== TitledOld\n"
        page.revision mustBe 4
        page.isMinorEdit mustBe true
        page.comment mustBe "rename: TitledOld → Titled New"
        Page.selectLastRevision("TitledOtherMoved").get.content mustBe "= Something Else\n= TitledOther\n"
        Page.selectLastRevision("Titled [[Br]] Markup").get.content mustBe "= TitledMarkup\n"
        Page.selectLastRevision("Titled Sub Moved").get.content mustBe "= [Titled] Sub Moved\nwords\n"
      }
    }

    // Since 2026-12-30 (LinkRename). Until then the links were written to a moved page's new name by hand,
    // a page at a time, and the redirect deleted after them.
    "with rewriteLinks, write the links of the pages that link to it to the new name and leave no redirect" in {
      val created = createApiKey()
      insertPage("RewriteMe", 1, "= RewriteMe\nwords, and [RewriteMe] itself")
      insertPage("2019-12-28", 1, " * [RewriteMe] 갔다.\n * `[RewriteMe]` 는 그대로\n")
      insertPage("RewriteList", 3, "[[[#!Table tsv 1\nName\tNote\n[RewriteMe|거기]\t맛있다\n]]]\n")
      insertPage("RewriteOld", 1, "#!redirect RewriteMe")
      for (src <- Seq("RewriteMe", "2019-12-28", "RewriteList", "RewriteOld")) insertLink(src, "RewriteMe")

      val result = route(app, apiV1Request(POST, "/api/v1/rename", created.rawKey).withJsonBody(Json.obj(
        "name" -> "RewriteMe", "newName" -> "RewriteMe (Seoul)", "revision" -> 1, "rewriteLinks" -> true,
      ))).get

      status(result) mustBe OK
      val json = contentAsJson(result)
      (json \ "redirect").as[Boolean] mustBe false
      (json \ "redirectRevision").toOption mustBe None
      (json \ "left").as[Seq[String]] mustBe Seq.empty
      (json \ "rewritten").as[Seq[play.api.libs.json.JsObject]].map(page => ((page \ "name").as[String], (page \ "revision").as[Long], (page \ "links").as[Int], (page \ "values").as[Int])) mustBe
        Seq(("2019-12-28", 2L, 1, 0), ("RewriteList", 4L, 1, 0), ("RewriteMe (Seoul)", 2L, 1, 0), ("RewriteOld", 2L, 1, 0))
      // The page's own revision is the one its heading and its link to itself were written in.
      (json \ "revision").as[Long] mustBe 2

      db.withConnection { implicit connection =>
        Page.selectLastRevision("RewriteMe") mustBe None
        Page.selectLastRevision("RewriteMe (Seoul)").get.content mustBe "= RewriteMe (Seoul)\nwords, and [RewriteMe (Seoul)] itself"
        val day = Page.selectLastRevision("2019-12-28").get
        day.content mustBe " * [RewriteMe (Seoul)] 갔다.\n * `[RewriteMe]` 는 그대로\n"
        day.isMinorEdit mustBe true
        day.viaApi mustBe true
        day.comment mustBe "rename: RewriteMe → RewriteMe (Seoul)"
        Page.selectLastRevision("RewriteList").get.content mustBe "[[[#!Table tsv 1\nName\tNote\n[RewriteMe (Seoul)|거기]\t맛있다\n]]]\n"
        Page.selectLastRevision("RewriteOld").get.content mustBe "#!redirect RewriteMe (Seoul)"
      }
    }

    "write a value of a #!Schema block that is the old name too, and leave the redirect when a link stays in a macro, saying on which page" in {
      val created = createApiKey()
      insertPage("StayMe", 1, "= StayMe\nwords")
      insertPage("StayIncluder", 1, "[StayMe] and [[Embed(StayMe)]]")
      insertPage("StayBranch", 1, "[[[#!Schema Restaurant\nparentOrganization\tStayMe\n]]]\n")
      insertPage("StayLinker", 1, "[StayMe]")
      for (src <- Seq("StayIncluder", "StayLinker")) insertLink(src, "StayMe")
      db.withConnection { implicit connection =>
        SQL"INSERT INTO CalculatedSchemaOrg (site, page, cls, prop, value) VALUES (1, 'StayBranch', 'Restaurant', 'parentOrganization', 'StayMe')".executeUpdate()
      }

      val result = route(app, apiV1Request(POST, "/api/v1/rename", created.rawKey).withJsonBody(Json.obj(
        "name" -> "StayMe", "newName" -> "StayMoved", "revision" -> 1, "rewriteLinks" -> true,
      ))).get

      status(result) mustBe OK
      val json = contentAsJson(result)
      (json \ "redirect").as[Boolean] mustBe true
      (json \ "redirectRevision").as[Long] mustBe 1
      (json \ "left").as[Seq[String]] mustBe Seq("StayIncluder")
      (json \ "rewritten").as[Seq[play.api.libs.json.JsObject]].map(page => ((page \ "name").as[String], (page \ "links").as[Int], (page \ "values").as[Int])) mustBe
        Seq(("StayBranch", 0, 1), ("StayIncluder", 1, 0), ("StayLinker", 1, 0))
      db.withConnection { implicit connection =>
        Page.selectLastRevision("StayMe").get.content mustBe "#!redirect StayMoved"
        Page.selectLastRevision("StayIncluder").get.content mustBe "[StayMoved] and [[Embed(StayMe)]]"
        Page.selectLastRevision("StayBranch").get.content mustBe "[[[#!Schema Restaurant\nparentOrganization\tStayMoved\n]]]\n"
        Page.selectLastRevision("StayLinker").get.content mustBe "[StayMoved]"
      }
    }

    // A page of a place yet to visit has a row of its name alone in the map's table (since 2026-12-30):
    // until 2027-01-02 a rename left the row, which kept a redirect and took the page's mark from it.
    "write the row of a #!Map that is named as the page, and leave the one of a map that is a sheet's copy" in {
      val created = createApiKey()
      insertPage("RowMe", 1, "= RowMe\n[[[#!Schema Restaurant\nname\tRowMe\n]]]\n")
      insertPage("RowList", 1, "[[[#!Map pages=Restaurant\nName\tScore\tAddress\nRowMe\t\t\nRowMe Too\t7\tSeoul\n]]]\n")
      insertPage("RowSheet", 1, "[[[#!Map https://docs.google.com/spreadsheets/d/x/edit#gid=0 All\nName\tScore\nRowMe\t7\n]]]\n")
      for (src <- Seq("RowList", "RowSheet")) insertLink(src, "RowMe")
      // A map's row is a link only while its name is a page's, and the list of pages is read from
      // PageMeta, which a save's calculation writes and this writes by hand.
      db.withConnection { implicit connection => models.tables.PageMeta.upsert("RowMe", 1, None, None, 0) }
      app.injector.instanceOf[SyncCacheApi].asInstanceOf[TestApplication.TestSyncCacheApi].clear()

      val result = route(app, apiV1Request(POST, "/api/v1/rename", created.rawKey).withJsonBody(Json.obj(
        "name" -> "RowMe", "newName" -> "RowMoved", "revision" -> 1, "rewriteLinks" -> true,
      ))).get

      status(result) mustBe OK
      val json = contentAsJson(result)
      (json \ "rewritten").as[Seq[play.api.libs.json.JsObject]].map(page => ((page \ "name").as[String], (page \ "links").as[Int], (page \ "values").as[Int], (page \ "rows").as[Int])) mustBe
        Seq(("RowList", 0, 0, 1))
      (json \ "left").as[Seq[String]] mustBe Seq("RowSheet")
      (json \ "redirect").as[Boolean] mustBe true
      db.withConnection { implicit connection =>
        Page.selectLastRevision("RowList").get.content mustBe "[[[#!Map pages=Restaurant\nName\tScore\tAddress\nRowMoved\t\t\nRowMe Too\t7\tSeoul\n]]]\n"
        Page.selectLastRevision("RowSheet").get.content must include("\nRowMe\t7\n")
      }
    }

    "without rewriteLinks, leave every link and value as it was and the redirect to carry them, as before" in {
      val created = createApiKey()
      insertPage("KeepMe", 1, "= KeepMe")
      insertPage("KeepLinker", 1, "[KeepMe]\n[[[#!Schema Thing\nabout\tKeepMe\n]]]\n")
      insertLink("KeepLinker", "KeepMe")

      val result = route(app, apiV1Request(POST, "/api/v1/rename", created.rawKey).withJsonBody(Json.obj("name" -> "KeepMe", "newName" -> "KeptMoved", "revision" -> 1))).get

      status(result) mustBe OK
      (contentAsJson(result) \ "rewritten").toOption mustBe None
      db.withConnection { implicit connection =>
        Page.selectLastRevision("KeepLinker").get.revision mustBe 1
        Page.selectLastRevision("KeepMe").get.content mustBe "#!redirect KeptMoved"
        // The heading is the page's own, and moves with it whatever is asked of the others.
        Page.selectLastRevision("KeptMoved").get.content mustBe "= KeptMoved"
      }
    }

    // 2027-01-02, aha00a.com: a page only its owner could read, by two rules written for its name, was
    // renamed through this API and was anyone's to read for 67 seconds. The rules had stayed behind.
    "take the rules written for the page's own name along, and keep them on the old name too" in withRules {
      val created = createApiKey()
      insertPage("OwnOnly", 1, "= OwnOnly")
      insertOwnRules("OwnOnly")
      // What the new name had is not the page's: only the rules that came with it hold there.
      insertRule("OwnMoved", "Exact", "bob@example.com", "Exact", 255)
      // A site anyone reads, as the owner's is: without this row no page is anyone's, rule or no rule.
      insertRule("", "All", "", "All", 1)
      def anyone(name: String) = status(route(app, FakeRequest(GET, s"/w/$name").withHeaders(HOST -> "localhost")).get)
      anyone("OwnOnly") mustBe FORBIDDEN

      val result = route(app, apiV1Request(POST, "/api/v1/rename", created.rawKey).withJsonBody(Json.obj(
        "name" -> "OwnOnly", "newName" -> "OwnMoved", "revision" -> 1, "rewriteLinks" -> true))).get

      status(result) mustBe OK
      (contentAsJson(result) \ "permissionRules").as[Int] mustBe 2
      (contentAsJson(result) \ "redirect").as[Boolean] mustBe false
      (contentAsJson(result) \ "openedToAnyone").toOption mustBe None
      rulesOf("OwnMoved") mustBe Seq("Exact All  0", "Exact Exact alice@example.com 255")
      anyone("OwnMoved") mustBe FORBIDDEN
      // No page and no redirect there, and the rules all the same: a file of the page's that could
      // not be deleted there once it was copied is still listed by the old name, and the list of a
      // name's attachments is anyone's who may read the name. For an hour of 2027-01-02 the rules
      // were taken off, while a rename moved no attachment at all, and this answered 200.
      rulesOf("OwnOnly") mustBe rulesOf("OwnMoved")
      status(route(app, FakeRequest(GET, "/api/pageAttachments?pageName=OwnOnly").withHeaders(HOST -> "localhost")).get) mustBe FORBIDDEN
      (contentAsJson(result) \ "attachments").toOption mustBe None
    }

    // Until 2027-01-02 a rename moved neither the files nor their rows. The text names a file by
    // what comes after the page's prefix, so the pictures of a renamed page were gone from it, and
    // a delete of the page kept nothing of them. S3 is not configured here: the rows are what is
    // seen, and AttachmentMoveSpec has what is asked of S3 and in what order.
    "take the page's attachments along, so that its text names them under the new name and a delete keeps them" in {
      val created = createApiKey()
      insertPage("WithFiles", 1, "= WithFiles\n[[Attachment(a.png/a.2026-01-01T00-00-00.png)]]")
      insertAttachment("WithFiles", "Attachment/1/WithFiles/a.png/a.2026-01-01T00-00-00.png")

      val result = route(app, apiV1Request(POST, "/api/v1/rename", created.rawKey).withJsonBody(Json.obj("name" -> "WithFiles", "newName" -> "FilesMoved", "revision" -> 1))).get

      status(result) mustBe OK
      (contentAsJson(result) \ "attachments").as[Int] mustBe 1
      attachmentsOf("WithFiles") mustBe Seq.empty
      attachmentsOf("FilesMoved") mustBe Seq("Attachment/1/FilesMoved/a.png/a.2026-01-01T00-00-00.png Uploaded")
      db.withConnection { implicit connection =>
        val page = Page.selectLastRevision("FilesMoved").get
        logics.wikis.macros.MacroAttachment.isNamedIn(page.content, "Attachment/1/FilesMoved/a.png/a.2026-01-01T00-00-00.png", 1, "FilesMoved") mustBe true
      }

      val revision = db.withConnection { implicit connection => Page.selectLastRevision("FilesMoved").get.revision }
      status(route(app, apiV1Request(DELETE, "/api/v1/page/FilesMoved", created.rawKey).withJsonBody(Json.obj("revision" -> revision, "confirm" -> true))).get) mustBe OK
      attachmentsOf("FilesMoved") mustBe Seq("Attachment/1/FilesMoved/a.png/a.2026-01-01T00-00-00.png Trashed")
    }

    "not rename a page whose attachment cannot go with it, and say which" in {
      val created = createApiKey()
      insertPage("FilesStuck", 1, "= FilesStuck")
      insertAttachment("FilesStuck", "Attachment/1/FilesStuck/a.png/a.2026-01-01T00-00-00.png")
      // The same file name, uploaded the same second, under the name the page would take.
      insertAttachment("FilesTaken", "Attachment/1/FilesTaken/a.png/a.2026-01-01T00-00-00.png")
      insertPage("FilesStuckLinker", 1, "[FilesStuck]")
      insertLink("FilesStuckLinker", "FilesStuck")

      val result = route(app, apiV1Request(POST, "/api/v1/rename", created.rawKey).withJsonBody(Json.obj(
        "name" -> "FilesStuck", "newName" -> "FilesTaken", "revision" -> 1, "rewriteLinks" -> true))).get

      status(result) mustBe CONFLICT
      (contentAsJson(result) \ "error").as[String] mustBe "The page was not renamed: a file is already stored where its attachment a.png would go."
      attachmentsOf("FilesStuck") mustBe Seq("Attachment/1/FilesStuck/a.png/a.2026-01-01T00-00-00.png Uploaded")
      db.withConnection { implicit connection =>
        Page.selectLastRevision("FilesTaken") mustBe None
        Page.selectLastRevision("FilesStuckLinker").get.content mustBe "[FilesStuck]"
      }
    }

    "keep them under the old name too while a redirect answers there, which names the page" in withRules {
      val created = createApiKey()
      insertPage("OwnKept", 1, "= OwnKept")
      insertOwnRules("OwnKept")

      val result = route(app, apiV1Request(POST, "/api/v1/rename", created.rawKey).withJsonBody(Json.obj("name" -> "OwnKept", "newName" -> "OwnKeptMoved", "revision" -> 1))).get

      status(result) mustBe OK
      (contentAsJson(result) \ "permissionRules").as[Int] mustBe 2
      rulesOf("OwnKeptMoved") mustBe Seq("Exact All  0", "Exact Exact alice@example.com 255")
      rulesOf("OwnKept") mustBe rulesOf("OwnKeptMoved")
    }

    // A rule for a shape of name is the name's, and leaving it is how such a page is made anyone's:
    // nothing is refused, and whoever renamed it is told.
    "say so when a page leaves a rule for names like its old one and is anyone's to read" in withRules {
      val created = createApiKey()
      insertRule("", "All", "", "All", 1)
      insertRule("Hidden", "StartsWith", "", "All", 0)
      insertRule("Hidden", "StartsWith", "alice@example.com", "Exact", 255)
      insertPage("HiddenPlan", 1, "= HiddenPlan")
      insertPage("HiddenOther", 1, "= HiddenOther")
      insertPage("OpenAlready", 1, "= OpenAlready")
      def rename(name: String, newName: String) = contentAsJson(route(app, apiV1Request(POST, "/api/v1/rename", created.rawKey).withJsonBody(Json.obj(
        "name" -> name, "newName" -> newName, "revision" -> 1, "rewriteLinks" -> true))).get)

      (rename("HiddenPlan", "OpenPlan") \ "openedToAnyone").as[Boolean] mustBe true
      (rename("HiddenOther", "HiddenStill") \ "openedToAnyone").toOption mustBe None
      (rename("OpenAlready", "OpenStill") \ "openedToAnyone").toOption mustBe None
      (rename("OpenStill", "OpenOnce") \ "permissionRules").toOption mustBe None
    }

    // More than the fifty of the first day (LinkRename.MaxPages), and no redirect after them.
    "rewrite the links of sixty pages in one rename" in {
      val created = createApiKey()
      insertPage("SixtyLinked", 1, "= SixtyLinked")
      for (n <- 1 to 60) { insertPage(s"SixtyLinker$n", 1, s"day $n: [SixtyLinked]"); insertLink(s"SixtyLinker$n", "SixtyLinked") }

      val result = route(app, apiV1Request(POST, "/api/v1/rename", created.rawKey).withJsonBody(Json.obj(
        "name" -> "SixtyLinked", "newName" -> "SixtyMoved", "revision" -> 1, "rewriteLinks" -> true,
      ))).get

      status(result) mustBe OK
      (contentAsJson(result) \ "rewritten").as[Seq[play.api.libs.json.JsValue]].size mustBe 60
      (contentAsJson(result) \ "redirect").as[Boolean] mustBe false
      db.withConnection { implicit connection =>
        Page.selectLastRevision("SixtyLinker60").get.content mustBe "day 60: [SixtyMoved]"
        Page.selectLastRevision("SixtyLinked") mustBe None
      }
    }

    "refuse to rewrite the links of more pages than one rename does, and rename nothing" in {
      val created = createApiKey()
      insertPage("ManyLinked", 1, "= ManyLinked")
      for (n <- 1 to logics.wikis.LinkRename.MaxPages + 1) insertLink(s"ManyLinker$n", "ManyLinked")

      val result = route(app, apiV1Request(POST, "/api/v1/rename", created.rawKey).withJsonBody(Json.obj(
        "name" -> "ManyLinked", "newName" -> "ManyMoved", "revision" -> 1, "rewriteLinks" -> true,
      ))).get

      status(result) mustBe BAD_REQUEST
      db.withConnection { implicit connection =>
        Page.selectLastRevision("ManyLinked").get.content mustBe "= ManyLinked"
        Page.selectLastRevision("ManyMoved") mustBe None
      }
    }

    // 2026-12-30, aha00a.com: the rename's DELETE of the page's similarities and the calculation of
    // a page like it, saved a second before, each held what the other wanted, and the rename was
    // the one rolled back. It answered 500 with nothing changed, and 200 when sent again.
    "run again a rename the database picked as a deadlock victim, and answer for the run that went through" in {
      val created = createApiKey()
      insertPage("ApiRenameVictim", 1, "= ApiRenameVictim\nold")

      var victimAt = Seq.empty[String]
      val victimOnce = DeadlockVictim.database(db) { sql =>
        val hit = victimAt.isEmpty && sql.contains("DELETE FROM CalculatedCosineSimilarity") && sql.contains("name2")
        if (hit) victimAt :+= sql
        hit
      }
      val injector = app.injector
      val controller = new controllers.ApiV1()(
        injector.instanceOf[play.api.mvc.ControllerComponents],
        victimOnce,
        injector.instanceOf[WikiActors],
        injector.instanceOf[logics.ApplicationConf],
        injector.instanceOf[logics.AhaWikiCache],
        injector.instanceOf[logics.CrossInstanceBus],
      )

      val result = controller.renamePage()(apiV1Request(POST, "/api/v1/rename", created.rawKey)
        .withJsonBody(Json.obj("name" -> "ApiRenameVictim", "newName" -> "ApiRenamedVictim", "revision" -> 1)))

      status(result) mustBe OK
      victimAt must have size 1
      db.withConnection { implicit connection =>
        Page.selectLastRevision("ApiRenamedVictim").get.content must include("old")
        Page.selectLastRevision("ApiRenameVictim").get.content mustBe "#!redirect ApiRenamedVictim"
        // One redirect, of the run that was committed: the victim's run left nothing.
        Page.selectLastRevision("ApiRenameVictim").get.revision mustBe 1
      }
    }
  }

  // The same rename from the screen (Wiki.rename), whose form says beforehand what it would do.
  "the rename form" should {
    import play.api.test.CSRFTokenHelper._
    def insertLink(src: String, dst: String): Unit = db.withConnection { implicit connection =>
      SQL"INSERT INTO CalculatedLink (site, src, dst, alias) VALUES (1, $src, $dst, '')".executeUpdate()
    }
    // The form wants the token the CSRF filter would have added. Specs run without filters.
    def form(name: String) = {
      val html = contentAsString(route(app, loginRequest(GET, s"/w/$name?action=rename").withCSRFToken).get)
      // AHAWIKI_RENDER_DUMP writes the form of the page it names there, to look at it without a server.
      for (path <- Option(System.getenv("AHAWIKI_RENDER_DUMP")).filter(_.nonEmpty) if Option(System.getenv("AHAWIKI_RENDER_DUMP_PAGE")).contains(name))
        java.nio.file.Files.writeString(java.nio.file.Paths.get(path), html)
      org.jsoup.Jsoup.parse(html)
    }
    def rename(fields: (String, String)*) = route(app, loginRequest(POST, "/actions/rename").withFormUrlEncodedBody(fields: _*)).get

    "offer to rewrite the links, with the pages that link to the page and what becomes of each" in {
      insertPage("FormMe", 1, "= FormMe")
      insertPage("FormLinker", 1, "[FormMe] 와 [FormMe|거기]")
      insertPage("FormEmbed", 1, "[[Embed(FormMe)]]")
      insertPage("FormBranch", 1, "[FormMe] 의 지점\n[[[#!Schema Restaurant\nparentOrganization\tFormMe\n]]]\n")
      insertPage("FormPlaces", 1, "[[[#!Map\nName\tScore\nFormMe\t\nFormMe Too\t7\n]]]\n")
      for (src <- Seq("FormLinker", "FormEmbed", "FormBranch", "FormPlaces")) insertLink(src, "FormMe")
      db.withConnection { implicit connection =>
        SQL"INSERT INTO CalculatedSchemaOrg (site, page, cls, prop, value) VALUES (1, 'FormBranch', 'Restaurant', 'parentOrganization', 'FormMe')".executeUpdate()
      }

      val page = form("FormMe")
      val box = page.select("input[type=checkbox][name=rewriteLinks][value=true]")
      box.size mustBe 1
      // Off unless asked for: a rename without it is the rename there always was.
      box.hasAttr("checked") mustBe false
      page.select(".renameLinks label").text must endWith("on 4 pages")
      page.select(".renameLinks li").eachText.toArray.toSeq mustBe Seq(
        "FormBranch: 1 link, 1 value (parentOrganization)",
        "FormEmbed: not rewritten, since it names this page in a macro or a block",
        "FormLinker: 2 links",
        "FormPlaces: 1 row of a map",
      )
      page.select(".renameLinks").text must include("Some stay as they are, so a redirect is left under the old name for them.")
      // The heading goes with the page, box or no box.
      page.select(".renameTitle").text mustBe "Its heading, = FormMe, is written for the new name too."
    }

    "say that no redirect is left, when every link can be rewritten" in {
      insertPage("FormWhole", 1, "= FormWhole")
      insertPage("FormWholeLinker", 1, "[FormWhole]")
      insertLink("FormWholeLinker", "FormWhole")

      val page = form("FormWhole")
      page.select(".renameLinks label").text must endWith("on 1 page")
      page.select(".renameLinks li").text mustBe "FormWholeLinker: 1 link"
      page.select(".renameLinks").text must include("Nothing names the old name then, and no redirect is left under it.")
    }

    "say that the rules written for the page move with it, and afterwards that a page was opened to anyone" in withRules {
      insertPage("FormOwn", 1, "words")
      insertOwnRules("FormOwn")
      form("FormOwn").select(".renameRules").text mustBe "Who may read and change it is set for this page itself (2 rules), and moves with it."
      insertPage("FormPlain", 1, "words")
      form("FormPlain").select(".renameRules").size mustBe 0
      form("FormPlain").select(".renameAttachments").size mustBe 0

      (contentAsJson(rename("name" -> "FormOwn", "newName" -> "FormOwnMoved")) \ "openedToAnyone").as[Boolean] mustBe false
      rulesOf("FormOwnMoved").size mustBe 2

      insertRule("", "All", "", "All", 1)
      insertRule("FormHidden", "StartsWith", "", "All", 0)
      insertRule("FormHidden", "StartsWith", "alice@example.com", "Exact", 255)
      insertPage("FormHiddenPlan", 1, "words")
      (contentAsJson(rename("name" -> "FormHiddenPlan", "newName" -> "FormOpenPlan")) \ "openedToAnyone").as[Boolean] mustBe true
    }

    "say that the page's attachments move with it, and show the reason when they cannot" in {
      insertPage("FormFiles", 1, "words")
      insertAttachment("FormFiles", "Attachment/1/FormFiles/a.png/a.2026-01-01T00-00-00.png")
      form("FormFiles").select(".renameAttachments").text mustBe "Its 1 attachment moves with it."
      insertAttachment("FormFiles", "Attachment/1/FormFiles/b.png/b.2026-01-01T00-00-00.png")
      form("FormFiles").select(".renameAttachments").text mustBe "Its 2 attachments move with it."

      insertAttachment("FormFilesTaken", "Attachment/1/FormFilesTaken/b.png/b.2026-01-01T00-00-00.png")
      val refused = rename("name" -> "FormFiles", "newName" -> "FormFilesTaken")
      status(refused) mustBe CONFLICT
      contentAsString(refused) mustBe "The page was not renamed: a file is already stored where its attachment b.png would go."
      db.withConnection { implicit connection => Page.selectLastRevision("FormFilesTaken") mustBe None }

      status(rename("name" -> "FormFiles", "newName" -> "FormFilesMoved")) mustBe OK
      attachmentsOf("FormFilesMoved").size mustBe 2
    }

    "not offer it for a page nothing links to, and say why not for one too many link to" in {
      insertPage("FormAlone", 1, "words, and no heading that is its name")
      form("FormAlone").select(".renameLinks, .renameTitle").size mustBe 0

      insertPage("FormMany", 1, "= FormMany")
      for (n <- 1 to logics.wikis.LinkRename.MaxPages + 1) insertLink(s"FormManyLinker$n", "FormMany")
      val page = form("FormMany")
      page.select("input[name=rewriteLinks]").size mustBe 0
      page.select(".renameLinks").text must startWith(s"${logics.wikis.LinkRename.MaxPages + 1} pages link to this page, more than the ${logics.wikis.LinkRename.MaxPages} one rename rewrites.")
    }

    "rename with the links rewritten, and answer where to go: the new name when no redirect was left" in {
      insertPage("FormGo", 1, "= FormGo")
      insertPage("FormGoLinker", 1, "[FormGo]")
      insertLink("FormGoLinker", "FormGo")

      val result = rename("name" -> "FormGo", "newName" -> "Form Gone", "rewriteLinks" -> "true")

      status(result) mustBe OK
      (contentAsJson(result) \ "url").as[String] mustBe "/w/Form%20Gone"
      (contentAsJson(result) \ "left").as[Seq[String]] mustBe Seq.empty
      db.withConnection { implicit connection =>
        Page.selectLastRevision("FormGo") mustBe None
        Page.selectLastRevision("Form Gone").get.content mustBe "= Form Gone"
        val linker = Page.selectLastRevision("FormGoLinker").get
        linker.content mustBe "[Form Gone]"
        linker.isMinorEdit mustBe true
        linker.viaApi mustBe false
      }
    }

    "and the old name, as it always did, when the box was not ticked" in {
      insertPage("FormStay", 1, "= FormStay")
      insertPage("FormStayLinker", 1, "[FormStay]")
      insertLink("FormStayLinker", "FormStay")

      val result = rename("name" -> "FormStay", "newName" -> "FormStayed")

      status(result) mustBe OK
      (contentAsJson(result) \ "url").as[String] mustBe "/w/FormStay"
      db.withConnection { implicit connection =>
        Page.selectLastRevision("FormStay").get.content mustBe "#!redirect FormStayed"
        Page.selectLastRevision("FormStayLinker").get.content mustBe "[FormStay]"
      }
    }

    "refuse a ticked box for a page too many link to, with the reason, and rename nothing" in {
      insertPage("FormTooMany", 1, "= FormTooMany")
      for (n <- 1 to logics.wikis.LinkRename.MaxPages + 1) insertLink(s"FormTooManyLinker$n", "FormTooMany")

      val result = rename("name" -> "FormTooMany", "newName" -> "FormTooManyMoved", "rewriteLinks" -> "true")

      status(result) mustBe BAD_REQUEST
      contentAsString(result) must startWith(s"More than ${logics.wikis.LinkRename.MaxPages} pages link to this page")
      db.withConnection { implicit connection => Page.selectLastRevision("FormTooManyMoved") mustBe None }
    }
  }

  "DELETE /api/v1/page/:name" should {
    "delete a page, keeping it and its attachments for a site admin to restore, when revision and confirm are provided" in {
      val created = createApiKey()
      insertPage("ApiDelete", 1, "= ApiDelete\nold")
      insertAttachment("ApiDelete", "Attachment/1/ApiDelete/a.png")

      val request = apiV1Request(DELETE, "/api/v1/page/ApiDelete", created.rawKey)
        .withJsonBody(Json.obj(
          "revision" -> 1,
          "confirm" -> true,
        ))

      val result = route(app, request).get

      status(result) mustBe OK
      (contentAsJson(result) \ "ok").as[Boolean] mustBe true

      db.withConnection { implicit connection =>
        Page.selectLastRevision("ApiDelete") mustBe None
        val trashedCount = SQL"SELECT COUNT(*) cnt FROM Attachment WHERE pageName = 'ApiDelete' AND status = 'Trashed' AND dateDeleted IS NOT NULL"
          .as(anorm.SqlParser.long("cnt").single)
        trashedCount mustBe 1
        val keptViaApi = SQL"SELECT COUNT(*) cnt FROM DeletedPage WHERE name = 'ApiDelete' AND viaApi = TRUE AND deletedBy = 1"
          .as(anorm.SqlParser.long("cnt").single)
        keptViaApi mustBe 1
      }
    }

    "require explicit confirmation" in {
      val created = createApiKey()
      insertPage("ApiDeleteNoConfirm", 1, "= ApiDeleteNoConfirm\nold")

      val request = apiV1Request(DELETE, "/api/v1/page/ApiDeleteNoConfirm", created.rawKey)
        .withJsonBody(Json.obj("revision" -> 1))

      val result = route(app, request).get

      status(result) mustBe BAD_REQUEST
    }
  }

  "Account API key endpoints" should {
    "require login to create an API key" in {
      val result = route(app, FakeRequest(POST, "/api/account/ApiKeys").withHeaders(HOST -> "localhost").withJsonBody(Json.obj(
        "name" -> "anonymous key",
      ))).get

      status(result) mustBe UNAUTHORIZED
    }

    "create, list, and revoke the logged-in user's API key" in {
      val createResult = route(app, loginRequest(POST, "/api/account/ApiKeys").withJsonBody(Json.obj(
        "name" -> "account key",
      ))).get

      status(createResult) mustBe OK
      val createdJson = contentAsJson(createResult)
      val seq = (createdJson \ "seq").as[Long]
      val rawKey = (createdJson \ "key").as[String]
      (createdJson \ "name").as[String] mustBe "account key"

      val listResult = route(app, loginRequest(GET, "/api/account/ApiKeys")).get
      status(listResult) mustBe OK
      val keys = contentAsJson(listResult).as[Seq[play.api.libs.json.JsValue]]
      keys.exists(key => (key \ "seq").as[Long] == seq) mustBe true
      keys.find(key => (key \ "seq").as[Long] == seq).flatMap(key => (key \ "key").asOpt[String]) mustBe None

      val beforeRevoke = route(app, apiV1Request(GET, "/api/v1/page/Missing", rawKey)).get
      status(beforeRevoke) mustBe NOT_FOUND

      val revokeResult = route(app, loginRequest(DELETE, s"/api/account/ApiKeys/$seq")).get
      status(revokeResult) mustBe OK
      (contentAsJson(revokeResult) \ "ok").as[Boolean] mustBe true

      val afterRevoke = route(app, apiV1Request(GET, "/api/v1/page/Missing", rawKey)).get
      status(afterRevoke) mustBe UNAUTHORIZED
    }
  }
}
