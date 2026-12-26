package com.aha00a.controllers

import anorm.SQL
import com.aha00a.tests.TestApplication
import com.aha00a.tests.TestSchema
import logics.SessionLogic
import models.WikiActors
import models.tables.Page
import models.tables.Site
import models.tables.UserApiKey
import org.apache.pekko.actor.ActorSystem
import org.jsoup.Jsoup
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
import play.api.mvc.Result
import play.api.test.CSRFTokenHelper._
import play.api.test.FakeRequest
import play.api.test.Helpers._

import scala.concurrent.Future
import scala.jdk.CollectionConverters._

/**
 * A page's text runs as a script in a reader's browser only where someone the site names put it.
 *
 * The site here is open the way five real ones are: anyone may read, and anyone with an account may
 * write any page (an `All`/`Login` row with Create). Until 2026-12-01 that meant anyone with a
 * Google account could put a script on every page they could write -- through the three
 * constructs that are there to put HTML out as written, `[[Html]]`, `#!Html` and `#!Markdown`, and
 * through a dozen places that put a page's text out as markup though nothing asked for HTML.
 *
 * The three constructs stay. Who may add one is decided when a page is saved (RawHtml): an
 * account a row names by address or by domain, a site admin, or the instance's admin. Anyone else
 * may still edit a page that has some, around it. The other places now put the text out as text.
 *
 * Each payload calls a function of its own (`pwnN()`), so a failure names the way it got through.
 */
class RawHtmlSpec extends PlaySpec with GuiceOneAppPerSuite with BeforeAndAfterAll {

  private val dbName = TestApplication.randomDbName("raw_html")
  private val actorSystem = ActorSystem(s"$dbName-actors")
  private val host = "open.test"
  private implicit val site: Site = Site(71, "OpenWiki", "OpenWiki", host)

  override def fakeApplication(): Application =
    GuiceApplicationBuilder()
      // A #!Map block draws an error box without the two keys; its address is in GeocodeCache, so
      // nothing is asked of Google.
      .configure(TestApplication.baseConfiguration(dbName) ++ Map(
        "AhaWiki.google.credentials.api.Geocoding.key" -> "spec-only",
        "AhaWiki.google.credentials.api.MapsJavaScriptAPI.key" -> "spec-only",
      ))
      .overrides(
        bind[SyncCacheApi].toInstance(new TestApplication.TestSyncCacheApi),
        bind[WikiActors].toInstance(WikiActors(actorSystem.deadLetters, actorSystem.deadLetters)),
      )
      .build()

  private def db: Database = app.injector.instanceOf[Database]

  // The owner's page: HTML in all three forms, among words.
  private val ownersHtml =
    """before
      |[[Html(<b class="owner">owner</b>)]]
      |[[[#!Html
      |<i class="ownerBlock">block</i>
      |]]]
      |[[[#!Markdown
      |*md* and <u class="ownerMarkdown">u</u>
      |]]]
      |after""".stripMargin

  private val users = Seq(
    (1, "admin", "admin@example.com"), // the instance's admin: the first User row
    (72, "stranger", "stranger@example.com"),
    (73, "named", "named@example.com"),
    (74, "member", "member@team.test"),
    (75, "siteadmin", "siteadmin@example.com"),
  )
  private val keys = scala.collection.mutable.Map[String, String]()

  override def beforeAll(): Unit = {
    super.beforeAll()
    db.withConnection { implicit connection =>
      TestSchema.createAll()
      (Seq(
        s"INSERT INTO Site (seq, name, abbr, mainDomain) VALUES (71, 'OpenWiki', 'OpenWiki', '$host')",
        s"INSERT INTO SiteDomain (site, domain) VALUES (71, '$host')",
        // Everyone reads; anyone logged in writes; one address and one domain are named.
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (71, '', 'All', '', 'All', 1)",
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (71, '', 'All', '', 'Login', 4)",
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (71, '', 'All', 'named@example.com', 'Exact', 4)",
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (71, '', 'All', '@team.test', 'Domain', 4)",
        // The admin may delete and rename, for the screens that do.
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (71, '', 'All', 'admin@example.com', 'Exact', 255)",
        "INSERT INTO GeocodeCache (address, lat, lng) VALUES ('Somewhere 1', 37.55, 126.92)",
      ) ++ users.flatMap { case (seq, nickname, email) => Seq(
        s"INSERT INTO `User` (seq, nickname) VALUES ($seq, '$nickname')",
        s"INSERT INTO UserEmail (`user`, email, isPrimary) VALUES ($seq, '$email', TRUE)",
      )} :+ "INSERT INTO SiteAdmin (site, `user`) VALUES (71, 75)").foreach(sql => SQL(sql).execute())
      users.foreach { case (seq, nickname, _) => keys(nickname) = UserApiKey.insert(seq, s"$nickname key").rawKey }
    }
    put("OwnersHtml", ownersHtml)
    put("Plain", "plain text")
    // Here, before any page is drawn: the list of page names a map and a month ask is kept once drawn.
    put("javascript:pwn41()", "a page with a name like an address")
    put("2026-10-01", s"a day\n$ownersLine")
    TestApplication.resetMemoryCaches()
  }

  override def afterAll(): Unit = {
    TestApplication.resetMemoryCaches()
    actorSystem.terminate()
    super.afterAll()
  }

  /** A page as if saved by the instance's admin, straight into the tables. */
  private def put(name: String, content: String): Unit = db.withConnection { implicit connection =>
    SQL("DELETE FROM PageMeta WHERE site = 71 AND name = {name}").on("name" -> name).execute()
    SQL("DELETE FROM Page WHERE site = 71 AND name = {name}").on("name" -> name).execute()
    SQL("INSERT INTO Page (site, name, revision, dateTime, `user`, remoteAddress, comment, content) VALUES (71, {name}, 1, NOW(), 1, '127.0.0.1', '', {content})")
      .on("name" -> name, "content" -> content).execute()
    SQL("INSERT INTO PageMeta (site, name, revision) VALUES (71, {name}, 1)").on("name" -> name).execute()
  }

  private def latest(name: String): Option[Page] = db.withConnection { implicit connection => Page.selectLastRevision(name) }

  private def at(method: String, url: String): FakeRequest[AnyContentAsEmpty.type] = FakeRequest(method, url).withHeaders(HOST -> host)

  private def as(nickname: String)(method: String, url: String): FakeRequest[AnyContentAsEmpty.type] = {
    val seq = users.find(_._2 == nickname).map(_._1).get
    at(method, url).withSession(SessionLogic.sessionKeySeq -> seq.toString, SessionLogic.sessionKeyNickname -> nickname)
  }

  /** A save through the page API, over whatever revision the page is at. */
  private def apiSave(nickname: String, name: String, text: String): Future[Result] = {
    val revision = latest(name).map(_.revision).getOrElse(0L)
    route(app, at(POST, s"/api/v1/page/$name").withHeaders(AUTHORIZATION -> s"Bearer ${keys(nickname)}")
      .withJsonBody(Json.obj("revision" -> revision, "text" -> text, "comment" -> "test"))).get
  }

  /** A save from the editor, over whatever revision the page is at. */
  private def webSave(nickname: String, name: String, text: String): Future[Result] = {
    val revision = latest(name).map(_.revision).getOrElse(0L)
    route(app, as(nickname)(POST, s"/w/$name").withFormUrlEncodedBody("revision" -> revision.toString, "text" -> text, "comment" -> "test")).get
  }

  /**
   * Where `html` would run one of the payloads: a handler or a script that calls `pwn`, or a link,
   * frame or form that goes to a `javascript:` address calling it, as a browser reads the address.
   * The page around a page has scripts and a `javascript:` link of its own; they do not call `pwn`.
   * A script of data -- the page's JSON-LD, which quotes its text -- runs nothing; a template in a
   * `text/html` script -- a map's info window -- is HTML a script puts on the page, so it is read too.
   */
  private def live(html: String): Seq[String] =
    Jsoup.parse(html).getAllElements.asScala.toSeq.flatMap { element =>
      val handlers = element.attributes.asScala.toSeq
        .filter(a => a.getKey.toLowerCase.startsWith("on") && a.getValue.contains("pwn"))
        .map(a => s"<${element.tagName} ${a.getKey}=${a.getValue}>")
      val scriptType = element.attr("type").trim.toLowerCase
      val script =
        if (element.tagName != "script") Nil
        else if (scriptType == "text/html") live(element.data).map("template " + _)
        // A script that is a payload, not one of the engine's that quotes a page's text as a string.
        else if (Set("", "text/javascript", "module").contains(scriptType) && element.data.trim.matches("""pwn\d+\(\);?""")) Seq(s"<script>${element.data.trim}")
        else Nil
      val addresses = Seq("href", "src", "action", "formaction").filter(element.hasAttr).map(element.attr)
        .filter(v => v.contains("pwn") && v.replaceAll("[\\t\\n\\r]", "").dropWhile(_ <= ' ').toLowerCase.startsWith("javascript:"))
        .map(v => s"<${element.tagName} -> $v>")
      handlers ++ script ++ addresses
    }

  private def view(name: String): String = contentAsString(route(app, at(GET, s"/w/$name")).get)

  "a page of the owner's" should {
    "keep its HTML, in all three forms" in {
      val document = Jsoup.parse(view("OwnersHtml"))
      document.select("b.owner").size mustBe 1
      document.select("i.ownerBlock").size mustBe 1
      document.select("u.ownerMarkdown").size mustBe 1
    }
  }

  private lazy val ownersLine = "[[Html(<b class=\"owner\">of the `owner`</b>)]]"

  // Drawn by itself, a part of a page puts out as HTML only what the page puts out as such
  // (RawHtml.PartOf). HostileTextSpec has the pages that put out none and would, in part.
  "a part of a page of the owner's" should {
    "keep its HTML: a section another page includes, a day in its month, lines open in the editor" in {
      put("OwnersSection", s"= T\n== A\n$ownersLine\n== B\nx")
      put("IncludesSection", "[[Include(OwnersSection#A)]]")
      put("OwnersMonth", "[[InlineDays(2026-10)]]")
      TestApplication.resetMemoryCaches()
      Jsoup.parse(view("IncludesSection")).select("b.owner").size mustBe 1
      Jsoup.parse(view("OwnersMonth")).select("b.owner").size mustBe 1

      def previewOfLine3(text: String): String = contentAsString(route(app, as("admin")(POST, "/preview")
        .withFormUrlEncodedBody("name" -> "OwnersSection", "text" -> text, "lineStart" -> "3", "lineEnd" -> "4").withCSRFToken).get)
      Jsoup.parse(previewOfLine3(ownersLine)).select("b.owner").size mustBe 1
      Jsoup.parse(previewOfLine3(s"$ownersLine [[Html(<i class=\"new\">new</i>)]]")).select("b.owner, i.new").size mustBe 2
    }
  }

  "a save by an account no row names" should {
    // Each the whole new text of the page `Plain`.
    val additions = Seq(
      "[[Html]]" -> "plain text\n[[Html(<img src=x onerror=pwn1()>)]]",
      "#!Html" -> "plain text\n[[[#!Html\n<img src=x onerror=pwn2()>\n]]]",
      "#!Markdown" -> "plain text\n[[[#!Markdown\n<img src=x onerror=pwn3()>\n]]]",
      // The same macro, assembled out of two variables after the text was read.
      "[[Html]] from variables" -> "#!var a [[Ht\n#!var b ml(<img src=x onerror=pwn4()>)]]\nplain text\n{{a}}{{b}}",
      // A block drawn through #!Html without the words `#!Html`.
      "#!Html through a preview" -> "plain text\n[[[#!WikiSyntaxPreview Html\n<img src=x onerror=pwn5()>\n]]]",
      // Inside blocks that draw what they hold.
      "[[Html]] in a quote" -> "plain text\n[[[#!Quote\n[[Html(<img src=x onerror=pwn6()>)]]\n]]]",
      "[[Html]] in a table" -> "plain text\n[[[#!Table tsv\n[[Html(<img src=x onerror=pwn7()>)]]\tb\n]]]",
      "[[Html]] in a paper" -> "plain text\n[[[#!Paper\nbody [[Html(<img src=x onerror=pwn8()>)]]\n]]]",
      // Control characters are taken out of what is saved (PageLogic.withoutControlCharacters), and
      // each of these is one of the three without its own.
      "[[Html]] behind a control character" -> "plain text\n[[Ht\u0001ml(<img src=x onerror=pwn90()>)]]",
      "#!Html behind a control character" -> "plain text\n[[[#!Ht\u007fml\n<img src=x onerror=pwn91()>\n]]]",
      "#!Markdown behind a control character" -> "plain text\n[[\u001d[#!Markdown\n<img src=x onerror=pwn92()>\n]]]",
    )

    for ((label, text) <- additions) {
      s"be refused, through the API, when it adds $label" in {
        val result = apiSave("stranger", "Plain", text)
        status(result) mustBe FORBIDDEN
        contentAsString(result) must include("Not saved")
        latest("Plain").map(_.content) mustBe Some("plain text")
      }
    }

    "go through when it only looks like one: variables that are not directives, a macro in a code span" in {
      status(apiSave("stranger", "Plain", "plain text\n#!var a [[Ht\n{{a}}ml(x)]] and `[[Html(<b>x</b>)]]`")) mustBe OK
      put("Plain", "plain text")
    }

    "be refused from the editor too, and say why" in {
      for (macroName <- Seq("Html", "Ht\u0001ml")) {
        val result = webSave("stranger", "Plain", s"plain text\n[[$macroName(<img src=x onerror=pwn9()>)]]")
        status(result) mustBe FORBIDDEN
        contentAsString(result) must include("[[Html]]")
        latest("Plain").map(_.content) mustBe Some("plain text")
      }
    }

    "be refused when it makes a page that has some" in {
      status(apiSave("stranger", "NewPage", "[[Html(<img src=x onerror=pwn10()>)]]")) mustBe FORBIDDEN
      latest("NewPage") mustBe None
    }

    "be refused from the diary" in {
      for (macroName <- Seq("Html", "Ht\u0001ml")) {
        val result = route(app, as("stranger")(POST, "/diary").withFormUrlEncodedBody("q" -> s"[[$macroName(<img src=x onerror=pwn11()>)]]")).get
        status(result) mustBe SEE_OTHER
        latest(java.time.LocalDate.now().toString) mustBe None
      }
    }

    "go through when it changes the words around the owner's HTML, moves it, or takes it out" in {
      val words = ownersHtml.replace("before", "before, edited")
      status(apiSave("stranger", "OwnersHtml", words)) mustBe OK
      val moved = words.replace("[[Html(<b class=\"owner\">owner</b>)]]\n", "") + "\n[[Html(<b class=\"owner\">owner</b>)]]"
      status(apiSave("stranger", "OwnersHtml", moved)) mustBe OK
      val taken = moved.replace("\n[[Html(<b class=\"owner\">owner</b>)]]", "")
      status(apiSave("stranger", "OwnersHtml", taken)) mustBe OK
      // And once taken out, it is new again.
      status(apiSave("stranger", "OwnersHtml", moved)) mustBe FORBIDDEN
      put("OwnersHtml", ownersHtml)
    }

    "be refused when it changes the owner's HTML, or copies it" in {
      status(apiSave("stranger", "OwnersHtml", ownersHtml.replace("<b class=\"owner\">", "<b class=\"owner\" onclick=\"pwn12()\">"))) mustBe FORBIDDEN
      status(apiSave("stranger", "OwnersHtml", ownersHtml + "\n[[Html(<b class=\"owner\">owner</b>)]]")) mustBe FORBIDDEN
      latest("OwnersHtml").map(_.content) mustBe Some(ownersHtml)
    }

    "change nothing when all it adds is a control character" in {
      status(apiSave("stranger", "Plain", "plain\u001d text")) mustBe BAD_REQUEST
      status(webSave("stranger", "Plain", "plain text\u0008")) mustBe BAD_REQUEST
      latest("Plain").map(_.revision) mustBe Some(1)
    }

    "go through when it includes the owner's page: that HTML is the owner's" in {
      status(apiSave("stranger", "Plain", "plain text\n[[Include(OwnersHtml)]]")) mustBe OK
      put("Plain", "plain text")
    }
  }

  "a save by an account the site names, or by an admin" should {
    "go through with HTML in it" in {
      for (nickname <- Seq("named", "member", "siteadmin", "admin")) {
        withClue(nickname) {
          status(apiSave(nickname, "Plain", s"plain text\n[[Html(<b class=\"$nickname\">by $nickname</b>)]]")) mustBe OK
          put("Plain", "plain text")
        }
      }
      status(webSave("named", "Plain", "plain text\n[[[#!Html\n<i>named</i>\n]]]")) mustBe OK
      put("Plain", "plain text")
    }
  }

  "a Kanban card's text, drawn for the board" should {
    "show HTML as text: the board cannot tell whose text it was sent" in {
      for (text <- Seq("[[Html(<img src=x onerror=pwn13()>)]]", "[[[#!Html\n<img src=x onerror=pwn14()>\n]]]", "[[[#!Markdown\n<img src=x onerror=pwn15()>\n]]]")) {
        val result = route(app, as("named")(POST, "/api/renderAhaMark/Plain").withJsonBody(Json.obj("comment" -> text))).get
        status(result) mustBe OK
        val html = (Json.parse(contentAsString(result)) \ "html").as[String]
        withClue(text) {
          live(html) mustBe Nil
          html must include("&lt;img")
        }
      }
    }

    "still draw a page it includes as that page is" in {
      val result = route(app, as("named")(POST, "/api/renderAhaMark/Plain").withJsonBody(Json.obj("comment" -> "[[Include(OwnersHtml)]]"))).get
      Jsoup.parse((Json.parse(contentAsString(result)) \ "html").as[String]).select("b.owner").size mustBe 1
    }
  }

  "a page's text where nothing asks for HTML" should {
    // Each was markup on the page until 2026-12-01, for anyone who could write it.
    val texts = Seq(
      "an Info box" -> "[[Info(<img src=x onerror=pwn21()>)]]",
      "an Error box" -> "[[Error(<img src=x onerror=pwn22()>)]]",
      "a Success box" -> "[[Success(<img src=x onerror=pwn23()>)]]",
      "a macro that is none" -> "[[NoSuchMacro(<img src=x onerror=pwn24()>)]]",
      "a block whose interpreter is none" -> "[[[#!NoSuchInterpreter\n<img src=x onerror=pwn25()>\n]]]",
      "an Include of a page that is none" -> "[[Include(<img src=x onerror=pwn26()>)]]",
      "a Period it cannot read" -> "[[Period(<img src=x onerror=pwn27()>)]]",
      "a formula" -> "[[[#!Math\n<img src=x onerror=pwn28()>\n]]]",
      "a Mermaid diagram" -> "[[[#!Mermaid\n<img src=x onerror=pwn29()>\n]]]",
      // No space may be in it -- the argument ends at one -- which `<svg/onload=...>` does without.
      "a Paper's class" -> "[[[#!Paper x\"><svg/onload=pwn30()>\nbody\n]]]",
      "a Slide deck's class" -> "[[[#!Slide x\"><svg/onload=pwn31()>\nbody\n]]]",
      "a Paper's header" -> "[[[#!Paper\n#!var topLeft <img src=x onerror=pwn32()>\nbody\n]]]",
      "a bare javascript: address" -> "see javascript://%0Apwn33()",
      "a javascript: link" -> "[javascript://%0Apwn34() click]",
      "a javascript: link behind a control character" -> "[\u0001javascript://%0Apwn35()]",
      "a javascript: link with a tab in its scheme" -> "[java\tscript://%0Apwn36() click]",
      // A key written out in full is taken as it is, and the error box quoted it; the tests have
      // no S3 to sign with, as a server whose S3 fails has none.
      "an Attachment it cannot sign" -> "[[Attachment(Attachment/71/x<img src=x onerror=pwn37()>)]]",
    )

    for ((label, text) <- texts) {
      s"be text: $label" in {
        put("Payload", text)
        live(view("Payload")) mustBe Nil
      }
    }

    // A map's table and info windows. Its source is a link, a Name is a link to its page when one
    // has the name, a cell that starts with an address links each word, and the first and last
    // day page that links to a place are shown -- any page whose name holds a date counts as one.
    "be text in a map: its source, a Name, a cell of addresses, a day page" in {
      db.withConnection { implicit connection =>
        SQL("INSERT INTO CalculatedLink (site, src, dst, alias) VALUES (71, {src}, {dst}, '')")
          .on("src" -> "2099-12-31<img src=x onerror=pwn42()>", "dst" -> "javascript:pwn41()").execute()
      }
      // The source is a link only with a sheet name after it.
      put("MapPage", "#!Map javascript:pwn43() Sheet1\nName\tAddress\tScore\tLinks\njavascript:pwn41()\tSomewhere 1\t5\thttps://example.com javascript:pwn44()")
      val html = view("MapPage")
      html must include("interpreterMap")
      live(html) mustBe Nil
      // The Name is the page's link, so the map knew the page: a Name with no page is text either way.
      // Its address is the page's, a path: the colon is written as it is (PageNameUrl), after /w/.
      Jsoup.parse(html).select("a[href=\"/w/javascript:pwn41()\"]").size must be > 0
    }
  }

  "the screens around a page" should {
    "link to the page, not to its name, in the history" in {
      put("javascript:pwn45()", "a page with a name like an address")
      live(contentAsString(route(app, at(GET, "/w/javascript:pwn45()?action=history")).get)) mustBe Nil
    }

    // Not a script anyone could run, but a name ending in `\` made the screen's own one a syntax
    // error: the delete screen lost its confirm.
    "write the page's address into the delete and rename screens' scripts as a string" in {
      put("Back\\", "a page whose name ends in a backslash")
      for (action <- Seq("delete", "rename")) {
        withClue(action) {
          // The screens carry a form with a CSRF token, which the tests' application does not make.
          contentAsString(route(app, as("admin")(GET, s"/w/Back%5C?action=$action").withCSRFToken).get) must include("location.href = \"/w/Back%5C\"")
        }
      }
    }
  }
}
