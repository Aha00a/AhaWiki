package com.aha00a.controllers

import anorm.SQL
import com.aha00a.tests.TestApplication
import com.aha00a.tests.TestSchema
import logics.SessionLogic
import models.WikiActors
import org.apache.pekko.actor.ActorSystem
import org.jsoup.Jsoup
import org.jsoup.nodes.Document
import org.scalatest.BeforeAndAfterAll
import org.scalatestplus.play.PlaySpec
import org.scalatestplus.play.guice.GuiceOneAppPerSuite
import play.api.Application
import play.api.cache.SyncCacheApi
import play.api.db.Database
import play.api.inject.bind
import play.api.inject.guice.GuiceApplicationBuilder
import play.api.libs.json.Json
import play.api.test.CSRFTokenHelper._
import play.api.test.FakeRequest
import play.api.test.Helpers._

import scala.jdk.CollectionConverters._

/**
 * What each Edit button of a page opens: every link of a drawn page followed to the edit screen, and
 * the text the editor starts with there. It has to be the section, or the block, the button is on.
 *
 * Until 2026-12-27 a section ended at the first line like a heading, also when that line stood in a
 * block, so the button of a section with an example in it opened the section up to there. And a text
 * drawn inside a page -- a quote, a fold, an example, a block of a day on its month's page -- counted
 * its lines from its own first one, so a heading in it opened whatever stood on those lines of the page.
 *
 * The site has a seq and host of its own, because the memory caches are shared by every spec in the
 * JVM and keyed by site.
 */
class SectionEditSpec extends PlaySpec with GuiceOneAppPerSuite with BeforeAndAfterAll {
  private val dbName = TestApplication.randomDbName("section_edit")
  private val actorSystem = ActorSystem(s"$dbName-actors")
  private val host = "section-edit.test"

  override def fakeApplication(): Application =
    GuiceApplicationBuilder()
      .configure(TestApplication.baseConfiguration(dbName))
      .overrides(
        bind[SyncCacheApi].toInstance(new TestApplication.TestSyncCacheApi),
        // A view now and then sends its page off to be recalculated; nothing here needs that done.
        bind[WikiActors].toInstance(WikiActors(actorSystem.deadLetters, actorSystem.deadLetters)),
      )
      .build()

  // Both with a line that says something of the page: the edit screen counts from the one after it.
  private val examples =
    """#!var note x
      |= Examples
      |What a block looks like.
      |== Text
      |[[[#!Text
      |== an example's line
      |]]]
      |After the example.
      |== Span
      |A `[[[` begins one.
      |=== Under
      |Words under it.
      |== Bare
      |A `]]]` ends one.
      |[[[
      |= a bare block's line
      |]]]""".stripMargin

  private val blocks =
    """#!var note x
      |= Blocks
      |[[[#!Quote
      |Words before.
      |== Quoted
      |A quote's words.
      |== Quoted Too
      |More of them.
      |]]]
      |[[[
      |#!Fold Press
      |== Folded
      |A fold's words.
      |]]]
      |[[[#!WikiSyntaxPreview
      |== Shown
      |An example's words.
      |]]]
      |[[[#!WikiSyntaxPreview Quote
      |== Shown Quoted
      |A quoted example's words.
      |]]]
      |[[[#!Paper
      |== Sheet One
      |One.
      |----
      |== Sheet Two
      |Two.
      |]]]
      |[[[#!Slide
      |== A Slide
      |Shown.
      |???
      |== Notes
      |Said.
      |]]]
      |== After
      |The page's words.""".stripMargin

  private val including = "= Including\n[[Include(Blocks)]]\n[[Include(Examples#Span)]]\n[[Include(Examples#Bare)]]\n== After\nIts own words."

  private val daysOfMarch = Seq(
    "2026-03-04" ->
      """#!var note x
        |[[DayHeader]]
        |Ate out.
        |== Evening
        |[[[#!Quote
        |== Said
        |Words.
        |]]]
        |== Night
        |Went home.
        |[[[#!Text
        |the last line of the day
        |]]]""".stripMargin,
    "2026-03-05" -> "= [2026-03]-05 Thu\n== Morning\nGot up.",
    "2026-03-06" -> "[[DayHeader]]",
  )

  override def beforeAll(): Unit = {
    super.beforeAll()
    app.injector.instanceOf[Database].withConnection { implicit connection =>
      TestSchema.createAll()
      Seq(
        s"INSERT INTO Site (seq, name, abbr, mainDomain) VALUES (84, 'SectionEdit', 'SectionEdit', '$host')",
        s"INSERT INTO SiteDomain (site, domain) VALUES (84, '$host')",
        "INSERT INTO `User` (seq, nickname) VALUES (84, 'editor')",
        "INSERT INTO UserEmail (`user`, email, isPrimary) VALUES (84, 'editor@example.com', TRUE)",
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (84, '', 'All', '', 'All', 1)",
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (84, '', 'All', 'editor@example.com', 'Exact', 4)",
        // What brings the sections the engine writes under a page.
        "INSERT INTO CalculatedLink (site, src, dst, alias) VALUES (84, 'Including', 'Examples', '')",
      ).foreach(sql => SQL(sql).execute())
      (Seq(
        ("Examples", 3, examples),
        ("Blocks", 5, blocks),
        ("Including", 1, including),
        ("Including", 2, including + "\nMore words."),
        ("Table", 1, "= Table\n[[[#!Table tsv\nA\t== In a Cell\n]]]"),
        ("Index", 1, "= Index\n[[TitleIndex]]\n== After\nWords."),
        ("Sentence", 1, "\n#!read all\n== One\nA sentence with [[[#!Text\n== an example's line\n]]] in it.\n== Two\nMore words."),
        (".footer", 1, "== Colophon\n[[[#!Text\nwords\n]]]"),
      ) ++ daysOfMarch.map { case (day, text) => (day, 7, text) }).foreach { case (name, revision, text) =>
        SQL("INSERT INTO Page (site, name, revision, dateTime, `user`, remoteAddress, comment, content) VALUES (84, {name}, {revision}, NOW(), 84, '127.0.0.1', '', {text})")
          .on("name" -> name, "revision" -> revision, "text" -> text).execute()
      }
      SQL("INSERT INTO PageMeta (site, name, revision, dateUpdated) SELECT site, name, MAX(revision), NOW() FROM Page GROUP BY site, name").execute()
    }
    TestApplication.resetMemoryCaches()
  }

  override def afterAll(): Unit = {
    TestApplication.resetMemoryCaches()
    actorSystem.terminate()
    super.afterAll()
  }

  private def get(address: String): Document =
    Jsoup.parse(contentAsString(route(app, FakeRequest(GET, address)
      .withHeaders(HOST -> host, ACCEPT_LANGUAGE -> "en-US")
      .withSession(SessionLogic.sessionKeySeq -> "84", SessionLogic.sessionKeyNickname -> "editor").withCSRFToken).get))

  /** What an Edit button is on: a section, said by its heading's words, or a block, by its `#!` word. `says` is what it says when pointed at. */
  private case class Button(on: String, link: String, says: String) {
    private lazy val screen: Document = get(link)
    lazy val opens: String = screen.selectFirst("textarea[name=text]").wholeText
    /** The lines the button says it opens, and those the screen says are open, if it says that only some are. */
    def linesSaid: (Option[String], Option[String]) = (linesIn(says), linesIn(screen.select(".flashMessage.warning").text))
    private def linesIn(words: String): Option[String] = """L\d+-L\d+""".r.findFirstIn(words)
    def page: String = link.stripPrefix("/w/").takeWhile(_ != '?')
    def revision: Int = """[?&]revision=(\d+)""".r.findFirstMatchIn(link).get.group(1).toInt
  }

  private def buttons(address: String): Seq[Button] = get(address).select("[data-edit-link]").asScala.toSeq.map { wrapper =>
    val heading = Option(wrapper.selectFirst(".InterpreterRenderContent")).flatMap(_.children.asScala.headOption).filter(_.tagName.matches("h[1-6]"))
    Button(
      heading.map { h => h.select(".headingNumber").remove(); h.text }.getOrElse("#!" + (wrapper.classNames.asScala.toSet - "InterpreterRenderMetaWrapper").mkString(" ")),
      wrapper.attr("data-edit-link"),
      wrapper.attr("data-edit-title"),
    )
  }

  private def opened(address: String): Seq[(String, String)] = buttons(address).map(button => button.on -> button.opens)

  private def lines(of: String, from: String, to: String): String = {
    val all = of.split("\n").toSeq
    val start = all.indexOf(from)
    all.slice(start, all.indexOf(to, start) + 1).mkString("\n")
  }

  private val ofBlocks: Seq[(String, String)] = Seq(
    "#!Quote" -> lines(blocks, "[[[#!Quote", "]]]"),
    "Quoted" -> "== Quoted\nA quote's words.",
    "Quoted Too" -> "== Quoted Too\nMore of them.",
    "#!Fold" -> lines(blocks, "[[[", "]]]"),
    "Folded" -> "== Folded\nA fold's words.",
    "#!WikiSyntaxPreview" -> lines(blocks, "[[[#!WikiSyntaxPreview", "]]]"),
    "Shown" -> "== Shown\nAn example's words.",
    "#!WikiSyntaxPreview" -> lines(blocks, "[[[#!WikiSyntaxPreview Quote", "]]]"),
    "Shown Quoted" -> "== Shown Quoted\nA quoted example's words.",
    "#!Paper" -> lines(blocks, "[[[#!Paper", "]]]"),
    "Sheet One" -> "== Sheet One\nOne.",
    "Sheet Two" -> "== Sheet Two\nTwo.",
    "#!Slide" -> lines(blocks, "[[[#!Slide", "]]]"),
    "A Slide" -> "== A Slide\nShown.",
    "Notes" -> "== Notes\nSaid.",
    "After" -> "== After\nThe page's words.",
  )
  private val span = "Span" -> "== Span\nA `[[[` begins one.\n=== Under\nWords under it."
  private val under = "Under" -> "=== Under\nWords under it."
  private val bare = "Bare" -> "== Bare\nA `]]]` ends one.\n[[[\n= a bare block's line\n]]]"
  private val bareBlock = "#!Text" -> "[[[\n= a bare block's line\n]]]"

  "an Edit button" should {
    // The title's opens the page whole, with the lines above it that say who may read it and the like.
    "open its section whole, whatever is written in the section's blocks" in {
      opened("/w/Examples") mustBe Seq(
        "Examples" -> examples,
        "Text" -> "== Text\n[[[#!Text\n== an example's line\n]]]\nAfter the example.",
        "#!Text" -> "[[[#!Text\n== an example's line\n]]]",
        span, under, bare, bareBlock,
      )
    }

    "open the section a block has a heading of, and the block" in {
      opened("/w/Blocks").tail mustBe ofBlocks
    }

    "open whole lines, when a block stands in the middle of one, and count from where the page's text begins" in {
      opened("/w/Sentence") mustBe Seq(
        "One" -> "== One\nA sentence with [[[#!Text\n== an example's line\n]]] in it.",
        "#!Text" -> "A sentence with [[[#!Text\n== an example's line\n]]] in it.",
        "Two" -> "== Two\nMore words.",
      )
    }

    // An included page's title opens its section, which begins at the title: a line above it is not in it.
    "open the page a section or a block is included from" in {
      opened("/w/Including").tail mustBe
        ("Blocks" -> blocks.stripPrefix("#!var note x\n")) +: ofBlocks ++: Seq(span, under, bare, bareBlock, "After" -> "== After\nIts own words.\nMore words.")
    }

    "open the day a section or a block of a month's page is of" in {
      val (_, wednesday) +: (_, thursday) +: (_, friday) +: _ = daysOfMarch
      opened("/w/2026-03").tail mustBe Seq(
        "2026-03-06 Fri" -> friday,
        "2026-03-05 Thu" -> thursday,
        "Morning" -> "== Morning\nGot up.",
        "2026-03-04 Wed" -> wednesday.stripPrefix("#!var note x\n"),
        "Evening" -> "== Evening\n[[[#!Quote\n== Said\nWords.\n]]]",
        "#!Quote" -> "[[[#!Quote\n== Said\nWords.\n]]]",
        "Said" -> "== Said\nWords.",
        "Night" -> "== Night\nWent home.\n[[[#!Text\nthe last line of the day\n]]]",
        "#!Text" -> "[[[#!Text\nthe last line of the day\n]]]",
      )
    }

    // The screen's last line was one too many until 2026-12-27.
    "say the lines the edit screen says" in {
      Seq("/w/Examples", "/w/Blocks", "/w/Sentence", "/w/Including", "/w/2026-03").foreach { address =>
        val said = buttons(address).tail.map(button => button.on -> button.linesSaid)
        said must not be empty
        said.foreach { case (on, (button, screen)) => (address, on, screen) mustBe (address, on, button) }
      }
      buttons("/w/Sentence").map(_.linesSaid._1) mustBe Seq(Some("L1-L4"), Some("L2-L4"), Some("L5-L6"))
    }

    "open the revision that is drawn: the one asked for of the page, the last of one it includes" in {
      def revisions(address: String): Seq[(String, Int)] = buttons(address).map(button => button.page -> button.revision).distinct
      revisions("/w/Including") mustBe Seq("Including" -> 2, "Blocks" -> 5, "Examples" -> 3)
      revisions("/w/Including?revision=1") mustBe Seq("Including" -> 1, "Blocks" -> 5, "Examples" -> 3)
      revisions("/w/2026-03") mustBe Seq("2026-03" -> 0, "2026-03-06" -> 7, "2026-03-05" -> 7, "2026-03-04" -> 7)
    }
  }

  "what is on no line of a page" should {
    "have no Edit button: a heading in a table's cell, those a macro makes, the footer, a card's comment" in {
      buttons("/w/Table").map(_.on) mustBe Seq("Table", "#!Table")
      buttons("/w/Index").map(_.on) mustBe Seq("Index", "After")
      get("/w/Index").select("#footer h2, .footer h2, footer h2").text must include("Colophon")
      val comment = route(app, FakeRequest(POST, "/api/renderAhaMark/Examples").withHeaders(HOST -> host)
        .withJsonBody(Json.obj("comment" -> "== A comment\n[[[#!Text\nwords\n]]]"))).get
      contentAsString(comment) must include("A comment")
      contentAsString(comment) must not include "data-edit-link"
    }
  }
}
