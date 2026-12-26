package com.aha00a.controllers

import anorm._
import com.aha00a.tests.TestApplication
import com.aha00a.tests.TestSchema
import logics.AhaWikiCache
import logics.ApplicationConf
import logics.SessionLogic
import logics.wikis.ExtractConvertInjectMacro
import logics.wikis.RenderLimit
import logics.wikis.RenderingMode
import logics.wikis.RenderingMode.RenderingMode
import logics.wikis.interpreters.Interpreters
import models.ContextWikiPage
import models.PageContent
import models.RequestWrapper
import models.WikiActors
import models.tables.CalculatedLink
import models.tables.CalculatedSchemaOrg
import models.tables.PageMeta
import models.tables.SearchResult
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
import play.api.mvc.Request
import play.api.test.CSRFTokenHelper._
import play.api.test.FakeRequest
import play.api.test.Helpers._
import services.ServicePageCalculator

import java.lang.management.ManagementFactory
import java.time.LocalDateTime
import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.CountDownLatch
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicInteger
import scala.concurrent.duration._
import scala.jdk.CollectionConverters._

/**
 * What a stranger writes, and how long the server is kept by it: no longer than one page may take
 * (RenderLimit), and it is still there afterwards.
 *
 * A preview draws what anyone sends, and until 2026-12-26 nothing but the text said when to stop. A
 * page of a day that showed its own month ended the process at every view; 420 characters of
 * Markdown kept a thread for good. Those are here by name, but most of what was found was found by
 * trying everything: every macro and every block, from the engine's own lists, with each of some
 * hundred short texts written thousands of times. So this spec tries them too, and a new macro is
 * tried without being named here.
 *
 * A drawing that is given up is not what is looked for: it is one that does not stop when it should.
 */
class RenderLimitSpec extends PlaySpec with GuiceOneAppPerSuite with BeforeAndAfterAll {
  private val dbName = TestApplication.randomDbName("render_limit")
  private val actorSystem = ActorSystem(s"$dbName-actors")
  private val wikiActors = WikiActors(actorSystem.deadLetters, actorSystem.deadLetters)
  private val host = "render-limit.test"
  private implicit val site: Site = Site(95, "RenderLimit", "RenderLimit", host)

  override def fakeApplication(): Application =
    GuiceApplicationBuilder()
      .configure(TestApplication.baseConfiguration(dbName) ++ Map(
        // A #!Map draws an error box without them.
        "AhaWiki.google.credentials.api.Geocoding.key" -> "spec-only",
        "AhaWiki.google.credentials.api.MapsJavaScriptAPI.key" -> "spec-only",
      ))
      .overrides(
        bind[SyncCacheApi].toInstance(new TestApplication.TestSyncCacheApi),
        bind[WikiActors].toInstance(wikiActors),
      ).build()

  private def db: Database = app.injector.instanceOf[Database]
  private var strangersKey = ""

  // Anyone may read, and anyone with an account may write.
  override def beforeAll(): Unit = {
    super.beforeAll()
    db.withConnection { implicit connection =>
      TestSchema.createAll()
      Seq(
        s"INSERT INTO Site (seq, name, abbr, mainDomain) VALUES (95, 'RenderLimit', 'RenderLimit', '$host')",
        s"INSERT INTO SiteDomain (site, domain) VALUES (95, '$host')",
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (95, '', 'All', '', 'All', 1)",
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (95, '', 'All', '', 'Login', 4)",
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (95, '', 'All', 'admin@example.com', 'Exact', 255)",
        "INSERT INTO `User` (seq, nickname) VALUES (1, 'admin')", "INSERT INTO UserEmail (`user`, email, isPrimary) VALUES (1, 'admin@example.com', TRUE)",
        "INSERT INTO `User` (seq, nickname) VALUES (94, 'stranger')", "INSERT INTO UserEmail (`user`, email, isPrimary) VALUES (94, 'stranger@example.com', TRUE)",
      ).foreach(sql => SQL(sql).execute())
      strangersKey = UserApiKey.insert(94, "stranger key").rawKey
    }
    val months = (0 until 100).map(i => java.time.YearMonth.of(1900, 1).plusMonths(i))
    // All of them now: the list of pages is kept from the first drawing on.
    put(Seq(
      "Somewhere" -> "x",
      "Itself" -> "x [[Include(Itself)]] y",
      "2020-01-04" -> "= [2020-01]-04\nthe fourth\n[[InlineDays(2020-01)]]",
      "Failing" -> "[Before]\n[[[#!Table tsv 1\n\"a\tb\n]]]\n[After]\n[[[#!Schema Movie\ndirector\tSomebody\n]]]",
    ) ++
      (1 to 200).map(i => s"Chain$i" -> s"link $i\n[[[#!Quote\n[[Include(Chain${i + 1})]]\n]]]") ++
      months.map(month => s"$month-01" -> s"= [$month]-01\nin $month\n[[InlineDays(${month.plusMonths(1)})]]") ++
      (1 to 9).map(i => s"Ten$i" -> s"[[Include(Ten${i + 1})]]" * 10) :+
      ("Ten10" -> "x" * 1000): _*)
  }

  override def afterAll(): Unit = {
    TestApplication.resetMemoryCaches()
    actorSystem.terminate()
    super.afterAll()
  }

  private def put(pages: (String, String)*): Unit = db.withConnection { implicit connection =>
    pages.foreach { case (name, text) =>
      SQL"INSERT INTO Page (site, name, revision, dateTime, `user`, remoteAddress, comment, content) VALUES (95, $name, 1, NOW(), 1, '127.0.0.1', '', $text)".execute()
      SQL"INSERT INTO PageMeta (site, name, revision, size, dateInserted) VALUES (95, $name, 1, 1, NOW())".execute()
    }
    TestApplication.resetMemoryCaches()
  }

  private def context(mode: RenderingMode): ContextWikiPage = {
    implicit val request: Request[Any] = FakeRequest(GET, "/w/Somewhere").withHeaders(HOST -> host)
      .withSession(SessionLogic.sessionKeySeq -> "1", SessionLogic.sessionKeyNickname -> "admin")
    implicit val requestWrapper: RequestWrapper = RequestWrapper()(request)
    implicit val database: Database = db
    implicit val actors: WikiActors = wikiActors
    implicit val applicationConf: ApplicationConf = app.injector.instanceOf[ApplicationConf]
    implicit val cache: AhaWikiCache = app.injector.instanceOf[AhaWikiCache]
    new ContextWikiPage(Seq("Somewhere"), mode)
  }

  private val clock = ManagementFactory.getThreadMXBean

  /** `f` on a thread of its own with the stack production's have, the processor's time it took, and Left when it broke or did not come back. */
  private def alone[A](f: => A): (FiniteDuration, Either[String, A]) = {
    @volatile var took = 0.seconds
    @volatile var outcome: Option[Either[String, A]] = None
    val thread = new Thread(null, () => {
      val start = clock.getCurrentThreadCpuTime
      val made = try Right(f) catch { case e: Throwable => Left(e.toString) }
      took = (clock.getCurrentThreadCpuTime - start).nanos
      outcome = Some(made)
    }, "a drawing", 1024 * 1024)
    thread.setDaemon(true)
    thread.start()
    thread.join(60000)
    (took, outcome.getOrElse(Left("still going: " + thread.getStackTrace.take(200).filter(_.getClassName.startsWith("logics.")).take(4).mkString(" < "))))
  }

  private val Short = RenderLimit.Default.copy(cpu = 100.millis, clock = 20.seconds)
  private val TooManyCharacters = s"it comes to more than ${RenderLimit.Default.characters} characters"
  private val NotDrawn = "NOT DRAWN: "

  private def draw(text: String, mode: RenderingMode = RenderingMode.Normal, limits: RenderLimit.Limits = RenderLimit.Default): String = {
    val wikiContext = context(mode)
    val (_, outcome) = alone(RenderLimit.under(limits)(Interpreters.toHtmlString(text)(wikiContext))(NotDrawn + _))
    outcome match {
      case Right(html) => html
      case Left(broke) => fail(s"$broke, at ${text.take(80)}")
    }
  }

  // One of each thing that opens, closes or parts something, in AhaMark, in a block's own language, in HTML
  // and in Markdown; an emoji is two of Java's characters, which a pattern reads otherwise than one.
  private val pieces: Seq[String] = Seq(
    "[", "[[", "[[[", "]", "`", "s``", "'''", "''a", "__", "~~a", "{{", "{{a", "}}", "<", "<a ", "<div a=\"", "= ", "a ", "(", ")", "|", "||", " ", "\t\t ", "-", "*", ">", "\\", "#", "#!",
    "http://a ", "http://", "://", "[a|", "[\"a", "[http://a ", "[[Html(", "[ ] ", " , ", "&", "\"", "a\uD83D\uDE00", "\uD83D\uDE00", "\uAC00 ", "/", ".", "%41", "1,", "1. ", "a=", "schema:a ", "->a", "$",
    "Mo-Fr ", "09:00-10:00 ", "Mo 09:00-10:00,", "2020-01-02\t", "a\tb\t", "x\t[[Br]]\t", "*a **b _c __d ", "_\n}*", "![", "](", "[]()",
    "\n", "= a\n", "----\n", " * a\n", "\ta\n", "a\tb\n", "|\n", "#!var a b\n", "[[Br]]\n", "[[[x]]]\n", "[[[#!Fold\nx\n]]]\n", "`a`\n", "[a]\n", "<div>\n", "</div>\n", "???\n", "> a\n", "* a\n* b\n", "a->b\n", "==== a\n",
    "where\ta\t=\tb\n", "show\ta\n", "- a\n", "```\n", "[a]: b\n", "    a\n", "<b>\n", "a\n\n", "sameAs\thttp://a\n", "openingHours\tMo-Su\n",
  )

  private val shapes: Seq[String => String] = Seq[String => String](
    p => p, p => s"[$p]", p => s"[$p|b]", p => s"[a|$p]", p => "[\"" + p + "\"]", p => s"[http://a $p]", p => s"[schema:$p]", p => s"`$p`", p => s"s``$p``", p => s"'''$p'''",
    p => s"== $p ==", p => s"== a == #$p", p => s" * $p", p => s"1$p", p => s"<div $p>", p => s"http://$p", p => s"{{$p}}", p => s"#!redirect $p", p => s"#!var a $p\n{{a}}",
    p => s"#!Table csv 1\n$p", p => s"#!Table tsv 1 1 $p\na\tb", p => s"#!Schema Movie\nname\t$p", p => s"#!Schema Movie\n$p\ta", p => s"#!Schema Restaurant\nopeningHours\t$p\naddress\t$p",
    p => s"#!Schema Movie\nimage\t$p\nduration\t$p\nsameAs\t$p\nstartDate\t$p", p => s"#!Query Movie\nwhere\tname\t=\t$p", p => s"#!Query Movie\nshow\t$p", p => s"#!Map\nName\tAddress\t$p\n$p\t$p\t$p",
    p => s"#!Slide keynote\n#!class cards flow stats big\n$p",
  ) ++
    // vi is started for each text of a #!Vim, and is waited for by the clock.
    Interpreters.map.values.map(_.name).toSeq.distinct.sorted.filterNot(_ == "Vim").flatMap(b => Seq[String => String](
      p => s"#!$b\n$p", p => s"[[[#!$b\n$p\n]]]", p => s"#!$b $p\nx", p => s"#!$b a\n$p", p => s"#!$b tsv 1\n$p",
    )) ++
    ExtractConvertInjectMacro.macroNames.map(m => (p: String) => s"[[$m($p)]]")

  "a drawing" should {
    "stop soon after its time is up, whatever is written thousands of times in whatever block" in {
      // Each shape with some of the pieces, and all of them somewhere: every pair would take an hour.
      val perShape = 7
      val cases = for ((shape, i) <- shapes.zipWithIndex; k <- 0 until perShape) yield (shape, pieces((i * perShape + k * 13) % pieces.size), k)
      cases.map(_._2).toSet mustBe pieces.toSet
      val left = new AtomicInteger(0)
      val late = new ConcurrentLinkedQueue[String]()
      val workers = (1 to 4).map { _ =>
        val worker = new Thread(() => Iterator.continually(left.getAndIncrement()).takeWhile(_ < cases.size).foreach { i =>
          val (shape, piece, k) = cases(i)
          val text = shape(piece * (100000 / piece.length))
          val wikiContext = context(if (k % 2 == 0) RenderingMode.Normal else RenderingMode.Preview)
          val (took, outcome) = alone(RenderLimit.under(Short) {
            if (k % 7 < 5) Interpreters.toHtmlString(text)(wikiContext).length
            else if (k % 7 == 5) Interpreters.toSeqLink(PageContent(text))(wikiContext).size
            else Interpreters.toSeqSchemaOrg(PageContent(text))(wikiContext).size
          }(_ => 0))
          // Mostly it is over in a tenth of a second and a little; the first of each kind is slower, and so is a busy machine.
          val whatElse = outcome.left.toOption.orElse(if (took > 5.seconds) Some(s"$took") else None)
          whatElse.foreach(what => late.add(s"$what at ${shape(piece * 2).take(80).replace("\n", "\\n")}"))
        })
        worker.start()
        worker
      }
      workers.foreach(_.join())
      late.asScala.toSeq mustBe Seq.empty
    }

    "stop in Markdown whose marks may pair in many ways" in {
      Seq(
        "*a **b _c __d " * 30, "*a _b **c " * 60, "_\n}*" * 75000, "[]()\uAC00* * " * 30000, "![" * 12000 + "](" * 12000, "> " * 20000 + "a",
        // An address is written once and used many times.
        s"[a]: http://example.com/${"b" * 20000}\n\n" + "[a] " * 50000,
      ).foreach { text =>
        val wikiContext = context(RenderingMode.Preview)
        val (took, outcome) = alone(Interpreters.toHtmlString(s"#!Markdown\n$text")(wikiContext).length)
        withClue(s"${text.take(40).replace("\n", "\\n")}: $outcome ") {
          outcome.isRight mustBe true
          took must be < 9.seconds
        }
      }
    }

    // The page of an address that leads to none holds its name, and anyone may ask for one. Until
    // 2026-12-26 an address was looked for from each letter of a word on, and this took half a second.
    "take no time over one word as long as an address may be" in {
      val word = "a" * 8000
      draw(word)
      val wikiContext = context(RenderingMode.Normal)
      val (took, outcome) = alone(Interpreters.toHtmlString(word)(wikiContext))
      outcome.map(_.contains(word)) mustBe Right(true)
      took must be < 250.millis
    }

    "stop where it stands inside itself" in {
      draw("[[Include(Itself)]]") must include("Circular")
      val january = draw("[[InlineDays(2020-01)]]")
      january must include("Circular InlineDays - [[InlineDays(2020-01)]]")
      "the fourth".r.findAllIn(january).size mustBe 1
      Seq("[[Include(Chain1)]]", "[[InlineDays(1900-01)]]", s"#!WikiSyntaxPreview ${"WikiSyntaxPreview " * 5000}\nx").foreach { text =>
        withClue(text.take(60)) { draw(text) must include("it stands inside itself more than 60 deep") }
      }
      // What a page may do is still far more than any page on the wikis does: ten quotes, each of a page
      // that quotes the next.
      val drawn = (1 to 60).takeWhile(pages => !draw(s"[[Include(Chain${201 - pages})]]").contains(NotDrawn)).size
      drawn must be >= 10
      draw(s"[[Include(Chain${201 - drawn})]]") must include("link 200")
    }

    "stop where a text makes ever more text" in {
      Seq(
        "[[Include(Ten1)]]",
        s"#!var a ${"b" * 100000}\n${"{{a}}" * 10000}",
        s"#!Paper\n#!var topLeft ${"b" * 100000}\n${"x\n----\n" * 10000}",
      ).foreach { text =>
        withClue(text.take(60)) { draw(text) must include(TooManyCharacters) }
      }
    }

    // Each of these fits in a request, and until 2026-12-26 three of the last two at once filled the heap.
    "stop where a text is a great many short lines, which take more room than their letters" in {
      Seq("#!Table tsv\na\tb\n", "a\n", "#!Slide\na\n", "#!Markdown\n- a\n").foreach { text =>
        withClue(text) { draw(text + text.linesIterator.toSeq.last.concat("\n") * 400000) must include(TooManyCharacters) }
      }
    }
  }

  "long drawings" should {
    "go on two at a time, and a short one wait for nobody" in {
      val long = RenderLimit.Default.characters / 3
      val limits = RenderLimit.Default.copy(clock = 300.millis)
      def drawing(size: Long): String = RenderLimit.under(limits) { RenderLimit.spend(size); "drawn" }(identity)
      val (begun, finish) = (new CountDownLatch(2), new CountDownLatch(1))
      val two = Seq.fill(2)(new Thread(() => RenderLimit.within { RenderLimit.spend(long); begun.countDown(); finish.await() }(_ => ())))
      two.foreach(_.start())
      try {
        begun.await(10, TimeUnit.SECONDS) mustBe true
        drawing(long / 100) mustBe "drawn"
        drawing(long) mustBe "it takes more than 300 milliseconds"
      } finally finish.countDown()
      two.foreach(_.join())
      // Both gave their turns back, and so does one that is given up.
      (1 to 3).foreach { _ =>
        drawing(RenderLimit.Default.characters + 1) mustBe TooManyCharacters
        drawing(long) mustBe "drawn"
      }
    }
  }

  private def preview(text: String): String = {
    val response = route(app, FakeRequest(POST, "/preview").withHeaders(HOST -> host).withFormUrlEncodedBody("name" -> "Somewhere", "text" -> text).withCSRFToken).get
    status(response) mustBe OK
    contentAsString(response)
  }

  "a page that is too much to draw" should {
    "say so where its text would be, and be a page like any other around it" in {
      val html = contentAsString(route(app, FakeRequest(GET, "/w/Ten1").withHeaders(HOST -> host)).get)
      html must (include(s"Not drawn - $TooManyCharacters.") and include("</html>") and include("Ten1"))
      preview("[[Include(Ten1)]]") must include("Not drawn")
    }

    // A page without its PageMeta row is what ActorPageCalculator looks for: one that broke the calculation
    // was calculated again after every start.
    "have its row of PageMeta, with nothing read off its text" in {
      db.withConnection { implicit connection => SQL"DELETE FROM PageMeta WHERE site = 95 AND name IN ('Ten2', '2020-01-04')".execute() }
      Seq("Ten2", "2020-01-04").foreach(name => app.injector.instanceOf[ServicePageCalculator].calculate(site, name)(wikiActors))
      db.withConnection { implicit connection =>
        PageMeta.select("Ten2").map(_.description) mustBe Some(None)
        PageMeta.select("2020-01-04").flatMap(_.description).getOrElse("") must include("the fourth")
      }
    }

    // RawHtml draws a text to see what HTML it puts out as written: what it could not draw, it does not know.
    "not be saved by someone who may put no HTML on a page, whatever else is in it" in {
      Seq("[[Include(Ten1)]]", "[[Include(Ten1)]]\n[[Html(<script>x</script>)]]").foreach { text =>
        val response = route(app, FakeRequest(POST, "/api/v1/page/Strangers").withHeaders(HOST -> host, AUTHORIZATION -> s"Bearer $strangersKey")
          .withJsonBody(Json.obj("revision" -> 0, "text" -> text, "comment" -> ""))).get
        withClue(contentAsString(response)) {
          status(response) mustBe FORBIDDEN
          contentAsString(response) must include("too much to draw")
        }
      }
    }
  }

  // Crawlers ask for the diff of every revision and for the blame of every page.
  "what changed from one revision of a page to another" should {
    def revisions(name: String, texts: String*): Unit = {
      put(name -> texts.head)
      db.withConnection { implicit connection =>
        texts.zipWithIndex.tail.foreach { case (text, i) =>
          SQL"INSERT INTO Page (site, name, revision, dateTime, `user`, remoteAddress, comment, content) VALUES (95, $name, ${i + 1}, NOW(), 1, '127.0.0.1', '', $text)".execute()
        }
      }
    }
    def ask(name: String, action: String): (FiniteDuration, String) = {
      val start = System.nanoTime
      val response = route(app, FakeRequest(GET, s"/w/$name?action=$action").withHeaders(HOST -> host)).get
      status(response) mustBe OK
      (System.nanoTime - start).nanos -> contentAsString(response)
    }
    def lines(side: String, n: Int): String = (1 to n).map(i => s"$side$i\n").mkString("\n")

    // The longest page on the wikis has some 1,800 lines. Of this one every line but the blank ones is
    // another in the next revision.
    "be shown for a page as long as any, written anew" in {
      revisions("Rewritten", lines("a", 1500), lines("b", 1500), lines("b", 700) + "\n" + lines("c", 700))
      ask("Rewritten", "diff&after=1")._2 must include("+a1500")
      ask("Rewritten", "diff&after=2")._2 must (include("-a1500") and include("+b1500"))
      val rows = Jsoup.parse(ask("Rewritten", "blame")._2).select(".tableBlame tbody tr").asScala.toSeq
      rows.map(row => row.select(".lineContent").text -> row.select(".lineRevision").text).filter(_._1.nonEmpty) mustBe
        (1 to 700).map(i => s"b$i" -> "2") ++ (1 to 700).map(i => s"c$i" -> "3")
    }

    // Each took minutes, or filled the heap, until 2026-12-26.
    "be given up when there is no end to it, and the page say so" in {
      revisions("TooFar", lines("a", 30000), lines("b", 30000))
      revisions("TooMany", "x\n" * 1000000, "x\n" * 999999)
      for (name <- Seq("TooFar", "TooMany"); action <- Seq("diff&after=2", "diff&after=1", "blame")) withClue(s"$name $action ") {
        val (took, html) = ask(name, action)
        took must be < 9.seconds
        html must (include(s"Not drawn - $TooManyCharacters.") and include("</html>"))
      }
    }
  }

  "a query over the API" should {
    "be refused with the reason, when it asks too much of too many pages" in {
      db.withConnection { implicit connection =>
        SQL"INSERT INTO CalculatedSchemaOrg (site, page, cls, prop, value) SELECT 95, CONCAT('Book', X), 'Book', 'name', 'x' FROM SYSTEM_RANGE(1, 5000)".execute()
      }
      def ask(conditions: Int) = {
        val q = "Book\n" + "where\tname\t=\tx\n" * conditions
        route(app, FakeRequest(GET, "/api/v1/query?q=" + java.net.URLEncoder.encode(q, "UTF-8")).withHeaders(HOST -> host, AUTHORIZATION -> s"Bearer $strangersKey")).get
      }
      status(ask(3)) mustBe OK
      val refused = ask(700)
      status(refused) mustBe BAD_REQUEST
      contentAsString(refused) must include(s"The query is too much to answer - $TooManyCharacters.")
    }
  }

  "a block that fails" should {
    // A quote that is never closed: the table's reader throws.
    "leave the rest of the page its links and its values" in {
      app.injector.instanceOf[ServicePageCalculator].calculate(site, "Failing")(wikiActors)
      db.withConnection { implicit connection =>
        CalculatedLink.select("Failing").map(_.dst) must contain allOf("Before", "After")
        CalculatedSchemaOrg.selectWherePage("Failing").map(value => value.prop -> value.value) must contain("director" -> "Somebody")
      }
    }
  }

  "the account" should {
    "cost nothing outside a drawing, and say of a page that it is nearly too much" in {
      RenderLimit.spend(Long.MaxValue)
      RenderLimit.nearly mustBe None
      val limits = RenderLimit.Limits(1.minute, 1.minute, 1000, 60)
      def after(spent: Long): Option[String] = RenderLimit.under(limits) { RenderLimit.spend(spent); RenderLimit.nearly }(reason => Some(reason))
      after(200) mustBe None
      after(400).getOrElse("") must include("400 of 1000 characters")
      after(1001) mustBe Some("it comes to more than 1000 characters")
      // Closed when it was spent: the next drawing on the thread has one of its own.
      after(200) mustBe None
    }
  }

  "a search" should {
    "show the lines of a page that is mostly blank ones" in {
      val (_, summary) = alone(SearchResult("Blank", LocalDateTime.now(), s"a needle${"\n" * 100000}b${"\r\n" * 100000}c").summarise("needle"))
      summary.map(_.summary.flatten.map(_._2)) mustBe Right(Seq("a needle", "b", "c"))
    }

    // Of a page that is too much to read no line is shown, as a secret may be in any; it is listed still.
    "take the time of one page for all it finds, however many of them are too much to read" in {
      val easy = "a needle"
      val found = easy +: Seq.fill(50)("a needle " + "[[Secret(" * 20000) :+ easy
      val (took, lines) = alone(RenderLimit.under(Short)(found.map(SearchResult("Found", LocalDateTime.now(), _).summarise("needle").summary.flatten.map(_._2)))(_ => Seq.empty))
      lines.map(_.map(_.nonEmpty)) mustBe Right(true +: Seq.fill(51)(false))
      took must be < 2.seconds
      SearchResult("Found", LocalDateTime.now(), easy).summarise("needle").summary.flatten.map(_._2) mustBe Seq(easy)
    }
  }
}
