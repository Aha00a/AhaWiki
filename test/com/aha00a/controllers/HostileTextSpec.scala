package com.aha00a.controllers

import anorm._
import com.aha00a.commons.Implicits._
import com.aha00a.tests.TestApplication
import com.aha00a.tests.TestSchema
import logics.AhaWikiCache
import logics.ApplicationConf
import logics.SessionLogic
import logics.wikis.ExtractConvertInjectMacro
import logics.wikis.PageNameUrl
import logics.wikis.RenderingMode
import logics.wikis.RenderingMode.RenderingMode
import logics.wikis.interpreters.Interpreters
import models.ContextWikiPage
import models.RequestWrapper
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
import play.api.libs.json.JsValue
import play.api.libs.json.Json
import play.api.mvc.Request
import play.api.test.CSRFTokenHelper._
import play.api.test.FakeRequest
import play.api.test.Helpers._
import services.ServicePageCalculator

import scala.jdk.CollectionConverters._

/**
 * What a stranger writes, put into every place the engine has for it, and what a reader's browser
 * would then run: nothing.
 *
 * The other specs look at one place each, chosen because something had been found there. Until
 * 2026-12-26 a code span kept its quotes, and a span may stand anywhere, inside an attribute the
 * engine writes too: a link of one, `` [a`" onmouseover="..."`] ``, ran a script for everyone who
 * pointed at it, and so did a heading's id, a property, a macro's argument, a table's cell -- some
 * three hundred places, past the check of RawHtml, on every wiki where anyone may write. Eight more
 * wrote a page's name into markup as it was. Nobody had thought of any of them, so this spec does
 * not choose: it takes the macros and the blocks from the engine's own lists, and a new one is tried
 * without being named here.
 *
 * It does not look at raw HTML, which runs, and is for whom RawHtml says (RawHtmlSpec), nor at the
 * search, whose query only MySQL reads.
 */
class HostileTextSpec extends PlaySpec with GuiceOneAppPerSuite with BeforeAndAfterAll {
  private val dbName = TestApplication.randomDbName("hostile_text")
  private val actorSystem = ActorSystem(s"$dbName-actors")
  private val wikiActors = WikiActors(actorSystem.deadLetters, actorSystem.deadLetters)
  private val host = "hostile-text.test"
  private implicit val site: Site = Site(93, "HostileText", "HostileText", host)

  override def fakeApplication(): Application =
    GuiceApplicationBuilder()
      .configure(TestApplication.baseConfiguration(dbName) ++ Map(
        // A #!Map draws an error box without them. Every address here is in GeocodeCache.
        "AhaWiki.google.credentials.api.Geocoding.key" -> "spec-only",
        "AhaWiki.google.credentials.api.MapsJavaScriptAPI.key" -> "spec-only",
      ))
      .overrides(
        bind[SyncCacheApi].toInstance(new TestApplication.TestSyncCacheApi),
        bind[WikiActors].toInstance(wikiActors),
      ).build()

  private def db: Database = app.injector.instanceOf[Database]
  private var strangersKey = ""

  // Anyone may read, and anyone with an account may write, as on three of the real wikis.
  override def beforeAll(): Unit = {
    super.beforeAll()
    db.withConnection { implicit connection =>
      TestSchema.createAll()
      Seq(
        s"INSERT INTO Site (seq, name, abbr, mainDomain) VALUES (93, 'HostileText', 'HostileText', '$host')",
        s"INSERT INTO SiteDomain (site, domain) VALUES (93, '$host')",
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (93, '', 'All', '', 'All', 1)",
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (93, '', 'All', '', 'Login', 4)",
        "INSERT INTO Permission (site, target, targetType, actor, actorType, action) VALUES (93, '', 'All', 'admin@example.com', 'Exact', 255)",
        "INSERT INTO GeocodeCache (address, lat, lng) VALUES ('Somewhere 1', 37.55, 126.92)",
        "INSERT INTO `User` (seq, nickname) VALUES (1, 'admin')", "INSERT INTO UserEmail (`user`, email, isPrimary) VALUES (1, 'admin@example.com', TRUE)",
        "INSERT INTO `User` (seq, nickname) VALUES (94, 'stranger')", "INSERT INTO UserEmail (`user`, email, isPrimary) VALUES (94, 'stranger@example.com', TRUE)",
      ).foreach(sql => SQL(sql).execute())
      strangersKey = UserApiKey.insert(94, "stranger key").rawKey
    }
    TestApplication.resetMemoryCaches()
  }

  override def afterAll(): Unit = {
    TestApplication.resetMemoryCaches()
    actorSystem.terminate()
    super.afterAll()
  }

  // What a script says once its strings and comments are taken out: a name in one is only a name.
  private val stringsAndComments = """(?s)"(?:\\.|[^"\\\n])*"|'(?:\\.|[^'\\\n])*'|`(?:\\.|[^`\\])*`|//[^\n]*|/\*.*?\*/""".r

  /**
   * The `pwnN` a browser would run in `html`: a handler, a script, an address of a script -- also in
   * a text/html template, which a script puts into the page: the windows over a map's dots were such
   * until 2026-12-26.
   */
  private def running(html: String): Seq[Int] = {
    def marks(s: String): Seq[Int] = """pwn(\d+)""".r.findAllMatchIn(s).map(_.group(1).toInt).toSeq
    if (!html.contains("pwn")) Nil
    else Jsoup.parse(html).getAllElements.asScala.toSeq.flatMap { element =>
      val handlers = element.attributes.asScala.filter(_.getKey.toLowerCase.startsWith("on")).map(_.getValue)
      // A picture's address is only fetched: no browser runs one.
      val addresses = Seq("href", "src", "action", "formaction", "data", "xlink:href").filterNot(_ == "src" && element.tagName == "img").map(element.attr)
        .filter(_.replaceAll("[\\t\\n\\r]", "").dropWhile(_ <= ' ').toLowerCase.startsWith("javascript:"))
      val script = if (element.tagName != "script") "" else element.data
      (element.attr("type").trim.toLowerCase match {
        case "text/html" => running(script)
        case "" | "text/javascript" | "application/javascript" | "module" => marks(stringsAndComments.replaceAllIn(script, "\"\""))
        case _ => Nil
      }) ++ (handlers ++ addresses).flatMap(marks)
    }.distinct
  }

  // Every way out at once: of an attribute in either quotes or in none, and of text; one form with a
  // space in it and one without, since a class or an id ends at a space. Inside a code span the angle
  // brackets are escaped, and what is left of it is still an attribute called onload.
  private val spaced: Int => String = n => s"""x '"><svg onload=pwn$n()> y"""
  private val tight: Int => String = n => s"""x'"><svg/onload=pwn$n()>"""
  private def span(shape: Int => String): Int => String = n => s"`${shape(n)}`"
  private val shapes: Seq[(String, Int => String)] = Seq[(String, Int => String)](
    "spaced" -> spaced,
    "tight" -> tight,
    "span of spaced" -> span(spaced),
    "span of tight" -> span(tight),
    "long span" -> (n => s"``${spaced(n)}``"),
    "address" -> (n => s"https://example.com/${tight(n)}"),
    "address and span" -> (n => s"https://example.com/${span(tight)(n)}"),
    "film and span" -> (n => s"https://www.youtube.com/watch?v=${span(tight)(n)}"),
    "script address" -> (n => s"javascript:pwn$n()"),
    "end of script" -> (n => s"</script><script>pwn$n()</script>"),
    "long span of the end of script" -> (n => s"``</script><script>pwn$n()</script>``"),
  ) ++ Seq("\"", "'").flatMap { quote =>
    val string: Int => String = n => s"$quote;pwn$n();//"
    Seq(s"end of a $quote string" -> string, s"span of the end of a $quote string" -> span(string))
  }

  // Each is given its text many times over, a new number for each, which says what ran.
  private var count = 0
  private val placeOf = scala.collection.mutable.Map[Int, String]()

  private type Write = (() => String) => String

  private val lines: Seq[(String, Write)] = Seq(
    "text" -> (p => p()),
    "[p]" -> (p => s"[${p()}]"),
    "[\"p\"]" -> (p => s"""["${p()}"]"""),
    "[a|p]" -> (p => s"[a|${p()}]"),
    "[p|a]" -> (p => s"[${p()}|a]"),
    "[\"p\" a]" -> (p => s"""["${p()}" a]"""),
    "[http p]" -> (p => s"[http://example.com ${p()}]"),
    "[http/p a]" -> (p => s"[http://example.com/${p()} a]"),
    "http/p" -> (p => s"http://example.com/${p()}"),
    "[schema:p]" -> (p => s"[schema:${p()}]"),
    "[schema:Movie:genre:p]" -> (p => s"""["schema:Movie:genre:${p()}"]"""),
    "[User:p]" -> (p => s"[User:${p()}]"),
    "[#p a]" -> (p => s"[#${p()} a]"),
    "[?a=p a]" -> (p => s"[?a=${p()} a]"),
    "[FrontPage#p a]" -> (p => s"[FrontPage#${p()} a]"),
    "heading" -> (p => s"== ${p()}"),
    "heading's id" -> (p => s"== T == #${p()}"),
    "heading's id after a letter" -> (p => s"== T == #a${p()}"),
    "heading's class" -> (p => s"== T == .${p()}"),
    "heading's id and class" -> (p => s"== T == #${p()}.generated"),
    "folded heading" -> (p => s"==> ${p()}"),
    "contents" -> (p => (1 to 7).map(i => s"== h$i ${p()} == #${p()}").mkString("\n")),
    "list item" -> (p => s" * ${p()}\n  1. ${p()}"),
    "div" -> (p => s"""<div class="${p()}" style="${p()}">\nx\n</div>"""),
    "div's id in no quotes" -> (p => s"<div id=${p()}>\nx\n</div>"),
    "div in single quotes" -> (p => s"<div class='${p()}'>\nx\n</div>"),
    "span" -> (p => s"""<span class="${p()}">\nx\n</span>"""),
    "columns" -> (p => s"""<Columns count="${p()}" gap="${p()}">\nx\n</Columns>"""),
    "bold" -> (p => s"'''${p()}'''"),
    "checkbox" -> (p => s"[ ] ${p()}"),
  )

  private val arguments: Seq[Write] = Seq(
    p => p(), p => s"a,${p()}", p => s"${p()},a", p => s"a|${p()}", p => s"${p()}|a", p => s"a ${p()}", p => s"a,a,${p()}",
    p => s"https://example.com/x.png,${p()}", p => s"https://example.com/${p()}", p => s"FrontPage#${p()}",
    p => s"2026-12-26,${p()}", p => s"2026-12,${p()}", p => s"width=${p()}", p => s"1,2,${p()}",
  )

  private def blocks(b: String): Seq[Write] = Seq(
    p => s"[[[#!$b\n${p()}\n]]]",
    p => s"[[[#!$b ${p()}\nx\n]]]",
    p => s"[[[#!$b https://example.com/ ${p()}\nx\n]]]",
    p => s"[[[#!$b tsv 1 ${p()}\nA\tB\n1\t2\n]]]",
    p => s"[[[#!$b tsv 1 class=${p()} caption=${p()} tag=${p()} bar=${p()} scale=${p()}\nA\tB\n1\t2\n]]]",
    p => s"[[[#!$b tsv 1\n${p()}\tB\n${p()}\t${p()}\n]]]",
    p => s"[[[#!$b\n${p()}\t${p()}\n]]]",
    p => s"[[[#!$b\nname\t${p()}\n]]]",
    p => s"[[[#!$b\nName\tAddress\tCategory\tScore\tOpeningHours\tComment\tPhone\tUrl\t${p()}\n${p()}\tSomewhere 1\t${(1 to 6).map(_ => p()).mkString("\t")}\ty\n]]]",
    p => s"[[[#!$b https://example.com/sheet ${p()}\nName\tAddress\n${p()}\tSomewhere 1\n]]]",
    p => s"[[[#!$b\n${p()} -> ${p()}\na -> ${p()}\n${p()}\t->\tb\n]]]",
    p => s"[[[#!$b\n== ${p()}\n * ${p()}\n  * ${p()}\n]]]",
    p => s"[[[#!$b\nName\tStart\tEnd\tParent\tProgress\n${p()}\t2026-12-01\t2026-12-05\t${p()}\t${p()}\n]]]",
    p => s"[[[#!$b\n= ${p()}\n#!class ${p()}\nx\n#!notes\n${p()}\n====\n== ${p()} == #${p()}\ny\n]]]",
    p => s"[[[#!$b Movie\nwhere\t${p()}\t=\t${p()}\nshow\t${p()}\nsort\t${p()}\tdesc\ngroup\t${p()}\ntitle\t${p()}\nview\t${p()}\n]]]",
  )

  private def draw(text: String, mode: RenderingMode): String = {
    implicit val request: Request[Any] = FakeRequest(GET, "/w/Somewhere").withHeaders(HOST -> host)
      .withSession(SessionLogic.sessionKeySeq -> "1", SessionLogic.sessionKeyNickname -> "admin")
    implicit val requestWrapper: RequestWrapper = RequestWrapper()(request)
    implicit val database: Database = db
    implicit val actors: WikiActors = wikiActors
    implicit val applicationConf: ApplicationConf = app.injector.instanceOf[ApplicationConf]
    implicit val cache: AhaWikiCache = app.injector.instanceOf[AhaWikiCache]
    implicit val wikiContext: ContextWikiPage = new ContextWikiPage(Seq("Somewhere"), mode)
    Interpreters.toHtmlString(text)
  }

  "text a page's author writes" should {
    // On its page and in the editor's preview, which is not drawn the same: a map's button that fetches
    // its sheet, and the script that does it, are on the page alone.
    Seq(RenderingMode.Normal, RenderingMode.Preview).foreach { mode =>
      s"stay text wherever it is put (${mode.toString.toLowerCase})" in {
        val ran = shapes.flatMap { case (shape, payload) =>
          def put(place: String, write: Write): String = write { () =>
            count += 1
            placeOf(count) = s"$place: $shape"
            payload(count)
          }
          val macros = ExtractConvertInjectMacro.macroNames.filterNot(_ == "Html")
          val names = Interpreters.map.keys.toSeq.sorted.filterNot(Set("html", "markdown"))
          val properties = logics.CalculatedSchemaOrg.mapAll.toSeq.filter(_._2.schemaType == "Property").map(_._1).sorted
          val texts =
            Seq(lines.map { case (place, write) => put(place, write) }.mkString("\n\n")) ++
              macros.map(m => arguments.map(argument => put(s"[[$m]]", p => s"[[$m(${argument(p)})]]")).mkString("\n")) ++
              // Each text given to #!Vim starts the editor it is coloured by.
              names.map(b => blocks(b).take(if (b == "vim") 2 else Int.MaxValue).map(put(s"#!$b", _)).mkString("\n")) ++
              names.filterNot(_ == "vim").flatMap(b => Seq[Write](p => s"#!$b\n${p()}", p => s"#!$b ${p()}\nx").map(put(s"#!$b, a whole page", _))) ++
              names.map(b => put(s"#!$b opened by a variable", p => s"#!var open [[[#!$b https://example.com/sheet\n{{open}} ${p()}\nName\tAddress\n${p()}\tSomewhere 1\n]]]")) ++
              properties.grouped(200).map(group => s"[[[#!Schema Movie\n${group.map(property => put(s"#!Schema's $property", p => s"$property\t${p()}")).mkString("\n")}\n]]]") ++
              Seq(put("#!Schema's property nobody knows", p => s"[[[#!Schema Movie\n${p()}\tx\n]]]"), put("#!Schema's class", p => s"[[[#!Schema ${p()}\nname\tx\n]]]"),
                put("a variable", p => s"#!var a ${p()}\n[{{a}}] [x|{{a}}]\n== {{a}} == #{{a}}"))
          texts.flatMap(text => running(draw(text, mode)))
        }
        ran.map(placeOf).distinct.take(40) mustBe Seq.empty
      }
    }
  }

  // ---- Names, and the labels of what a page says.

  private val drawn = scala.collection.mutable.Set[Int]()
  private val ranInPages = scala.collection.mutable.ArrayBuffer[String]()

  private def markup(place: String): String = {
    count += 1
    placeOf(count) = place
    s"<img src=x onerror=pwn$count()>"
  }

  /** Notes what runs in an answer, and what is in it at all. */
  private def read(where: String, html: String): Unit = {
    drawn ++= """pwn(\d+)""".r.findAllMatchIn(html).map(_.group(1).toInt)
    ranInPages ++= running(html).map(n => s"${placeOf(n)}, in $where")
  }

  private def whatRan(): Seq[String] = {
    val ran = ranInPages.distinct.take(40).toSeq
    ranInPages.clear()
    ran
  }

  /** What was written since `first` and is in no answer that was read: that it did not run says nothing. */
  private def notDrawn(first: Int): Set[String] =
    placeOf.keySet.filter(n => n > first && !drawn(n)).map(placeOf).toSet

  private def addressOf(name: String): String = s"/w/${PageNameUrl.encode(name)}"

  private def asAdmin(method: String, url: String) = FakeRequest(method, url).withHeaders(HOST -> host)
    .withSession(SessionLogic.sessionKeySeq -> "1", SessionLogic.sessionKeyNickname -> "admin")

  private def open(name: String, url: String): Unit =
    read(name, contentAsString(route(app, FakeRequest(GET, url).withHeaders(HOST -> host)).get))

  /** Saves pages as someone with an account and no permission of their own, and lets the wiki read them. */
  private def save(pages: (String, String)*): Unit = {
    pages.foreach { case (name, text) =>
      val revision = db.withConnection { implicit connection => Page.selectLastRevision(name) }.map(_.revision).getOrElse(0L)
      val response = route(app, FakeRequest(POST, s"/api/v1/page/${PageNameUrl.encode(name)}")
        .withHeaders(HOST -> host, AUTHORIZATION -> s"Bearer $strangersKey")
        .withJsonBody(Json.obj("revision" -> revision, "text" -> text, "comment" -> s"[[Html(${markup("a comment")})]]"))).get
      withClue(s"$name: ${contentAsString(response)}") { status(response) mustBe OK }
    }
    calculate(pages.map(_._1): _*)
  }

  private def calculate(names: String*): Unit = {
    names.foreach(name => app.injector.instanceOf[ServicePageCalculator].calculate(site, name)(wikiActors))
    TestApplication.resetMemoryCaches()
  }

  /** A page of the owner's, who may write HTML. */
  private def put(name: String, text: String): Unit = {
    db.withConnection { implicit connection =>
      SQL("INSERT INTO Page (site, name, revision, dateTime, `user`, remoteAddress, comment, content) VALUES (93, {name}, 1, NOW(), 1, '127.0.0.1', '', {text})")
        .on("name" -> name, "text" -> text).execute()
    }
    calculate(name)
  }

  /** What the editor opens with, and the preview it draws of that by itself, of the lines its form asks for. */
  private def edit(name: String, query: String): Unit = {
    val form = Jsoup.parse(contentAsString(route(app, asAdmin(GET, s"${addressOf(name)}?action=edit$query").withCSRFToken).get))
    val lines = Seq("lineStart", "lineEnd").flatMap(key => Option(form.selectFirst(s"input[name=$key]")).map(key -> _.`val`))
    val text = form.selectFirst("textarea[name=text]").wholeText
    val preview = route(app, asAdmin(POST, "/preview").withFormUrlEncodedBody(Seq("name" -> name, "text" -> text) ++ lines: _*).withCSRFToken).get
    status(preview) mustBe OK
    read(s"the preview of $name$query", contentAsString(preview))
  }

  private lazy val names: Seq[String] = {
    def inName(form: String => String): String = { val name = form(markup("")); placeOf(count) = s"the name ${name.replace("\n", "\\n")}"; name }
    Seq[String => String](
      img => s"[[Html($img)]]", img => s"[[[#!Html\n$img\n]]]", img => s"[[[#!Markdown\n$img\n]]]", img => img,
      img => s"""\"><i>$img""", img => s"'>$img", img => s"""x"] [[Html($img)]]""", img => s"x|[[Html($img)]]", img => s"` [[Html($img)]] `",
      img => s"</script>$img", img => s"]]] [[Html($img)]]", img => s"x]] [[Html($img)]]",
      img => s"2026-12-26 [[Html($img)]]", img => s"schema:[[Html($img)]]", img => s".template/[[Html($img)]]",
    ).map(inName)
  }

  "a page's name, and what it says of itself" should {
    "stay text wherever the engine writes them" in {
      val first = count
      val kinds = Seq("Movie", "Event", "Person", "BookSeries")
      save(Seq("FrontPage" -> "= FrontPage\nhello", "TargetPage" -> "= TargetPage\nhello common words alpha beta gamma delta") ++ names.zipWithIndex.map { case (name, i) =>
        name -> s"""= t
                   |hello common words alpha beta gamma delta epsilon
                   |[TargetPage] [2026-12-26] [FrontPage]
                   |[[[#!Schema ${kinds(i % kinds.length)}
                   |name\tnice$i
                   |genre\tsame
                   |startDate\t2026-12-26
                   |birthDate\t1990-12-26
                   |datePublished\t2020-01-0${1 + i % 9}
                   |director\tTargetPage
                   |ratingValue\t8
                   |address\tSomewhere 1
                   |]]]""".stripMargin
      }: _*)
      val labels = Seq(
        "ValueMacro" -> s"[[[#!Schema Movie\ngenre\t[[Html(${markup("a value")})]]\ndirector\tTargetPage\n]]]",
        "ValueMarkup" -> s"[[[#!Schema Movie\ngenre\t${markup("a value without a macro")}\n]]]",
        "PropertyMacro" -> s"[[[#!Schema Movie\n[[Html(${markup("a property")})]]\tTargetPage\n]]]",
        "PropertyMarkup" -> s"[[[#!Schema Movie\n${markup("a property without a macro")}\tTargetPage\n]]]",
        "PropertyOfFrontPage" -> s"[[[#!Schema Thing\n[[Html(${markup("a property of the front page")})]]\tFrontPage\n]]]",
        "ClassMacro" -> s"[[[#!Schema [[Html(${markup("a class").replace(' ', '/')})]]\ndirector\tTargetPage\n]]]",
        "ClassAfterQuote" -> s"[[[#!Schema x\"][[Html(${markup("a class after a quote").replace(' ', '/')})]]\ndirector\tTargetPage\n]]]",
        "PropertyOfDay" -> s"[[[#!Schema Event\nstartDate\t2026-12-26\n[[Html(${markup("a property of a day")})]]\t2026-12-26\n]]]",
        "ValueOfDay" -> s"[[[#!Schema Event\nstartDate\t2026-12-26 [[Html(${markup("a date")})]]\nname\t[[Html(${markup("an event's name")})]]\n]]]",
        "Headings" -> s"= [[NoSuch(${markup("a heading's macro")})]]\n== x ${markup("a heading")}\ntext",
        "DrawQuery" -> Seq("show\tgenre\tdirector\tratingValue", "view\tmap\nshow\taddress", "view\tlist", "group\tgenre").flatMap(query => kinds.map(kind => s"[[[#!Query $kind\n$query\n]]]")).mkString("\n"),
      )
      save(labels: _*)
      put("DrawMacros", ExtractConvertInjectMacro.macroNames.filterNot(_ == "Html").flatMap(m =>
        Seq("", "2026-12-26", "2026-12", "TargetPage", "FrontPage", names.head).map(argument => s"[[$m($argument)]]")).mkString("\n"))

      (Seq("FrontPage", "TargetPage", "TitleIndex", "PageList", "RecentChanges", "WikiStatistics", "PageMap", "2026-12-26", "2026-12", "2026", "--12-26", "--12", "NoSuchPage", "nice",
        "schema:Schema", "schema:Movie", "schema:Event", "schema:Person", "schema:BookSeries", "schema:Thing", "schema:genre", "schema:genre:same", "schema:Movie:genre", "schema:Event:genre:same",
        "schema:director", "schema:director:TargetPage", "schema:Movie:director:TargetPage", "schema:genre:same:director:TargetPage", "schema:Event:genre:same:director:TargetPage",
        "schema:genre:same:director:Nobody", "schema:startDate", "schema:Event:startDate:2026-12-26", "schema:name", "DrawMacros") ++ labels.map(_._1)).foreach(name => open(name, addressOf(name)))
      names.foreach { name =>
        open("its own page", addressOf(name))
        Seq("history", "blame", "diff&after=1", "edit", "rename", "delete").foreach(action =>
          read(s"action=$action", contentAsString(route(app, asAdmin(GET, s"${addressOf(name)}?action=$action").withCSRFToken).get)))
      }

      // A page of another interpreter has its name in a heading the engine adds.
      names.take(4).foreach { name =>
        Seq("#!text\nhello", "#!Vim text\nhello", "#!Paper\nhello", "#!Slide\nhello", "#!Schema Movie\nname\tx", "#!Query Movie\nshow\tgenre", "#!redirect FrontPage").foreach { text =>
          save(name -> text)
          open(s"its page of ${text.linesIterator.next()}", addressOf(name))
        }
      }

      // The history's comments come as JSON, and a script puts them into the page.
      val changes = contentAsJson(route(app, FakeRequest(GET, "/api/change?includeMinorEdit=1&includeViaApi=1&limit=1000").withHeaders(HOST -> host)).get).as[Seq[JsValue]]
      changes.foreach(change => read("/api/change", (change \ "commentInlineHtml").as[String]))

      whatRan() mustBe Seq.empty
      notDrawn(first) mustBe Set.empty
    }

    // Drawn otherwise than whole and alone: the editor's part of a page, a page inside another, a page
    // with more under it than its own text.
    "stay text in the editor, from a template and of a part of a page" in {
      val first = count
      val news = Seq[String => String](img => s"[[Html($img)]]", img => s"[[[#!Html\n$img\n]]]", img => s"[[[#!Markdown\n$img\n]]]", img => s"x\n[[Html($img)]]")
      save(
        "Template:Name" -> "= {{PageName}}\nbody",
        // Puts out nothing until a page is called Html.
        "Template:Macro" -> s"[[{{PageName}}(${markup("a template's macro")})]]\n[[[#!{{PageName}}\n${markup("a template's block")}\n]]]",
        "Block" -> s"hello\n[[[#!Vim text\n[[Html(${markup("a line of a code block")})]]\n]]]\nx",
        "Text" -> s"#!text\n== A\n[[Html(${markup("a line of a page of text")})]]\n== B\nx",
      )
      put("Template:Own", "[[Html(<b>{{PageName}}</b>)]]")
      news.foreach(form => edit(form(markup("a new page's name")), ""))
      news.foreach(form => edit(form(markup("a new page's name in a template")), "&template=Template:Name"))
      edit(markup("a new page's name in the owner's template"), "&template=Template:Own")
      Seq("Html", "Markdown", "Quote").foreach(name => edit(name, "&template=Template:Macro"))
      edit("Block", "")
      edit("Block", "&lineStart=3&lineEnd=4")
      edit("Text", "")
      edit("Text", "&lineStart=2&lineEnd=4")

      whatRan() mustBe Seq.empty
      // The name is left out where a template's own HTML would hold it.
      notDrawn(first) mustBe Set("a comment", "a new page's name in the owner's template")
    }

    "stay text in another page, and under what the engine adds to one" in {
      val first = count
      save(
        // Seven headings make a list of contents, and these have six until See Also comes.
        "Contents" -> s"= T\n== [a|[][b|[]Html(${markup("a macro two headings' links make")})]]\n== c\n== d\n== e\ntext [FrontPage]",
        "LinksToContents" -> "[Contents]",
        "2026-11-01" -> s"#!text\n[[Html(${markup("a day of text")})]]",
        "2026-11-02" -> s"[[[#!Vim text [[DayHeader]]\n[[Html(${markup("a day's code block")})]]\n]]]",
        "2026-11-03" -> s"hello\n[[[#!Html\n${markup("a block a day leaves open")}\n",
        "2026-11-04" -> "bye\n]]]\nx",
        "2026-11-05" -> s"#!Vim text\n[[[#!Html\n${markup("a day of code")}\n]]]",
        "Month" -> "[[InlineDays(2026-11)]]",
        "Text" -> s"#!text\n== A\n[[Html(${markup("a section of a page of text")})]]\n== B\nx",
        "IncludesSection" -> "[[Include(Text#A)]]",
        "Includes" -> "[[Include(Text)]]",
        "Variable" -> s"""#!var a "] [[Html(${markup("a variable a page's name takes")})]]\n#!var b [[Html(${markup("a variable a property takes")})]]\n= Variable\nx""",
        "{{a}}" -> "[[[#!Schema Movie\ndirector\tVariable\n]]]",
        "VariableProperty" -> "[[[#!Schema Movie\n{{b}}\tVariable\n]]]",
        "Open" -> s"hello\n[[[#!Html\n${markup("a block a page leaves open")}\n",
        "]]]" -> "[[[#!Schema Movie\ndirector\tOpen\n]]]\n[Open]",
      )
      Seq("Contents", "2026-11-01", "2026-11-02", "2026-11-03", "2026-11-05", "2026-11", "Month", "Text", "IncludesSection", "Includes", "Variable", "{{a}}", "VariableProperty", "Open", "]]]")
        .foreach(name => open(name, addressOf(name)))
      val card = route(app, FakeRequest(POST, "/api/renderAhaMark/FrontPage").withHeaders(HOST -> host)
        .withJsonBody(Json.obj("comment" -> s"[[TitleIndex]]\n[[Html(${markup("a card's comment")})]]\n[[Include(Text#A)]]\n[[InlineDays(2026-11)]]")).withCSRFToken).get
      read("a card's comment", (contentAsJson(card) \ "html").as[String])

      whatRan() mustBe Seq.empty
      // A page's variables are for its own text, not for what the engine adds under it.
      notDrawn(first) mustBe Set("a comment", "a variable a page's name takes", "a variable a property takes")
    }

    // The page that says there is none has the name in it, which is whatever the address held.
    "stay text on the page that says there is no such page" in {
      val first = count
      val forms = Seq[String => String](
        img => s"[[Html($img)]]", img => s"[[[#!Html\n$img\n]]]", img => img, img => s"2026-12-26$img", img => s"User:$img", img => s"User:[[Html($img)]]",
        img => s"schema:[[Html($img)]]", img => s"schema:genre:[[Html($img)]]", img => s"schema:genre:same:director:[[Html($img)]]", img => s"schema:Event:genre:$img",
      ) ++ Seq("\n", "\r", "\u000B", "\u0085", "\u2028", "\u2029").flatMap(line => Seq[String => String](
        img => s"x$line[[Html($img)]]", img => s"x$line[[[#!Html$line$img$line]]]",
        img => s"x$line[[[#!Markdown$line[Create this page]$line$line[Create this page]: javascript:${"pwn\\d+\\(\\)".r.findFirstIn(img).get}$line]]]"))
      forms.foreach(form => { val name = form(markup("a missing page's name")); open(name, addressOf(name)) })

      whatRan() mustBe Seq.empty
      notDrawn(first) mustBe Set.empty
    }
  }
}
