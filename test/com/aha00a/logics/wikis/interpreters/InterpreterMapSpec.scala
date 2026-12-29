package com.aha00a.logics.wikis.interpreters

import com.aha00a.tests.HarnessFixture
import com.aha00a.tests.provider.EmptyContextWikiPage
import logics.ApplicationConf
import logics.wikis.OpeningHours
import logics.wikis.RenderingMode
import logics.wikis.RenderingMode.RenderingMode
import logics.wikis.interpreters.InterpreterMap
import logics.wikis.interpreters.InterpreterMap.Columns
import logics.wikis.interpreters.InterpreterMap.Drawing
import logics.wikis.interpreters.InterpreterMap.Location
import logics.wikis.interpreters.InterpreterMap.Place
import logics.wikis.interpreters.InterpreterMap.Shebang
import logics.wikis.interpreters.Interpreters
import models.ContextWikiPage
import models.LatLng
import models.PageContent
import models.RequestWrapper
import models.tables.CalculatedLink.DstMaxMinCount
import models.tables.User
import org.jsoup.Jsoup
import org.jsoup.nodes.Document
import org.scalatest.freespec.AnyFreeSpec
import play.api.Configuration
import play.api.libs.json.JsValue
import play.api.libs.json.Json

import java.nio.file.Paths
import java.util.Locale
import scala.jdk.CollectionConverters._

/**
 * What the server writes of a map: how each place is drawn, which buttons there is a use for, the list
 * and what the script is told. What happens when any of it is pressed is the browser's
 * (public/js/AhaWiki.Map.js): test/map.places.test.mjs, and test/manual/map-layout/, which draws the map
 * this writes at the end.
 */
class InterpreterMapSpec extends AnyFreeSpec with EmptyContextWikiPage {
  private val header = Seq("Name", "Score", "Tag", "Category", "Address", "Comment", "영업시간", "Web")

  private def place(name: String, score: String = "", tag: String = "", kind: String = "", address: String = "", note: String = "", hours: String = "", web: String = "",
    visits: Long = 0, last: String = "2026-12-26", exists: Boolean = false, home: Boolean = false, years: Seq[(String, Int)] = Seq.empty, defunct: Boolean = false,
    wishable: Boolean = false): Place =
    Place(Location(name, exists, address, score, Seq(name, score, tag, kind, address, note, hours, web), defunct, wishable = wishable), LatLng(37.5, 127),
      if (visits == 0) None else Some(DstMaxMinCount(name, last, "2020-01-01", visits)), home, years)

  private def drawing(places: Place*): Drawing = Drawing(places, header, Columns())

  /** A reader's view of the page, or the editor's preview of it, at an address that asks for `query`. */
  private def context(mode: RenderingMode = RenderingMode.Normal, query: Map[String, String] = Map.empty): ContextWikiPage = {
    val conf = new ApplicationConf(Configuration.from(Map("AhaWiki.google.credentials.api.MapsJavaScriptAPI.key" -> "spec-only")))
    val request = new RequestWrapper {
      override def getUser: Option[User.SessionUser] = None
      override def getUserProfileImageUrl: Option[String] = None
      override def locale: Locale = Locale.KOREA
      override def getQueryString(key: String): Option[String] = query.get(key)
      override val remoteAddress: String = "127.0.0.1"
      override def flashGet(key: String): Option[String] = None
      override def host: String = "localhost"
      override def scheme: String = "http"
    }
    new ContextWikiPage(Seq("Places"), mode)(database, wikiActors, conf, cache, request, site)
  }

  private def draw(drawing: Drawing, url: String = "", sheet: String = "", asked: Map[String, String] = Map.empty, mode: RenderingMode = RenderingMode.Normal): Document =
    Jsoup.parse(views.html.Wiki.map(url, sheet, drawing, asked)(context(mode, asked)).toString)

  private def texts(page: Document, selector: String): Seq[String] = page.select(selector).asScala.map(_.text).toSeq
  private def data(page: Document): JsValue = Json.parse(page.select("script.mapData").first.data)

  "a map's first line" - {
    def read(line: String): Shebang = InterpreterMap.parseShebang(PageContent(s"#!Map$line\nName").argument)
    val sheet = "https://docs.example/d/1/edit#gid=0"

    "names a sheet, by its address and its own name, or none" in {
      assert(read("") === Shebang())
      assert(read(s" $sheet") === Shebang(sheet))
      assert(read(s" $sheet All") === Shebang(sheet, "All"))
    }

    "and the place it opens round, before them or after" in {
      assert(read(s" $sheet All home=Inn") === Shebang(sheet, "All", "Inn"))
      assert(read(s" Home=Inn $sheet All") === Shebang(sheet, "All", "Inn"))
      assert(read(s" $sheet home=Inn") === Shebang(sheet, "", "Inn"))
      assert(read(" home=Inn") === Shebang(home = "Inn"))
      assert(read(" home=") === Shebang())
    }
  }

  "the home of a map is the first place of the name, which is written without its spaces" in {
    val places = Seq(place("Inn"), place("The Old  Inn"), place("The Old Inn"))
    def homes(name: String): Seq[Boolean] = InterpreterMap.withHome(places, name).map(_.home)
    assert(homes("TheOldInn") === Seq(false, true, false))
    assert(homes("Inn") === Seq(true, false, false))
    for (none <- Seq("", "Old", "theoldinn")) assert(homes(none) === Seq(false, false, false), none)
    assert(InterpreterMap.withHome(Seq(place("")), "").map(_.home) === Seq(false), "a place with no name, and no home named")
  }

  "a place" - {
    "is drawn by its score, and says it with no needless nought" in {
      val scores = Seq("10", "9.5", "9", "8.4", "7", "6.9", "6", "5", "2.5", "0.5")
      assert(scores.map(s => place("a", s).look) === Seq("score9", "score9", "score9", "score8", "score7", "score6", "score6", "score5", "score5", "score5"))
      assert(scores.map(s => place("a", s).mark) === Seq("10", "9.5", "9", "8.4", "7", "6.9", "6", "5", "2.5", "0.5"))
    }

    "with no score says none" in {
      for (none <- Seq("", "0", "?")) assert((place("a", none).look, place("a", none).mark) === (("unscored", "")), none)
    }

    // Chosen by the owner on 2026-12-29. Until then the mark of it was the score 9.9, the owner's sheet's: on
    // 61 of its 213 restaurants, and on none of the ten of 187 brought in that day that had been gone to.
    "that is a table's row with no score and no visit is one to visit, and with a visit one with no score" in {
      for (none <- Seq("", "0", "?")) assert(place("a", none, wishable = true).look === "wish", none)
      assert(place("a", wishable = true, visits = 1).look === "unscored")
      assert(place("a", "7", wishable = true).look === "score7")
    }

    "with 9.9 has that score, been to or not" in {
      for (visits <- Seq(0, 3)) assert((place("a", "9.9", visits = visits, wishable = true).look, place("a", "9.9", visits = visits, wishable = true).mark) === (("score9", "9.9")), visits)
    }

    // A page's place has no score for want of anyone to give it one, and a table with no column of scores
    // has none to leave out: a map of offices, or of a city's sights, is not one of places to go to.
    "may be one to visit when it is a row of a #!Map with a column of scores, and not otherwise" in {
      assert(InterpreterMap.locations(Seq("Name", "Score"), Seq(Seq("a", ""), Seq("b", "7")), _ => true).map(_.wishable) === Seq(true, true))
      assert(InterpreterMap.locations(Seq("Name", "Address"), Seq(Seq("a", "")), _ => false).map(_.wishable) === Seq(false))
      assert(place("a").look === "unscored" && !place("a").wish)
    }

    // With no score in its row and no day page that links to it, it would be the first of the places to visit.
    "that is the home has a look of its own, whatever its score, and is not one to visit" in {
      for (score <- Seq("9.9", "9", "")) {
        val home = place("a", score, home = true, wishable = true)
        assert((home.look, home.mark, home.sign, home.wish) === (("home", "", Some("fa-house"), false)), score)
      }
      assert(Seq(place("a", wishable = true), place("a", "9"), place("a")).map(_.sign) === Seq(Some("fa-bookmark"), None, None))
    }

    "is in its neighbourhood, or at its address when that is not read" in {
      val d = drawing()
      assert(d.whereabouts(place("a", address = "서울특별시 마포구 양화로 45 (서교동)")) === "서교동")
      assert(d.whereabouts(place("a", address = "1 Ferry Building, San Francisco")) === "1 Ferry Building, San Francisco")
      assert(d.whereabouts(place("a")) === "")
    }

    "was last visited in the month of the last day page that links to it" in {
      assert(place("a", visits = 2, last = "2026-12-26").lastMonth === Some("2026-12"))
      assert(place("a", visits = 2, last = "2099-12-31<img>").lastMonth === Some("2099-12"))
      assert(place("a").lastMonth === None)
    }

    "has a link for each web address in its row, but no more than those" in {
      val d = drawing()
      assert(d.links(place("a", web = "https://a.example/1 http://b.example javascript:alert(1)")) === Seq("Web" -> "https://a.example/1", "Web" -> "http://b.example"))
      assert(d.links(place("a", note = "see https://a.example")) === Seq.empty, "a cell of text")
    }
  }

  "a video is known by its site" in {
    assert(Seq("https://www.youtube.com/watch?v=1", "https://youtu.be/1", "HTTPS://M.YouTube.com/1", "https://tv.naver.com/v/1", "https://vimeo.com?1").forall(InterpreterMap.isVideo))
    assert(!Seq("https://notyoutube.com/1", "https://blog.example/youtube.com", "https://youtube.com.example/", "https://a.example#youtu.be").exists(InterpreterMap.isVideo))
  }

  "the best place first" - {
    "is by score, of those with the same one by visits, and the ones to visit last" in {
      val d = drawing(place("unrated"), place("wish", wishable = true), place("seven", "7"), place("nine", "9"), place("nine, visited", "9", visits = 3), place("nine, often", "9", visits = 12))
      assert(d.best.map(d.places(_).location.name) === Seq("nine, often", "nine, visited", "nine", "seven", "unrated", "wish"))
      assert(d.order === d.best)
      assert(d.sorts === Seq("score", "near", "often", "lately"))
    }

    "is as written when the scores tell nothing apart" in {
      val d = drawing(place("b", wishable = true), place("a", wishable = true), place("c", wishable = true))
      assert(d.order === Seq(0, 1, 2))
      assert(d.sorts === Seq("written", "near"))
    }

    "puts the ones to visit after the others, whatever the others have" in {
      val d = drawing(place("wish", wishable = true), place("a", "9"), place("b", "9"))
      assert(d.order === Seq(1, 2, 0))
      assert(d.sorts === Seq("score", "near"))
    }

    "puts the home after all of them, and does not take its score for one of theirs" in {
      val home = place("home", "9.9", visits = 3, home = true)
      assert(drawing(home, place("wish", wishable = true), place("a", "9")).order === Seq(2, 1, 0))
      val clinics = drawing(home, place("b", "9"), place("a", "9"))
      assert(clinics.order === Seq(0, 1, 2), "with the others all alike: as written")
      assert(clinics.steps === Seq.empty)
      assert(drawing(place("home", "2", home = true), place("b", "9"), place("a", "8")).steps === Seq(9))
    }

    "is after the order a #!Query gives, when that is another" in {
      val places = Seq(place("a", "5"), place("b", "7"))
      assert(Drawing(places, header, Columns(sorted = Some(0 -> false))).sorts === Seq("written", "score", "near"))
      assert(Drawing(places, header, Columns(sorted = Some(0 -> false))).order === Seq(0, 1))
      assert(Drawing(places, header, Columns(sorted = Some(1 -> true))).sorts === Seq("score", "near"))
    }
  }

  "there is a button only for what there is a use for" - {
    "a tag for each, the most used first, and none for a map of one" in {
      val d = drawing(place("a", tag = "밥"), place("b", tag = "술"), place("c", tag = "술"), place("d"))
      assert(d.tags === Seq("술" -> 2, "밥" -> 1))
      assert(drawing(place("a", tag = "밥"), place("b", tag = "밥")).tags === Seq.empty)
    }

    "a page's keywords one by one" in {
      val d = Drawing(Seq(place("a", tag = "lunch, dinner"), place("b", tag = "dinner")), header, Columns(anyOf = Seq("Tag" -> Seq("dinner", "lunch"))))
      assert(d.tags === Seq("dinner" -> 2, "lunch" -> 1))
    }

    "the four highest scores that tell the places apart" in {
      assert(drawing(Seq("9", "8", "7", "6", "5", "").map(place("a", _, wishable = true)): _*).steps === Seq(6, 7, 8, 9))
      assert(drawing(Seq("7", "7.5", "5").map(place("a", _)): _*).steps === Seq(6, 7))
      assert(drawing(Seq("9", "9").map(place("a", _)): _*).steps === Seq.empty)
    }

    "the parts of the country, for twenty places and in two parts or more" in {
      val seoul = Seq.fill(15)(place("a", address = "서울 마포구 합정동 1")) ++ Seq.fill(4)(place("b", address = "서울 종로구 관훈동 1"))
      val busan = place("c", address = "부산 해운대구 우동 1")
      assert(drawing(seoul: _*).areas === Seq.empty)
      assert(drawing(seoul :+ busan: _*).areas.map(a => a.name -> a.places.size) === Seq("마포" -> 15, "종로" -> 4, "부산" -> 1))
      assert(drawing(Seq.fill(25)(place("a", address = "서울 마포구 합정동 1")): _*).areas === Seq.empty)
    }
  }

  "the page" - {
    val nine = place("Nine \"'\\ <b>", "9", "술", "이자카야", "서울 마포구 서교동 1", "<i>good</i>", "월화수목금 17~26", "https://youtu.be/1 https://a.example", visits = 2, exists = true)
    val wish = place("Wish", "", "밥", address = "부산 해운대구 우동 1", wishable = true)
    val page = draw(drawing(wish, nine))

    "lists the places in their order, each with what is known of it" in {
      val cards = page.select(".mapPlace").asScala.toSeq
      assert(cards.map(_.attr("data-i")) === Seq("1", "0"))
      assert(cards.map(_.className) === Seq("mapPlace score9", "mapPlace wish"))
      assert(cards.map(_.select(".mapBadge").text) === Seq("9", ""))
      assert(cards(1).select(".mapBadge .fa-bookmark").size === 1)
      assert(texts(page, ".placeName") === Seq("Nine \"'\\ <b> 이자카야", "Wish"))
      assert(cards.head.select(".placeName a").attr("href") === "/w/" + logics.wikis.PageNameUrl.encode("Nine \"'\\ <b>"))
      assert(cards(1).select(".placeName a").size === 0, "no link to a page there is not")
      assert(texts(page, ".placeNote") === Seq("<i>good</i>"))
      assert(texts(page, ".placeWhere") === Seq("서교동", "우동"))
      assert(cards.map(_.select(".placeVisits").text) === Seq("2번", ""))
      assert(cards.head.select(".placeAside a").asScala.map(a => a.attr("href") -> a.select("i").attr("class")).toSeq ===
        Seq("https://youtu.be/1" -> "fas fa-play", "https://a.example" -> "fas fa-link"))
    }

    "says its places in a few words, and nothing that is there to be pressed" in {
      assert(Interpreters.snippet(draw(drawing(wish, nine)))(context()) === "2곳 Nine \"'\\ <b> 이자카야 <i>good</i> 서교동 2번 2026-12 Wish 우동")
    }

    "has its names for a reader who cannot see it" in {
      assert(page.select(".mapBadge").asScala.map(_.attr("aria-label")).toSeq === Seq("Nine \"'\\ <b> 9, 지도에서 보기", "Wish 가 볼 곳, 지도에서 보기"))
      for (nameless <- page.select(".mapBar, .mapBody").select("button, select, input, a").asScala if nameless.text.isBlank)
        assert(nameless.attr("aria-label").nonEmpty, nameless.outerHtml)
    }

    "tells the script what it cannot read off the page" in {
      val told = data(page)
      assert((told \ "draw").as[Boolean])
      assert((told \ "key").as[String] === "spec-only")
      assert((told \ "header").as[Seq[String]] === header)
      assert((told \ "columns").as[Map[String, Int]] === Map("name" -> 0, "score" -> 1, "tag" -> 2, "kind" -> 3, "address" -> 4, "note" -> 5, "hours" -> 6))
      assert((told \ "best").as[Seq[Int]] === Seq(1, 0))
      val places = (told \ "places").as[Seq[JsValue]]
      assert(places.map(p => (p \ "score").as[Double]) === Seq(0.0, 9.0))
      assert(places.map(p => (p \ "visits").as[Int]) === Seq(0, 2))
      assert(places.map(p => (p \ "last").asOpt[String]) === Seq(None, Some("2026-12-26")))
      assert(places.map(p => (p \ "korean").asOpt[Boolean]) === Seq(Some(true), Some(true)))
      assert((places(1) \ "hours").as[Seq[Seq[Int]]] === (1 to 5).map(day => Seq(day, 17 * 60, 26 * 60)))
      assert(math.abs((places.head \ "lat").as[Double] - 37.5) <= LatLng.NudgeMax)
      // The script's words are all it has: a key it lacks shows as itself.
      assert((told \ "text").as[Map[String, String]].contains("map.js.close"))
    }

    "asks for what its buttons can" in {
      assert(page.select(".mapKinds button").asScala.map(b => b.attr("data-kind") -> b.select("small").text).toSeq === Seq("" -> "2", "been" -> "1", "wish" -> "1"))
      assert(page.select(".mapTags button").asScala.map(_.attr("data-value")).toSeq === Seq("밥", "술"))
      assert(page.select(".mapScores").size === 0, "one score only")
      assert(page.select(".mapOpen").size === 1)
      assert(page.select(".mapAreas button").asScala.map(_.attr("data-area")).toSeq === Seq(""))
    }

    "gathers more tags than eight in a drop-down" in {
      val many = draw(drawing((1 to 9).map(n => place("a", tag = s"tag$n")): _*))
      assert(many.select("select.mapTags option").asScala.map(_.attr("value")).toSeq === "" +: (1 to 9).map(n => s"tag$n"))
      assert(many.select(".mapTags button").size === 0)
    }

    "has the same places in its table, out of sight until it is asked for" in {
      assert(page.select(".tableArea").hasAttr("hidden") && !page.select(".mapBody").hasAttr("hidden"))
      assert(page.select(".tableArea tbody tr").asScala.map(_.attr("data-i")).toSeq === Seq("0", "1"))
      assert(page.select(".tableArea .circle").asScala.map(_.className).toSeq === Seq("circle wish", "circle score9"))
      val table = draw(drawing(wish, nine), asked = Map("mapView" -> "table"))
      assert(!table.select(".tableArea").hasAttr("hidden") && table.select(".mapBody").hasAttr("hidden"))
      assert(table.select(".mapViews button[aria-pressed=true]").attr("data-view") === "table")
    }

    "opens round its home, when it has one" in {
      assert((data(page) \ "home").asOpt[Int] === None)
      val home = place("Home", "9.9", "밥", home = true)
      val round = draw(drawing(wish, nine, home))
      assert((data(round) \ "home").as[Int] === 2)
      val card = round.select(".mapPlace").last
      assert((card.attr("data-i"), card.className) === (("2", "mapPlace home")), "the last in the list")
      assert(card.select(".mapBadge > .fas.fa-house").size === 1 && card.select(".mapBadge").text === "")
      assert(card.select(".mapBadge").attr("aria-label") === "Home 첫 화면의 기준, 지도에서 보기")
      assert(round.select(".tableArea .circle").asScala.map(_.className).toSeq === Seq("circle wish", "circle score9", "circle home"))
      // One has been at one's home.
      assert(round.select(".mapKinds button").asScala.map(b => b.attr("data-kind") -> b.select("small").text).toSeq === Seq("" -> "3", "been" -> "2", "wish" -> "1"))
    }

    "hands on what its address asks of a column" in {
      val asked = draw(drawing(wish, nine), asked = Map("Score" -> ">=6"))
      assert(asked.select("th[data-value]").asScala.map(th => th.text -> th.attr("data-value")).toSeq === Seq("Score" -> ">=6"))
    }
  }

  // Asked for by the owner on 2026-12-28: where one went in a year, which the day pages are the record of.
  // Asked for by the owner on 2026-12-28. Of the owner's 132 restaurants with visits, 79 were last gone to in 2020 or before.
  "a place that has gone out of business" - {
    "is drawn so whatever its score, and is not one to visit; the home is the home" in {
      for (score <- Seq("9.9", "9", "")) {
        val shut = place("a", score, defunct = true, wishable = true)
        assert((shut.look, shut.mark, shut.sign, shut.wish, shut.defunct) === (("defunct", "", Some("fa-store-slash"), false, true)), score)
      }
      assert(place("a", "9", defunct = true, visits = 3).look === "defunct")
      val home = place("a", defunct = true, home = true)
      assert((home.look, home.defunct) === (("home", false)))
    }

    "is read off a #!Map's hours" in {
      val rows = InterpreterMap.locations(Seq("Name", "영업시간"), Seq(Seq("Open", "매일 11~21"), Seq("Shut", "폐업 2023-05"), Seq("No hours")), _ => false)
      assert(rows.map(row => row.name -> row.defunct) === Seq("Open" -> false, "Shut" -> true, "No hours" -> false))
      val noColumn = InterpreterMap.locations(Seq("Name", "Score"), Seq(Seq("폐업", "9")), _ => false)
      assert(noColumn.map(_.defunct) === Seq(false), "a map with no such column has no such place, whatever its cells say")
    }

    "is after all the others, the ones to visit too, and before the home" in {
      val d = drawing(place("shut", "9.5", defunct = true), place("wish", wishable = true), place("home", home = true), place("six", "6"))
      assert(d.best.map(d.places(_).location.name) === Seq("six", "wish", "shut", "home"))
    }

    "is a kind of its own to choose, when there is more than one kind" in {
      val shut = place("shut", "8", defunct = true, visits = 2)
      val both = drawing(place("a", "9"), shut)
      assert(both.kinds === Seq("been" -> 1, "defunct" -> 1))
      assert(drawing(place("a", "9"), place("b", wishable = true), shut).kinds === Seq("been" -> 1, "wish" -> 1, "defunct" -> 1))
      assert(drawing(shut, place("gone", defunct = true)).kinds === Seq.empty && drawing(place("a", "9")).kinds === Seq.empty)
      val page = draw(both)
      assert(page.select(".mapKinds button").asScala.map(b => (b.attr("data-kind"), b.text, b.select("i").attr("class"))).toSeq ===
        Seq(("", "모두 1", ""), ("been", "가 본 곳 1", ""), ("defunct", "폐업한 곳 1", "fas fa-store-slash")),
        "«모두» is all there is to go to: the ones out of business are asked for by their own button")
    }

    "says so in the list, with its sign for its score, and is never open" in {
      val shut = place("shut", "8", defunct = true, visits = 2, hours = "매일 0~24")
      val page = draw(drawing(place("a", "9", hours = "매일 0~24"), shut))
      val card = page.select(".mapPlace.defunct")
      assert(card.size === 1 && card.select(".mapBadge > .fas.fa-store-slash").size === 1 && card.select(".mapBadge").text === "")
      assert(card.select(".mapBadge").attr("aria-label") === "shut 폐업, 지도에서 보기")
      assert(texts(page, ".mapPlace.defunct .placeFacts > span") === Seq("폐업", "2번", "2026-12"))
      assert(page.select(".tableArea .circle").asScala.map(_.className).toSeq === Seq("circle score9", "circle defunct"))
      assert((data(page) \ "places").as[Seq[JsValue]].map(p => (p \ "hours").isDefined) === Seq(true, false))
    }
  }

  "a place's visits" - {
    "are the day pages that link to it: the last, the first and how many, and how many in each year" in {
      val (visited, years) = InterpreterMap.visits("a", Seq("2019-05-02", "2019-11-30", "2021-01-01", "2021-03-04 부산"))
      assert(visited === Some(DstMaxMinCount("a", "2021-03-04 부산", "2019-05-02", 4)))
      assert(years === Seq("2019" -> 2, "2021" -> 2), "a day page is one with a date in its name, and its year is that date's")
      assert(InterpreterMap.visits("a", Seq.empty) === ((None, Seq.empty)))
    }

    "give the map its years to choose from, the last first, each with how many places; none when there is but one" in {
      val d = drawing(place("a", years = Seq("2019" -> 2, "2021" -> 1)), place("b", years = Seq("2021" -> 5)), place("c"))
      assert(d.years === Seq("2021" -> 2, "2019" -> 1))
      val page = draw(d)
      assert(page.select("select.mapYears option").asScala.map(o => o.attr("value") -> o.text).toSeq === Seq("" -> "간 해", "2021" -> "2021 (2)", "2019" -> "2019 (1)"))
      assert((data(page) \ "places").as[Seq[JsValue]].map(p => (p \ "years").asOpt[Map[String, Int]]) === Seq(Some(Map("2019" -> 2, "2021" -> 1)), Some(Map("2021" -> 5)), None))
      val oneYear = drawing(place("a", years = Seq("2021" -> 3)), place("b", years = Seq("2021" -> 1)))
      assert(oneYear.years === Seq.empty && draw(oneYear).select("select.mapYears").size === 0)
    }
  }

  // Asked for by the owner on 2026-12-28: one of the places the list has, for a reader who cannot choose.
  "a map of two places and more has a button that opens any one of them, which is not there behind its table" in {
    def any(page: Document) = page.select(".mapAsks .mapAny")
    val two = drawing(place("a", "9"), place("b", "8"))
    assert(any(draw(two)).size === 1 && !any(draw(two)).first.parent.hasAttr("hidden"))
    assert(any(draw(two, asked = Map("mapView" -> "table"))).first.parent.hasAttr("hidden"))
    assert(any(draw(drawing(place("a", "9")))).size === 0)
    assert(any(draw(drawing(place("a", "9"), place("Home", home = true)))).size === 0, "the home is no place to choose")
  }

  "a preview draws no map of Google's, and reads no sheet again" in {
    val page = draw(drawing(place("a", "9")), "https://docs.example/sheet", "Places", mode = RenderingMode.Preview)
    assert(page.select(".mapArea, .refreshLink").size === 0)
    assert(page.select(".mapNotDrawn, .sheetLink").size === 2)
    assert(!(data(page) \ "draw").as[Boolean])
  }

  "a map from a sheet links to it and reads it again" in {
    def links(url: String, sheet: String): Seq[String] =
      draw(drawing(place("a", "9")), url, sheet).select(".mapSheet a, .mapSheet button").asScala.map(e => e.className + " " + e.attr("href")).toSeq
    assert(links("https://docs.example/sheet", "Places") === Seq("sheetLink https://docs.example/sheet", "refreshLink "))
    assert(links("", "") === Seq.empty)
    assert(links("javascript:alert(1)", "Places") === Seq("refreshLink "), "a link to a web address only")
  }

  /**
   * Restaurants of nobody's, for test/manual/map-layout/: most of them in one part of Seoul, a few in
   * another and in two other cities. Of every look, with names and notes of several lengths, one named
   * in markup; some have pages, whose ratings can be set from here. The home is at the west end of most.
   */
  private def madeUp: Drawing = {
    val parts = Seq(
      (28, "서울특별시 마포구 양화로 %d (%s)", Seq("서교동", "합정동", "망원동"), LatLng(37.5519, 126.9139), 0.009),
      (5, "서울특별시 종로구 인사동길 %d (%s)", Seq("관훈동"), LatLng(37.5743, 126.9853), 0.004),
      (4, "부산광역시 해운대구 해운대로 %d (%s)", Seq("우동"), LatLng(35.1631, 129.1636), 0.006),
      (3, "전라북도 전주시 완산구 태조로 %d (%s)", Seq("풍남동3가"), LatLng(35.8150, 127.1530), 0.004),
    )
    val first = Seq("가람", "나래", "다솜", "라온", "마루", "바다빛깔고운", "아라", "자람")
    val second = Seq("식당", "국수", "이자카야 본점", "돈까스집", "부엌")
    val notes = Seq("", "점심에는 줄이 길다.", "예약 필요.", "돼지고기와 야채와 육수. 점심에는 줄이 길고 저녁에는 자리가 있다. 셋이 가면 두 가지를 시켜 나누어 먹기 좋고, 밥은 더 준다. 주차장은 없다.")
    def cycle[T](values: Seq[T], i: Int): T = values(i % values.size)

    val points = for ((count, street, neighbourhoods, middle, apart) <- parts; n <- 0 until count) yield {
      // Each a turn of the golden angle on from the one before and farther out: spread as a sunflower's seeds.
      // To a millionth of a degree, 10cm: a cosine's last digit is another on another machine.
      val (turn, out) = (n * 2.39996, apart * math.sqrt((n + 0.5) / count))
      def near(middle: Double, by: Double): Double = math.rint((middle + by) * 1e6) / 1e6
      (street.format(10 + n * 3, cycle(neighbourhoods, n)), LatLng(near(middle.lat, out * math.cos(turn)), near(middle.lng, out * 1.25 * math.sin(turn))))
    }
    val places = points.zipWithIndex.map { case ((address, at), i) =>
      val name = if (i == 4) "<b>굵은</b> 국수 & \"따옴표\"" else s"${cycle(first, i)} ${cycle(second, i)}"
      // Two of each ten are yet to be visited: rows with no score, no day page and no page of their own.
      val toVisit = Set(1, 5)(i % 10)
      val score = cycle(Seq("9", "", "8.5", "8", "7", "", "6.5", "6", "5", ""), i)
      // Two have gone out of business, one of them in the part of the city the map opens on.
      val hours = if (i == 22) "폐업 2023-05" else if (i == 38) "폐업" else cycle(Seq("월화수목금토일 11.5~15, 17~21", "", "월화수목금 17~26", ""), i)
      val row = Seq(name, score, cycle(Seq("밥", "밥", "술"), i), cycle(Seq("한식", "국수", "일식", "돈까스", "양고기(중식)"), i), address, cycle(notes, i),
        hours,
        cycle(Seq("", "https://www.youtube.com/watch?v=1"), i), cycle(Seq("https://a.example/1 https://a.example/2", "", "https://a.example/3"), i))
      // The day pages that link to it: the last of them in 2026, the first in 2019, the others two to a year in the years between.
      val days = (0 until (if (toVisit) 0 else i % 7)).map {
        case 0 => f"2026-${i % 12 + 1}%02d-14"
        case 1 => "2019-05-02"
        case k => f"${2020 + (i + k / 2) % 6}%d-03-${10 + k}%02d"
      }
      val (visited, years) = InterpreterMap.visits(name, days)
      // Every third is a page's place, whose rating can be set from the table: no place to visit yet (Location.wishable).
      val ofPage = i % 3 == 0 && !toVisit
      Place(Location(name, ofPage, address, score, row, OpeningHours.defunct(hours), wishable = !ofPage), at, visited, years = years)
    }
    Drawing(InterpreterMap.withHome(places, "자람식당"), Seq("Name", "Score", "Tag", "Category", "Address", "Comment", "영업시간", "Video", "Web"),
      Columns(rateable = places.map(_.location).filter(_.exists).map(_.name).toSet))
  }

  "the map test/manual/map-layout/ draws is one the page has" in {
    val html = views.html.Wiki.map("https://docs.example/sheet", "Places", madeUp, Map.empty)(context()).toString
    val id = "data-map-id=\"([^\"]+)\"".r.findFirstMatchIn(html).get.group(1)
    // The id is another each time, and the space between the lines is the template's.
    val written = html.replace(id, "places").trim.replaceAll("\\s*\\n\\s*", "\n") + "\n"
    withClue(HarnessFixture.writeAgain(this)) {
      assert(written === HarnessFixture.read(Paths.get("test", "manual", "map-layout", "places.html"), written))
    }
  }
}
