package com.aha00a.logics.wikis.interpreters

import com.aha00a.tests.provider.EmptyContextWikiPage
import logics.wikis.interpreters.InterpreterMap
import logics.wikis.interpreters.InterpreterMap.Location
import logics.wikis.interpreters.InterpreterMap.LocationLatLngDstMaxMinCount
import models.LatLng
import models.tables.CalculatedLink.DstMaxMinCount
import org.scalatest.freespec.AnyFreeSpec
import play.api.libs.json.Json

/**
 * A place on a map: its dot, and where it comes in the order names are written in. Which names have
 * room is decided in the browser (public/js/AhaWiki.Map.js, test/map.names.test.mjs).
 */
class InterpreterMapSpec extends AnyFreeSpec with EmptyContextWikiPage {
  private def location(name: String, score: String): Location = Location(name, exists = false, s"$name street", score, Seq(name, score))

  private def placed(name: String, score: String, visits: Long = 0): LocationLatLngDstMaxMinCount =
    LocationLatLngDstMaxMinCount(location(name, score), LatLng(37, 127), if (visits == 0) null else DstMaxMinCount(name, "2026-12-26", "2026-01-01", visits))

  "a dot" - {
    "is as large as its score, and never too small to see" in {
      assert(Seq("10", "7.5", "4", "2", "", "0").map(location("a", _).scale) === Seq(10, 7.5, 4, 4, 4, 4))
    }

    "of a place with no score is white with a grey rim, not nothing" in {
      for (none <- Seq("", "0")) {
        val dot = location("a", none)
        assert((dot.fillColor, dot.fillOpacity, dot.strokeColor) === (("#ffffff", 1.0, "#757575")))
      }
    }

    "of a place with one has its colour as before" in {
      val dot = location("a", "10")
      assert((dot.fillColor, dot.fillOpacity, dot.strokeColor) === (("#ff0000", 1.0, "#d40000")))
      assert(location("a", "5").fillOpacity === 0.5)
    }

    "has its name 10px under its rim, whatever its size" in {
      for (score <- Seq("10", "6", "3", "")) {
        val dot = location("a", score)
        assert(math.abs(dot.scale * dot.nameDrop - dot.scale - 10) < 1e-9, score)
      }
    }
  }

  "names are written by score, and of those with the same one by visits" in {
    val places = Seq(placed("unrated", ""), placed("seven", "7"), placed("ten", "10"), placed("ten, visited", "10", 3), placed("ten, often", "10", 12))
    assert(InterpreterMap.nameOrder(places) === Seq(4, 3, 2, 1, 0))
    assert(InterpreterMap.nameOrder(Seq(placed("a", "5"), placed("b", "5"))) === Seq(0, 1), "as they stand when nothing tells them apart")
    assert(InterpreterMap.nameOrder(Seq.empty) === Seq.empty)
  }

  "the map's rows say it to the script" in {
    val places = Seq(placed("Unrated \"'\\ <b>", ""), placed("Nine", "9", 2))
    val html = views.html.Wiki.map("", "", "", Seq("Name", "Score"), places, Map.empty, InterpreterMap.Columns()).toString
    assert("""data-name-order="(\d)"""".r.findAllMatchIn(html).map(_.group(1)).toSeq === Seq("1", "0"))
    val icons = "(?s)data-icon='(.*?)'".r.findAllMatchIn(html).map(m => Json.parse(m.group(1).replaceAll("&quot;", "\""))).toSeq
    assert(icons.map(i => (i \ "scale").as[Double]) === Seq(4, 9))
    assert(icons.map(i => (i \ "labelOrigin" \ "y").as[Double]) === Seq(3.5, 1 + 10.0 / 9))
    // The window a press opens: no «0.0» for a place nobody has rated.
    assert("""<div class="score">([^<]*)</div>""".r.findAllMatchIn(html).map(_.group(1)).toSeq === Seq("9.0"))
  }

  // Each had its place in px until 2026-12-26, and on a phone one lay over another (interpreter.less).
  "the buttons over a map from a sheet are one row, each with a name" in {
    def draw(url: String, sheet: String): String =
      views.html.Wiki.map("", url, sheet, Seq("Name", "Score"), Seq(placed("Nine", "9")), Map.empty, InterpreterMap.Columns()).toString
    val html = draw("https://docs.example/sheet", "Places")
    val row = html.substring(html.indexOf("<div class=\"mapButtons\">"), html.indexOf("<div class=\"tableArea\">"))
    assert("class=\"(poi|sheetLink|refreshLink)\"".r.findAllMatchIn(row).map(_.group(1)).toSeq === Seq("poi", "sheetLink", "refreshLink"))
    assert("<button type=\"button\"[^>]*title=\"[^\"]+\" aria-label=\"[^\"]+\"".r.findAllMatchIn(row).size === 2)
    assert(row.contains("href=\"https://docs.example/sheet\""))
    assert(!draw("", "").contains("mapButtons"))
    assert(!draw("javascript:alert(1)", "Places").contains("class=\"sheetLink\""), "a link to a web address only")
  }
}
