package com.aha00a.logics.wikis.macros

import logics.ScreenLanguage.Language
import logics.wikis.macros.MacroPageMap
import models.tables.CalculatedLink
import org.scalatest.freespec.AnyFreeSpec

/** Which pages are on the map. How they are grouped is PageGroupsSpec's, what a page gets PageMapDrawnSpec's. */
class MacroPageMapSpec extends AnyFreeSpec {
  private def link(src: String, dst: String, alias: String = ""): CalculatedLink = CalculatedLink(src, dst, alias)
  /** A page linked with `size - 1` others: a group of its own. */
  private def star(name: String, size: Int): Seq[CalculatedLink] = (1 until size).map(i => link(name, f"$name $i%03d"))
  private def namesOf(links: Seq[CalculatedLink]): Set[String] = links.flatMap(l => Seq(l.src, l.dst)).toSet

  "the links are pairs of places in the groups, each pair once" in {
    val drawn = MacroPageMap.of(Seq(link("A", "B"), link("B", "A"), link("A", "B", "again"), link("C", "A"), link("A", "A")), Set("A", "B", "C"))
    val names = drawn.groups.flatten

    assert(drawn.groups === Seq(Seq("A", "B", "C")))
    assert(drawn.links.map { case (a, b) => Set(names(a), names(b)) }.toSet === Set(Set("A", "B"), Set("A", "C")))
    assert(drawn.links.size === 2)
  }

  "days, months and years are left out, and names that are no readable page" in {
    val days = Seq("2026-12-26", "2026-12", "2026", "--12-26", "--12")
    val links = Seq(link("A", "B"), link("A", "Not Written"), link("Private", "B")) ++ days.flatMap(d => Seq(link(d, "A"), link("B", d)))
    val drawn = MacroPageMap.of(links, Set("A", "B", "Alone") ++ days)

    assert(drawn.groups === Seq(Seq("A", "B")))
    // Of the pages that are no day, and not of the private one.
    assert(drawn.pages === 3)
    assert(drawn.withoutDays)
  }

  "a wiki of nothing but days is drawn by its days" in {
    val drawn = MacroPageMap.of(Seq(link("2026-12-25", "2026-12-26"), link("2026-12-26", "2026-12-27")), Set("2026-12-25", "2026-12-26", "2026-12-27", "About"))

    assert(drawn.groups === Seq(Seq("2026-12-26", "2026-12-25", "2026-12-27")))
    assert(!drawn.withoutDays)
    assert(!drawn.caption(Language.Korean).contains("날짜"))
  }

  "a pair is on the map of a small wiki, and not of a large one" in {
    val pair = Seq(link("Pair A", "Pair B"))
    val some = star("Hub", 20) ++ pair
    val many = star("Hub", MacroPageMap.PagesDrawnWithSmallGroups) ++ star("Five", 5) ++ star("Four", 4) ++ pair

    assert(MacroPageMap.of(some, namesOf(some)).groups.map(_.size) === Seq(20, 2))
    assert(MacroPageMap.of(many, namesOf(many)).groups.map(_.head) === Seq("Hub", "Five"))
  }

  "the caption says how many of how many, in the reader's language" in {
    val drawn = MacroPageMap.Drawn(Seq(Seq.tabulate(1356)(_.toString)), Seq.empty, pages = 1848, withoutDays = true)

    assert(drawn.caption(Language.Korean) === "문서 1,848개 가운데 서로 이어진 1,356개를, 많이 이어진 것끼리 무리 지어 그렸습니다. 날짜 문서는 뺐습니다.")
    assert(drawn.caption(Language.English).startsWith("1,356 of 1,848 pages"))
    assert(MacroPageMap.of(Seq.empty, Set("A")).caption(Language.Korean) === "서로 이어진 문서가 아직 없습니다.")
  }
}
