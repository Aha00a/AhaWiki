package com.aha00a.logics.wikis.macros

import logics.ScreenLanguage.Language
import logics.wikis.macros.MacroPageMap
import models.tables.CalculatedLink
import org.scalatest.freespec.AnyFreeSpec

/** Which pages stand for a wiki too large to be drawn whole. What a page draws is PageMapDrawnSpec's. */
class MacroPageMapSpec extends AnyFreeSpec {
  private def link(src: String, dst: String, alias: String = ""): CalculatedLink = CalculatedLink(src, dst, alias)
  private def pairs(links: Seq[CalculatedLink]): Set[(String, String)] = links.map(l => l.src -> l.dst).toSet

  "the most linked pages" - {
    "are those with the most others, and the links between them" in {
      val links = Seq(link("Hub", "A"), link("Hub", "B"), link("Hub", "C"), link("A", "B"), link("C", "D"))
      val pages = Set("Hub", "A", "B", "C", "D")

      // Hub 3, then A, B and C with 2 each: the names decide among those.
      assert(pairs(MacroPageMap.mostLinked(links, pages, limit = 3)) === Set("Hub" -> "A", "Hub" -> "B", "A" -> "B"))
      assert(pairs(MacroPageMap.mostLinked(links, pages, limit = 5)) === pairs(links))
    }

    "are counted by the pages at the other end, not by how often they are linked" in {
      val often = Seq(link("A", "B"), link("A", "B", "again"), link("B", "A"), link("B", "A", "and again"))
      val links = often ++ Seq(link("Hub", "X"), link("Hub", "Y"))

      // Were every link counted, A and B would have four each to Hub's two.
      assert(pairs(MacroPageMap.mostLinked(links, Set("A", "B", "Hub", "X", "Y"), limit = 2)) === Set.empty)
      assert(pairs(MacroPageMap.mostLinked(links, Set("A", "B", "Hub", "X", "Y"), limit = 4)) === Set("A" -> "B", "B" -> "A", "Hub" -> "X"))
    }

    "are neither days, months nor years, nor names no page has" in {
      val days = Seq("2026-12-26", "2026-12", "2026", "--12-26", "--12")
      val links = Seq(link("A", "B"), link("A", "Not Written")) ++ days.flatMap(d => Seq(link(d, "A"), link(d, "B"), link("A", d)))

      assert(pairs(MacroPageMap.mostLinked(links, Set("A", "B") ++ days)) === Set("A" -> "B"))
    }

    "leave out a page's link to itself" in {
      assert(MacroPageMap.mostLinked(Seq(link("A", "A")), Set("A")) === Seq.empty)
    }
  }

  "the caption says how many of how many, in the reader's language" in {
    assert(MacroPageMap.caption(147, 3995, Language.Korean).startsWith("<p>문서 3,995개 가운데 서로 많이 이어진 147개입니다."))
    assert(MacroPageMap.caption(147, 3995, Language.English).startsWith("<p>The 147 pages most linked with each other, of 3,995."))
  }
}
