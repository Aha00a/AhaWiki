package com.aha00a.logics.wikis.macros

import logics.ScreenLanguage.Language
import logics.wikis.macros.MacroPageMap
import logics.wikis.macros.MacroPageMap.Drawn
import models.tables.CalculatedLink
import org.scalatest.freespec.AnyFreeSpec

/** Which pages are on the map, what ties them, and what a region is called. How they are grouped is
  * PageGroupsSpec's, what a page gets PageMapDrawnSpec's. */
class MacroPageMapSpec extends AnyFreeSpec {
  private def link(src: String, dst: String, alias: String = ""): CalculatedLink = CalculatedLink(src, dst, alias)
  private def redirect(src: String, dst: String): CalculatedLink = link(src, dst, CalculatedLink.RedirectAlias)
  /** A page linked with `size - 1` others: a group of its own. */
  private def star(name: String, size: Int): Seq[CalculatedLink] = (1 until size).map(i => link(name, f"$name $i%03d"))
  private def namesOf(links: Seq[CalculatedLink]): Set[String] = links.flatMap(l => Seq(l.src, l.dst)).toSet

  private def map(links: Seq[CalculatedLink], readable: Set[String], facts: Seq[(String, String, String)] = Seq.empty, classes: Seq[(String, String)] = Seq.empty): Drawn =
    MacroPageMap.of(links, facts, classes, readable)
  private def pagesOf(drawn: Drawn): Seq[Seq[String]] = drawn.regions.map(_.pages)
  private def linksOf(drawn: Drawn): Set[Set[String]] = {
    val names = pagesOf(drawn).flatten
    drawn.links.map { case (a, b) => Set(names(a), names(b)) }.toSet
  }

  "the links are pairs of places in the regions, each pair once" in {
    val drawn = map(Seq(link("A", "B"), link("B", "A"), link("A", "B", "again"), link("C", "A"), link("A", "A")), Set("A", "B", "C"))

    assert(pagesOf(drawn) === Seq(Seq("A", "B", "C")))
    assert(linksOf(drawn) === Set(Set("A", "B"), Set("A", "C")))
    assert(drawn.links.size === 2)
    assert(drawn.weights === Seq(2, 1, 1))
  }

  "days, months and years are left out, and names that are no readable page" in {
    val days = Seq("2026-12-26", "2026-12", "2026", "--12-26", "--12")
    val links = Seq(link("A", "B"), link("A", "Not Written"), link("Private", "B")) ++ days.flatMap(d => Seq(link(d, "A"), link("B", d)))
    val drawn = map(links, Set("A", "B", "Alone") ++ days)

    assert(pagesOf(drawn).map(_.toSet) === Seq(Set("A", "B")))
    // Of the pages that are no day, and not of the private one.
    assert(drawn.pages === 3)
    assert(drawn.withoutDays)
  }

  "a wiki of nothing but days is drawn by its days" in {
    val drawn = map(Seq(link("2026-12-25", "2026-12-26"), link("2026-12-26", "2026-12-27")), Set("2026-12-25", "2026-12-26", "2026-12-27", "About"))

    assert(pagesOf(drawn).map(_.toSet) === Seq(Set("2026-12-25", "2026-12-26", "2026-12-27")))
    assert(!drawn.withoutDays)
    assert(!drawn.caption(Language.Korean).contains("날짜"))
  }

  "a pair is on the map of a small wiki, and not of a large one" in {
    val pair = Seq(link("Pair A", "Pair B"))
    val some = star("Hub", 20) ++ pair
    val many = star("Hub", MacroPageMap.PagesOfSmallWiki) ++ star("Five", 5) ++ star("Four", 4) ++ pair

    assert(pagesOf(map(some, namesOf(some))).map(_.size) === Seq(20, 2))
    assert(!pagesOf(map(many, namesOf(many))).flatten.exists(name => name.startsWith("Pair") || name.startsWith("Four")))
    assert(pagesOf(map(many, namesOf(many))).flatten.contains("Five"))
  }

  "a redirect" - {
    "is no page of its own: what links to it links to where it goes" in {
      val drawn = map(Seq(redirect("Php", "PHP"), link("Laravel", "Php"), link("PHP", "Zend")), Set("Php", "PHP", "Laravel", "Zend"))

      assert(pagesOf(drawn) === Seq(Seq("PHP", "Laravel", "Zend")))
      assert(linksOf(drawn) === Set(Set("Laravel", "PHP"), Set("PHP", "Zend")))
      assert(drawn.pages === 3)
    }

    "is followed through another, and out of a ring" in {
      val chain = Seq(redirect("A", "B"), redirect("B", "C"), link("X", "A"))
      assert(linksOf(map(chain, Set("A", "B", "C", "X"))) === Set(Set("C", "X")))

      val ring = Seq(redirect("A", "B"), redirect("B", "A"), link("X", "A"), link("X", "Y"))
      assert(linksOf(map(ring, Set("A", "B", "X", "Y"))) === Set(Set("X", "Y")))
    }

    "the reader may not read is not followed" in {
      assert(map(Seq(redirect("Private", "Told"), link("X", "Private")), Set("X", "Told")).size === 0)
    }

    "is a page's only link: a page that calls one of its links so is a page" in {
      val drawn = map(Seq(link("A", "B", "redirect"), link("A", "C")), Set("A", "B", "C"))
      assert(pagesOf(drawn).flatten.toSet === Set("A", "B", "C"))
    }
  }

  "what pages' schemas say alike" - {
    "ties them, with no link between them" in {
      val drawn = map(Seq.empty, Set("One", "Two", "Three"), Seq(("One", "actor", "Kim"), ("Two", "actor", "Kim"), ("Two", "director", "Lee"), ("Three", "director", "Lee")))

      assert(pagesOf(drawn).map(_.toSet) === Seq(Set("One", "Two", "Three")))
      assert(drawn.links === Seq.empty)
      assert(drawn.shared.size === 2)
      // Two has a value in common with each of the others, and they with it alone.
      assert(pagesOf(drawn).flatten.zip(drawn.weights).toMap === Map("One" -> 1, "Two" -> 2, "Three" -> 1))
      assert(drawn.caption(Language.Korean).contains("감독·배우·시리즈"))
    }

    "is one tie when a person is named twice, as director and as actor" in {
      val drawn = map(Seq.empty, Set("One", "Two"), Seq(("One", "actor", "Kim"), ("One", "director", "Kim"), ("Two", "actor", "Kim")))
      assert(drawn.shared === Seq(Seq(0, 1)))
      assert(drawn.weights === Seq(1, 1))
    }

    "does not when too many have it, nor tells of a page the reader may not read" in {
      val studio = (1 to MacroPageMap.MostPagesOfTyingValue + 1).map(i => (s"Film $i", "productionCompany", "Studio"))
      assert(map(Seq.empty, studio.map(_._1).toSet, studio).size === 0)
      assert(map(Seq.empty, studio.map(_._1).toSet - "Film 1", studio).size === MacroPageMap.MostPagesOfTyingValue)
      assert(map(Seq.empty, Set("One"), Seq(("One", "actor", "Kim"), ("Private", "actor", "Kim"))).size === 0)
    }
  }

  "a region is named" - {
    "after its most linked page, and not after one that only lists the rest" in {
      val pages = (1 to 9).map(i => s"Page $i")
      val links = pages.map(link("List", _)) ++ pages.drop(1).map(link(_, "Page 1"))
      val region = map(links, namesOf(links)).regions.head

      assert(region.pages.head === "Page 1")
      assert(region.kind === None)
    }

    "after a list nobody links to, when its pages are linked with nothing else" in {
      assert(map(star("List", 6), namesOf(star("List", 6))).regions.head.pages.head === "List")
    }

    "after what most of its pages are, where no page is linked with much of it" in {
      val films = (1 to 8).map(i => s"Film $i")
      // Each shares an actor with the next, and Film 4 a director with Film 6 besides.
      val facts = films.zip(films.tail).zipWithIndex.flatMap { case ((a, b), i) => Seq((a, "actor", s"Actor $i"), (b, "actor", s"Actor $i")) } ++
        Seq(("Film 4", "director", "Lee"), ("Film 6", "director", "Lee"))
      val drawn = map(Seq.empty, films.toSet, facts, films.map(_ -> "Movie") ++ films.map(_ -> "Rating"))

      assert(drawn.regions.forall(_.kind.exists(_(Language.Korean) == "영화")))
      assert(drawn.regions.exists(_.pages.head == "Film 4"))
    }

    "after its hub, though most of its pages are of one class" in {
      val links = star("Restaurants", 10) ++ Seq(link("Restaurants 001", "Restaurants"))
      val region = map(links, namesOf(links), classes = namesOf(links).toSeq.map(_ -> "Restaurant")).regions.head

      assert(region.pages.head === "Restaurants")
      assert(region.kind === None)
    }
  }

  "the caption says how many of how many, in the reader's language" in {
    val pages = Seq.tabulate(1356)(_.toString)
    val drawn = Drawn(Seq(MacroPageMap.Region(pages, None)), Seq.empty, Seq.empty, pages.map(_ => 0), pages = 1848, withoutDays = true)

    assert(drawn.caption(Language.Korean) === "문서 1,848개 가운데 서로 이어진 1,356개를, 많이 이어진 것끼리 무리 지어 그렸습니다. 날짜 문서는 뺐습니다.")
    assert(drawn.caption(Language.English).startsWith("1,356 of 1,848 pages"))
    assert(map(Seq.empty, Set("A")).caption(Language.Korean) === "서로 이어진 문서가 아직 없습니다.")
  }
}
