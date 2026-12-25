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

  private def map(
    links: Seq[CalculatedLink], readable: Set[String],
    facts: Seq[(String, String, String)] = Seq.empty, classes: Seq[(String, String)] = Seq.empty, alike: Seq[((String, String), Double)] = Seq.empty
  ): Drawn = MacroPageMap.of(links, facts, classes, alike, readable)
  /** Every page of `names` linked with every other. */
  private def clique(names: String*): Seq[CalculatedLink] = names.combinations(2).map { case Seq(a, b) => link(a, b) }.toSeq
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
    "to no page stays on the map, with what links to it" in {
      val list = "schema:Movie:countryOfOrigin:KR"
      val drawn = map(Seq(redirect("Korean Films", list), link("A", "Korean Films"), link("B", "Korean Films"), redirect("KF", "Korean Films")), Set("A", "B", "Korean Films", "KF"))

      assert(pagesOf(drawn).map(_.toSet) === Seq(Set("A", "B", "Korean Films", "KF")))
      assert(pagesOf(drawn).head.head === "Korean Films")
    }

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

  "how much two pages are tied" - {
    "is a matter of the company they keep: a link between strangers does not bring their groups together" in {
      // Two threes, and a list that links to one page of each and is linked with nothing else.
      val links = clique("Novel A", "Novel B", "Novel C") ++ clique("Code A", "Code B", "Code C") ++ Seq(link("ToDo", "Novel A"), link("ToDo", "Code A"), link("Novel B", "Code B"))
      val regions = pagesOf(map(links, namesOf(links))).map(_.toSet)

      assert(regions.exists(region => Set("Novel A", "Novel B", "Novel C").subsetOf(region) && !region.exists(_.startsWith("Code"))))
    }

    "and of their texts: of two links alike in all else, the one between pages of like text holds" in {
      val links = Seq(link("A", "B"), link("B", "C"), link("C", "D"), link("D", "A"))
      val all = Set("A", "B", "C", "D")

      assert(pagesOf(map(links, all, alike = Seq(("A", "B") -> 0.8, ("C", "D") -> 0.8))).map(_.toSet).toSet === Set(Set("A", "B"), Set("C", "D")))
      assert(pagesOf(map(links, all, alike = Seq(("B", "C") -> 0.8, ("A", "D") -> 0.8))).map(_.toSet).toSet === Set(Set("B", "C"), Set("A", "D")))
    }

    "a neighbour that is tied to all sorts counts for less than one that is not" in {
      // "Tool" has one neighbour in common with each of two pages: a résumé that names forty, and a page of its own subject.
      val links = Seq(link("Tool", "Other"), link("Tool", "Kin"), link("Résumé", "Tool"), link("Résumé", "Other"), link("Subject", "Tool"), link("Subject", "Kin")) ++
        star("Résumé", 40) ++ Seq("Other", "Kin").flatMap(page => (1 to 3).map(i => link(page, s"$page $i")))
      val region = pagesOf(map(links, namesOf(links))).find(_.contains("Tool")).get

      assert(region.contains("Kin") && region.contains("Subject"))
      assert(!region.contains("Other"))
    }

    "texts alone tie nothing" in {
      assert(map(Seq.empty, Set("A", "B"), alike = Seq(("A", "B") -> 0.9)).size === 0)
    }
  }

  "films and series" - {
    val korean = (1 to 6).map(i => s"K$i")
    val american = (1 to 5).map(i => s"U$i")
    val from = korean.map((_, "countryOfOrigin", "KR")) ++ american.map((_, "countryOfOrigin", "US"))
    val classes = (korean ++ american).map(_ -> "Movie")
    def titled(drawn: Drawn): Map[String, Set[String]] = drawn.regions.flatMap(region => region.title.map(_(Language.Korean) -> region.pages.toSet)).toMap

    "are put together by country, tied or not, under its name" in {
      val drawn = map(Seq(link("K1", "U1")), (korean ++ american).toSet, from, classes)

      assert(titled(drawn) === Map("한국 영화·드라마" -> korean.toSet, "미국 영화·드라마" -> american.toSet))
      assert(drawn.regions.head.title.map(_(Language.English)) === Some("Films and series, South Korea"))
      // A country is told by the map, and ties no two films.
      assert(drawn.shared === Seq.empty)
    }

    "of two countries are with the one that has more here, and those of countries with few are together" in {
      val more = Seq(("U1", "countryOfOrigin", "GB"), ("U1", "countryOfOrigin", "KR"), ("F1", "countryOfOrigin", "FR"))
      val drawn = map(Seq.empty, (korean ++ american).toSet + "F1", from ++ more, classes :+ ("F1" -> "Movie"))

      assert(titled(drawn) === Map("한국 영화·드라마" -> (korean.toSet + "U1"), "다른 나라 영화·드라마" -> (american.toSet - "U1" + "F1")))
    }

    "are not called those of other countries where there is no other" in {
      val each = Seq("KR", "US", "GB", "FR", "HK").zipWithIndex.map { case (country, i) => (s"F$i", "countryOfOrigin", country) }
      assert(titled(map(Seq.empty, each.map(_._1).toSet, each, each.map(_._1 -> "Movie"))) === Map("영화·드라마" -> each.map(_._1).toSet))
    }

    "take the book and the page of names with them" in {
      val links = Seq(link("Name", "Comic"), link("Comic", "K1"), link("Name", "K1"))
      assert(titled(map(links, korean.toSet ++ Set("Name", "Comic"), from.take(6), classes)) === Map("한국 영화·드라마" -> (korean.toSet ++ Set("Name", "Comic"))))
    }

    "take them when they are alike and the film is not, and leave another subject where it is" in {
      // The comic and the page of names are tied to each other thirty times as much as to the film.
      val links = Seq(link("Name", "Comic"), link("Name", "K1"), link("Flu", "Cold"), link("Flu", "K2"))
      val alike = Seq(("Comic", "Name") -> 0.5, ("Cold", "Flu") -> 0.5)
      val drawn = map(links, korean.toSet ++ Set("Name", "Comic", "Flu", "Cold"), from.take(6), classes :+ ("Comic" -> "ComicSeries"), alike)

      assert(titled(drawn) === Map("한국 영화·드라마" -> (korean.toSet ++ Set("Name", "Comic"))))
      assert(pagesOf(drawn).map(_.toSet).contains(Set("Flu", "Cold")))
    }

    "of a large series are with it, and no film that is not linked with it is" in {
      val series = (1 to 10).map(i => s"M$i")
      val links = series.map(link("Universe", _)) ++ Seq(link("M1", "K1"), link("M2", "K1"), link("M3", "K1"))
      val all = Map("Universe" -> "MovieSeries") ++ (korean ++ series).map(_ -> "Movie")
      val drawn = map(links, all.keySet, (korean ++ series).map((_, "countryOfOrigin", "KR")), all.toSeq)

      assert(titled(drawn) === Map("한국 영화·드라마" -> korean.toSet))
      assert(pagesOf(drawn).exists(pages => pages.head == "Universe" && pages.toSet == series.toSet + "Universe"))
      // With one film fewer it is no large one.
      assert(titled(map(links.filterNot(_.dst == "M10"), all.keySet, (korean ++ series).map((_, "countryOfOrigin", "KR")), all.toSeq)).get("한국 영화·드라마").exists(series.toSet.subsetOf))
    }
  }

  "books and comics" - {
    val books = (1 to 5).map(i => s"B$i")
    val classes = Seq("Book", "BookSeries", "ComicSeries", "Book", "Book").zip(books).map(_.swap)

    "that have no group are put together" in {
      assert(map(Seq.empty, books.toSet, classes = classes).regions.map(region => region.title.map(_(Language.Korean)) -> region.pages.toSet) === Seq(Some("책·만화") -> books.toSet))
      assert(map(Seq.empty, books.toSet, classes = classes.take(4)).size === 0)
    }

    "of a subject stay with it, and those a page only lists do not stay with the list" in {
      val git = clique("Git", "GitHub", "Branch", "Commit", "Merge", "Pro Git")
      val listed = books.map(link("List", _)) ++ Seq(link("List", "X"), link("List", "Y"))
      val drawn = map(git ++ listed, namesOf(git ++ listed), classes = classes :+ ("Pro Git" -> "Book"))

      assert(drawn.regions.find(_.title.isDefined).map(_.pages.toSet) === Some(books.toSet))
      assert(pagesOf(drawn).exists(pages => pages.contains("Pro Git") && pages.contains("Git")))
      assert(pagesOf(drawn).map(_.toSet).contains(Set("List", "X", "Y")))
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
    val drawn = Drawn(Seq(MacroPageMap.Region(pages)), Seq.empty, Seq.empty, pages.map(_ => 0), pages = 1848, withoutDays = true)

    assert(drawn.caption(Language.Korean) === "문서 1,848개 가운데 1,356개를, 가까이 이어진 것끼리 무리 지어 그렸습니다. 날짜 문서와 들어갈 무리가 없는 문서는 뺐습니다.")
    assert(drawn.caption(Language.English).startsWith("1,356 of 1,848 pages"))
    assert(map(Seq.empty, Set("A")).caption(Language.Korean) === "서로 이어진 문서가 아직 없습니다.")
  }
}
