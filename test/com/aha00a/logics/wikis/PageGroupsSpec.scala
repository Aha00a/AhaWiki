package com.aha00a.logics.wikis

import logics.wikis.PageGroups
import org.scalatest.freespec.AnyFreeSpec

class PageGroupsSpec extends AnyFreeSpec {
  private def of(links: Seq[(String, String)]): Seq[Seq[String]] = PageGroups.of(links.map(_ -> 1d).toMap)
  /** Every page of `names` linked with every other. */
  private def clique(names: String*): Seq[(String, String)] = names.combinations(2).map { case Seq(a, b) => a -> b }.toSeq

  "pages linked with each other are a group, and one link between two groups leaves them two" in {
    val links = clique("A", "B", "C", "D") ++ clique("X", "Y", "Z") :+ ("D" -> "X")

    assert(of(links) === Seq(Seq("A", "B", "C", "D"), Seq("X", "Y", "Z")))
  }

  "how much two pages are tied counts" in {
    // A ring of four is one group while its ties are alike, and two once two of them are strong.
    val ring = Seq("A" -> "B", "B" -> "C", "C" -> "D", "D" -> "A")

    assert(of(ring).size <= 2)
    assert(PageGroups.of(Map(("A", "B") -> 5d, ("B", "C") -> 1d, ("C", "D") -> 5d, ("D", "A") -> 1d)) === Seq(Seq("A", "B"), Seq("C", "D")))
    assert(PageGroups.of(Map(("A", "B") -> 1d, ("B", "C") -> 5d, ("C", "D") -> 1d, ("D", "A") -> 5d)) === Seq(Seq("A", "D"), Seq("B", "C")))
  }

  "a higher fineness makes smaller groups" in {
    val ring = (0 until 64).map(i => (f"R$i%02d", f"R${(i + 1) % 64}%02d") -> 1d).toMap

    assert(PageGroups.of(ring, fineness = 3).size > PageGroups.of(ring).size)
  }

  "neither the order of the links nor their direction changes the groups" in {
    val links = clique("A", "B", "C", "D") ++ clique("K", "L", "M", "N", "O") ++ clique("X", "Y", "Z") ++ Seq("D" -> "X", "Z" -> "K", "A" -> "L")
    val expected = of(links)

    assert(of(links.reverse) === expected)
    assert(of(links.map(_.swap)) === expected)
      }

  "groups of groups are found, not only the first round's" in {
    // A ring, each page linked with its two neighbours only: the first round makes twos and threes of
    // them, and stretches of about eight, the square root of the ring, are the best there is.
    val ring = (0 until 64).map(i => f"R$i%02d" -> f"R${(i + 1) % 64}%02d")
    val groups = of(ring)

    assert(groups.flatten.toSet === ring.map(_._1).toSet)
    assert(groups.size <= 16)
  }

  "a page's link to itself makes no group, and no links make none" in {
    assert(of(Seq("A" -> "A")) === Seq.empty)
    assert(of(Seq.empty) === Seq.empty)
  }

  "a wiki's worth of pages is grouped, each page once" in {
    val random = new scala.util.Random(1)
    val links = Seq.fill(6000)(f"P${random.nextInt(3000)}%04d" -> f"P${random.nextInt(3000)}%04d")
    val groups = of(links)

    assert(groups.flatten.distinct.size === groups.flatten.size)
    assert(groups.flatten.toSet === links.filter { case (a, b) => a != b }.flatMap { case (a, b) => Seq(a, b) }.toSet)
    assert(groups.map(_.size) === groups.map(_.size).sorted.reverse)
  }
}
