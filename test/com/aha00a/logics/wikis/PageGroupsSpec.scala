package com.aha00a.logics.wikis

import logics.wikis.PageGroups
import org.scalatest.freespec.AnyFreeSpec

class PageGroupsSpec extends AnyFreeSpec {
  /** Every page of `names` linked with every other. */
  private def clique(names: String*): Seq[(String, String)] = names.combinations(2).map { case Seq(a, b) => a -> b }.toSeq

  "pages linked with each other are a group, and one link between two groups leaves them two" in {
    val links = clique("A", "B", "C", "D") ++ clique("X", "Y", "Z") :+ ("D" -> "X")

    // D has a link more than the others of its group, and so has X of its own.
    assert(PageGroups.of(links) === Seq(Seq("D", "A", "B", "C"), Seq("X", "Y", "Z")))
  }

  "a page linked with all of its group comes first in it" in {
    assert(PageGroups.of(Seq("B" -> "Hub", "A" -> "Hub", "C" -> "Hub")) === Seq(Seq("Hub", "A", "B", "C")))
  }

  "neither the order of the links, nor their direction, nor a link written twice changes the groups" in {
    val links = clique("A", "B", "C", "D") ++ clique("K", "L", "M", "N", "O") ++ clique("X", "Y", "Z") ++ Seq("D" -> "X", "Z" -> "K", "A" -> "L")
    val expected = PageGroups.of(links)

    assert(PageGroups.of(links.reverse) === expected)
    assert(PageGroups.of(links.map(_.swap)) === expected)
    assert(PageGroups.of(links ++ links) === expected)
  }

  "groups of groups are found, not only the first round's" in {
    // A ring, each page linked with its two neighbours only: the first round makes twos and threes of
    // them, and stretches of about eight, the square root of the ring, are the best there is.
    val ring = (0 until 64).map(i => f"R$i%02d" -> f"R${(i + 1) % 64}%02d")
    val groups = PageGroups.of(ring)

    assert(groups.flatten.toSet === ring.map(_._1).toSet)
    assert(groups.size <= 16)
  }

  "a page's link to itself makes no group, and no links make none" in {
    assert(PageGroups.of(Seq("A" -> "A")) === Seq.empty)
    assert(PageGroups.of(Seq.empty) === Seq.empty)
  }

  "a wiki's worth of pages is grouped, each page once" in {
    val random = new scala.util.Random(1)
    val links = Seq.fill(6000)(f"P${random.nextInt(3000)}%04d" -> f"P${random.nextInt(3000)}%04d")
    val groups = PageGroups.of(links)

    assert(groups.flatten.distinct.size === groups.flatten.size)
    assert(groups.flatten.toSet === links.filter { case (a, b) => a != b }.flatMap { case (a, b) => Seq(a, b) }.toSet)
    assert(groups.map(_.size) === groups.map(_.size).sorted.reverse)
  }
}
