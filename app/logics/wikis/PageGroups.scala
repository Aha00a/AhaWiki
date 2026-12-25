package logics.wikis

import scala.collection.mutable

/**
 * The groups a wiki's pages fall into by the links between them: pages linked with each other more
 * than with the rest. `[[PageMap]]` draws each as a region of its own.
 *
 * The method is Louvain's. Every page starts as a group of one; each in turn moves to the group of a
 * neighbour where it is linked the most beyond what chance would link it, while any move is worth
 * making; then each group is taken as one page and the same is done again. Which page moves first
 * changes the outcome, so the pages are taken by name: the same links give the same groups, and the
 * map keeps its shape from one view to the next.
 */
object PageGroups {
  /** A group's pages, the most linked first. The largest group comes first; the names decide among equals. */
  def of(links: Iterable[(String, String)]): Seq[Seq[String]] = {
    val names: Array[String] = links.flatMap { case (a, b) => Seq(a, b) }.toArray.distinct.sorted
    val index: Map[String, Int] = names.zipWithIndex.toMap
    val pairs: Seq[(Int, Int)] = links.iterator
      .map { case (a, b) => (index(a), index(b)) }
      .collect { case (a, b) if a != b => (a min b, a max b) }
      .toSeq.distinct
    val linked: Map[Int, Int] = pairs.flatMap { case (a, b) => Seq(a, b) }.groupMapReduce(identity)(_ => 1)(_ + _)

    grouped(names.length, pairs).zipWithIndex
      .collect { case (group, i) if linked.contains(i) => group -> i }
      .groupMap(_._1)(_._2).values.toSeq
      .map(_.toSeq.sortBy(i => (-linked(i), names(i))).map(names(_)))
      .sortBy(group => (-group.size, group.head))
  }

  /** The number of the group each page is in. */
  private def grouped(size: Int, pairs: Seq[(Int, Int)]): Array[Int] = {
    var weights: Array[mutable.LinkedHashMap[Int, Double]] = Array.fill(size)(mutable.LinkedHashMap.empty[Int, Double])
    pairs.sorted.foreach { case (a, b) =>
      weights(a)(b) = 1
      weights(b)(a) = 1
    }
    val groupOf: Array[Int] = Array.range(0, size)
    var moved = true
    while (moved) {
      val joined = joinNeighbours(weights)
      moved = joined.zipWithIndex.exists { case (group, i) => group != i }
      if (moved) {
        // The groups become the pages of the next round, numbered without gaps. A link within a
        // group is a link of the new page to itself: it counts in what the page has, and moves nothing.
        val numbers = joined.distinct.zipWithIndex.toMap
        val next = Array.fill(numbers.size)(mutable.LinkedHashMap.empty[Int, Double])
        weights.zipWithIndex.foreach { case (row, i) =>
          val from = next(numbers(joined(i)))
          row.foreach { case (j, weight) =>
            val to = numbers(joined(j))
            from(to) = from.getOrElse(to, 0d) + weight
          }
        }
        groupOf.indices.foreach(i => groupOf(i) = numbers(joined(groupOf(i))))
        weights = next
      }
    }
    groupOf
  }

  // A move has to be worth more than this. Two groups a page is as well off in would otherwise pass it
  // back and forth on the last digit of a sum, for ever.
  private val WorthMoving = 1e-9

  /** One round: the group each page ends in, named by one of the pages that started it. */
  private def joinNeighbours(weights: Array[mutable.LinkedHashMap[Int, Double]]): Array[Int] = {
    val own: Array[Double] = weights.map(_.valuesIterator.sum)
    val all: Double = own.sum
    val group: Array[Int] = Array.range(0, weights.length)
    val ofGroup: Array[Double] = own.clone()
    var moved = all > 0
    while (moved) {
      moved = false
      weights.indices.foreach { i =>
        val toGroup = mutable.LinkedHashMap.empty[Int, Double]
        weights(i).foreach { case (j, weight) => if (j != i) toGroup(group(j)) = toGroup.getOrElse(group(j), 0d) + weight }
        val from = group(i)
        ofGroup(from) -= own(i)
        def gain(to: Int): Double = toGroup.getOrElse(to, 0d) - ofGroup(to) * own(i) / all
        var best = from
        var bestGain = gain(from)
        toGroup.keysIterator.foreach { to =>
          val worth = gain(to)
          if (worth > bestGain + WorthMoving) {
            best = to
            bestGain = worth
          }
        }
        ofGroup(best) += own(i)
        if (best != from) {
          group(i) = best
          moved = true
        }
      }
    }
    group
  }
}
