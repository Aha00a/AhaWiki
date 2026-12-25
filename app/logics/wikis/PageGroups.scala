package logics.wikis

import scala.collection.mutable

/**
 * The groups a wiki's pages fall into by what ties them: pages tied to each other more than to the
 * rest. `[[PageMap]]` draws each as a region of its own.
 *
 * The method is Louvain's. Every page starts as a group of one; each in turn moves to the group of a
 * neighbour where it is tied the most beyond what chance would tie it, while any move is worth
 * making; then each group is taken as one page and the same is done again. Which page moves first
 * changes the outcome, so the pages are taken by name: the same ties give the same groups, and the
 * map keeps its shape from one view to the next.
 */
object PageGroups {
  /**
   * The groups of the pages in `ties`, whose keys are pairs of pages and whose values say how much
   * each pair is tied. The largest group comes first, and a group's pages by name. The higher
   * `fineness`, the smaller the groups: at 1 the method finds the groups it is known for, which in
   * a wiki of a thousand pages swallow each other.
   */
  def of(ties: Map[(String, String), Double], fineness: Double = 1): Seq[Seq[String]] = {
    val pairs: Seq[((String, String), Double)] = ties.toSeq
      .collect { case ((a, b), weight) if a != b && weight > 0 => (if (a < b) (a, b) else (b, a)) -> weight }
      .sorted
    val names: Array[String] = pairs.flatMap { case ((a, b), _) => Seq(a, b) }.distinct.sorted.toArray
    val index: Map[String, Int] = names.zipWithIndex.toMap

    grouped(names.length, pairs.map { case ((a, b), weight) => (index(a), index(b), weight) }, fineness).zipWithIndex
      .groupMap(_._1)(_._2).values.toSeq
      .map(_.toSeq.sorted.map(names(_)))
      .sortBy(group => (-group.size, group.head))
  }

  /** The number of the group each page is in. */
  private def grouped(size: Int, pairs: Seq[(Int, Int, Double)], fineness: Double): Array[Int] = {
    var weights: Array[mutable.LinkedHashMap[Int, Double]] = Array.fill(size)(mutable.LinkedHashMap.empty[Int, Double])
    pairs.foreach { case (a, b, weight) =>
      weights(a)(b) = weights(a).getOrElse(b, 0d) + weight
      weights(b)(a) = weights(b).getOrElse(a, 0d) + weight
    }
    val groupOf: Array[Int] = Array.range(0, size)
    var moved = true
    while (moved) {
      val joined = joinNeighbours(weights, fineness)
      moved = joined.zipWithIndex.exists { case (group, i) => group != i }
      if (moved) {
        // The groups become the pages of the next round, numbered without gaps. A tie within a
        // group is a tie of the new page to itself: it counts in what the page has, and moves nothing.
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
  private def joinNeighbours(weights: Array[mutable.LinkedHashMap[Int, Double]], fineness: Double): Array[Int] = {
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
        def gain(to: Int): Double = toGroup.getOrElse(to, 0d) - fineness * ofGroup(to) * own(i) / all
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
