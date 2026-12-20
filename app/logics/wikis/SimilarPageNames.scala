package logics.wikis

/**
 * The pages whose names are close to one that does not exist: what the not-found page offers
 * under «did you mean», since 2026-12-21 (the owner's choice). Until then that page offered only
 * to create it and to search Google and DuckDuckGo, so `AiAgnet` did not lead to `AiAgent`.
 *
 * It reads only the names the reader may see, which the caller passes in and which are already in
 * memory: a page that does not exist is asked for often, by crawlers following old addresses, and
 * looking through the pages' text each time would be a scan of the database per request.
 *
 * Close is, in this order:
 *  - the same name but for case, spaces, `_` and `-` (`aiagent`, `Ai Agent`);
 *  - a few letters off, counting a swapped pair as one (`AiAgnet`) -- one for a name of four
 *    letters or fewer, two up to eight, three beyond;
 *  - one name inside the other, when both are four letters or more (`Agent` and `AiAgent`).
 */
object SimilarPageNames {

  /** The names close to `name`, closest first, no more than `limit`. */
  def of(name: String, names: Iterable[String], limit: Int = 8): Seq[String] = {
    val wanted = key(name)
    if (wanted.isEmpty) return Seq.empty
    val reach = if (wanted.length <= 4) 1 else if (wanted.length <= 8) 2 else 3
    names.iterator
      .filter(_ != name)
      .flatMap { candidate =>
        val k = key(candidate)
        val lengthApart = (k.length - wanted.length).abs
        def byEdits = Option.when(lengthApart <= reach)(distance(wanted, k)).filter(_ <= reach)
        def byContaining = Option.when(wanted.length >= 4 && k.length >= 4 && (k.contains(wanted) || wanted.contains(k)))(reach + 1)
        val score =
          if (k.isEmpty) None
          else if (k == wanted) Some(0)
          else byEdits.orElse(byContaining)
        score.map(s => (s, lengthApart, candidate))
      }
      .toSeq
      .sorted
      .take(limit)
      .map(_._3)
  }

  private def key(s: String): String = s.toLowerCase.filterNot(c => c.isWhitespace || c == '_' || c == '-')

  /** Edits between two strings -- a letter put in, taken out or changed, or two side by side swapped. */
  def distance(a: String, b: String): Int = {
    val d = Array.ofDim[Int](a.length + 1, b.length + 1)
    for (i <- 0 to a.length) d(i)(0) = i
    for (j <- 0 to b.length) d(0)(j) = j
    for (i <- 1 to a.length; j <- 1 to b.length) {
      val cost = if (a(i - 1) == b(j - 1)) 0 else 1
      d(i)(j) = Seq(d(i - 1)(j) + 1, d(i)(j - 1) + 1, d(i - 1)(j - 1) + cost).min
      if (i > 1 && j > 1 && a(i - 1) == b(j - 2) && a(i - 2) == b(j - 1))
        d(i)(j) = d(i)(j).min(d(i - 2)(j - 2) + 1)
    }
    d(a.length)(b.length)
  }
}
