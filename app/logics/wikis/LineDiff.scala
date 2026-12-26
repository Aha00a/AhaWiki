package logics.wikis

import com.github.difflib.algorithm.Change
import com.github.difflib.algorithm.DiffAlgorithmListener
import com.github.difflib.algorithm.myers.MyersDiff
import com.github.difflib.patch.DeltaType
import com.github.difflib.patch.Patch

import java.util
import scala.jdk.CollectionConverters._

/**
 * What changed from one revision of a page to another, line by line: for the page that shows it, and
 * for blame, which goes through all of them.
 *
 * It takes the square of the number of lines that differ, and revisions are what their writers made
 * them. Until 2026-12-26 nothing stopped it: of 20,000 lines written anew it took 23 seconds, of
 * 100,000 it would have taken ten minutes, at every request for the diff -- and crawlers ask for all
 * there are. So it spends from RenderLimit's account, like a drawing.
 */
object LineDiff {
  // As many steps take the time that a character of a drawing does.
  private val StepsPerCharacter = 4L
  private val StepsBetweenCounts = 4096L

  def apply[A](before: Seq[A], after: Seq[A]): Patch[A] = {
    var steps = 0L
    def taken(n: Long): Unit = {
      steps += n
      if (steps >= StepsBetweenCounts) {
        RenderLimit.spend(steps / StepsPerCharacter)
        steps = 0
      }
    }
    // Lines are asked for by their number, millions of times.
    val (source, target) = (before.toIndexedSeq.asJava, after.toIndexedSeq.asJava)
    val changes = allOfIt(before, after).map(util.List.of(_)).getOrElse(
      new MyersDiff[A]((a, b) => { taken(1); a == b }).computeDiff(source, target, new DiffAlgorithmListener {
        override def diffStart(): Unit = ()
        override def diffStep(value: Int, max: Int): Unit = taken(value)
        override def diffEnd(): Unit = ()
      })
    )
    Patch.generate(source, target, changes)
  }

  /**
   * The one change there is where no line of `before` is in `after`, as none is before a page's first
   * revision. It is what the algorithm finds, too, after the square of the lines.
   */
  private def allOfIt[A](before: Seq[A], after: Seq[A]): Option[Change] = {
    val kind = if (before.isEmpty) DeltaType.INSERT else if (after.isEmpty) DeltaType.DELETE else DeltaType.CHANGE
    val lines = before.toSet
    Option.when((before.nonEmpty || after.nonEmpty) && !after.exists(lines))(new Change(kind, 0, before.size, 0, after.size))
  }
}
