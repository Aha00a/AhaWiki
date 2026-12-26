package logics.wikis

import scala.annotation.tailrec
import scala.collection.mutable

class ExtractConvertInjectVariable {
  val variables: mutable.Map[String, String] = mutable.Map.empty

  def extract(content: String): String = content

  /**
   * `content` with each variable it names replaced by its value. A `{{name}}` that names none stays,
   * and a value is not looked at again.
   *
   * What comes of it is counted before it is made: a value is as long as its author likes, and may
   * be used as often.
   */
  def applyVariables(content: String): String = {
    val replaced = ExtractConvertInjectVariable.uses(content).flatMap(use => variables.get(use.name).map(use -> _)).toSeq
    if (replaced.isEmpty) content
    else {
      val length = replaced.foldLeft(content.length.toLong) { case (sum, (use, value)) => sum - (use.until - use.from) + value.length }
      RenderLimit.spend(length)
      val sb = new java.lang.StringBuilder(length.toInt)
      var end = 0
      for ((use, value) <- replaced) {
        sb.append(content, end, use.from).append(value)
        end = use.until
      }
      sb.append(content, end, content.length).toString
    }
  }
}

object ExtractConvertInjectVariable {
  /** A variable named in a text, as `{{name}}`, and where. */
  final case class Use(from: Int, until: Int, name: String)

  /**
   * The variables `content` names: `{{`, then anything without a `}`, then `}}`. MacroSecret.redact
   * asks this too, to find the variables a Secret takes its value from.
   *
   * The text is read once. Until 2026-12-26 this was a pattern, which went on to the next `}` from
   * every `{{` there was: 40,000 of them and no `}` took seconds, before anything was drawn.
   */
  def uses(content: String): Iterator[Use] = {
    @tailrec def next(from: Int): Option[Use] = {
      val open = content.indexOf("{{", from)
      val close = if (open < 0) -1 else content.indexOf('}', open + 2)
      if (close < 0) None
      else if (close == open + 2) next(open + 1)
      else if (content.startsWith("}}", close)) Some(Use(open, close + 2, content.substring(open + 2, close)))
      // Whatever opens before this `}` would end at it, and it does not close.
      else next(close + 1)
    }
    Iterator.unfold(0)(from => next(from).map(use => (use, use.until)))
  }
}
