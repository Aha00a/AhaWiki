package logics.wikis

import scala.collection.mutable
import scala.util.matching.Regex

class ExtractConvertInjectVariable {
  val variables: mutable.Map[String, String] = mutable.Map.empty

  def extract(content: String): String = content

  def applyVariables(content: String): String = {
    ExtractConvertInjectVariable.regexReference.replaceAllIn(content, m => {
      val key = m.group(1)
      Regex.quoteReplacement(variables.getOrElse(key, s"{{$key}}"))
    })
  }
}

object ExtractConvertInjectVariable {
  /**
   * A use of a variable, `{{name}}`, with the name in group 1. MacroSecret.redact reads the same
   * pattern to find the variables a Secret takes its value from, so it lives where both can reach it.
   */
  val regexReference: Regex = """\{\{([^}]+)\}\}""".r
}
