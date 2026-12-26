package com.aha00a.commons.utils

/**
 * What someone typed, as a pattern for SQL's LIKE in which every letter of it stands for itself.
 *
 * Until 2026-12-26 each search put it in as typed, and `%`, `_` and `\` have a meaning of their own
 * there: a search for `a_b` found every page with `a-b` or `a b` in it, one for `%` every page, and
 * one for `C:\Users` none, since a `\` is only the sign that the letter after it stands for itself.
 */
object SqlLikeUtil {
  private def literally(text: String): String = text.replaceAll("""[\\%_]""", """\\$0""")

  def containing(text: String): String = s"%${literally(text)}%"

  def startingWith(text: String): String = s"${literally(text)}%"
}
