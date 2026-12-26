package logics.wikis.macros

import com.aha00a.commons.utils.LetterUtil
import logics.wikis.WikiSnippet
import logics.wikis.interpreters.InterpreterWiki
import models.ContextWikiPage

object MacroTitleIndex extends TraitMacro {
  override def isBlock: Boolean = true
  override def toHtmlString(argument: String)(implicit wikiContext: ContextWikiPage): String = {
    val listPageName: Seq[String] = wikiContext.seqPageNameByPermission
    InterpreterWiki.toHtmlString(
      listPageName.groupBy(LetterUtil.firstLetterForIndex).toList.sortBy(_._1).map {
        case (k, v) => s"== ${WikiSnippet.asLiteralText(k.toString)}\n" + v.map(s => s" 1. ${WikiSnippet.pageLink(s)}").mkString("\n")
      }.mkString("\n")
    )
  }
}
