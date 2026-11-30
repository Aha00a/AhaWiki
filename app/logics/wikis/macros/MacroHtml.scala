package logics.wikis.macros

import logics.wikis.RawHtml
import models.ContextWikiPage

/** Its argument, as HTML -- as the render's RawHtml says: as written on a page, as text where nobody vouches for it. */
object MacroHtml extends TraitMacro {
  override def toHtmlString(argument: String)(implicit wikiContext: ContextWikiPage): String =
    wikiContext.rawHtml(RawHtml.Kind.HtmlMacro, argument, argument)
}
