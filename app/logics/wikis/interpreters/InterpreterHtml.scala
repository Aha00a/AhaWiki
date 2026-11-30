package logics.wikis.interpreters

import logics.wikis.RawHtml
import models.{PageContent, ContextWikiPage}

/** Its body, as HTML -- as the render's RawHtml says: as written on a page, as text where nobody vouches for it. */
object InterpreterHtml extends TraitInterpreter {

  import models.tables.CalculatedLink

  override def toHtmlString(content: String)(implicit wikiContext: ContextWikiPage): String = {
    val body = PageContent(content).content
    wikiContext.rawHtml(RawHtml.Kind.HtmlBlock, body, body)
  }

  override def toSeqLink(content: String)(implicit wikiContext: ContextWikiPage): Seq[CalculatedLink] = Seq()
}
