package logics.wikis.interpreters

import com.aha00a.commons.Implicits._
import models.ContextWikiPage
import models.PageContent

object InterpreterMermaid extends TraitInterpreter {

  import models.tables.CalculatedLink

  // The diagram as text. Mermaid reads the element's innerHTML and decodes its entities (12.2.0,
  // `run`), so it is handed exactly what was written -- as it already was for every `>`, which the
  // browser hands back as `&gt;`. Until 2026-12-01 the diagram went out as markup, and any HTML in
  // it was put on the page before Mermaid ever saw it.
  override def toHtmlString(content: String)(implicit wikiContext: ContextWikiPage): String = {
    val pageContent: PageContent = PageContent(content)
    """<div class="mermaid" data-nosnippet>""" + pageContent.content.escapeHtml() + """</div>"""
  }

  override def toSeqLink(content: String)(implicit wikiContext: ContextWikiPage): Seq[CalculatedLink] = Seq()
}
