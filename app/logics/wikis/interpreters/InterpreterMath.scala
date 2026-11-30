package logics.wikis.interpreters
import com.aha00a.commons.Implicits._
import models.{PageContent, ContextWikiPage}

object InterpreterMath extends TraitInterpreter {

  import models.tables.CalculatedLink

  // The formula as text: MathJax reads the text of the element, so `&lt;` in the HTML is `<` to it.
  // Until 2026-12-01 it went out as markup -- `a<b` lost what followed it to a tag, and any HTML in
  // a block was put on the page as such. None of the 35 formulas on the owner's wikis held markup.
  override def toHtmlString(content: String)(implicit wikiContext: ContextWikiPage): String = {
    val pageContent: PageContent = PageContent(content)
    """<span class="mathjax">$___$""" + pageContent.content.escapeHtml() + """$___$</span>"""
  }

  override def toSeqLink(content: String)(implicit wikiContext: ContextWikiPage): Seq[CalculatedLink] = Seq()
}
