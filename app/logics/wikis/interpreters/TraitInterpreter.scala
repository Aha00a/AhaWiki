package logics.wikis.interpreters

import logics.wikis.RenderLimit
import models.ContextWikiPage
import models.PageContent

trait TraitInterpreter {

  import models.tables.CalculatedLink
  import models.tables.CalculatedSchemaOrg
  import org.jsoup.Jsoup
  import org.jsoup.nodes.TextNode
  import scala.jdk.CollectionConverters._

  val name: String = getClass.getSimpleName.replaceAll("^Interpreter", "").replaceAll("""\$$""", "")

  def toHtmlString(content: String)(implicit wikiContext: ContextWikiPage): String

  def toSeqLink(content: String)(implicit wikiContext: ContextWikiPage): Seq[CalculatedLink]

  def toSeqSchemaOrg(content: String)(implicit wikiContext: ContextWikiPage): Seq[CalculatedSchemaOrg] = Seq()

  // The same three, for a caller that has already split the text into directives and body.
  // `Interpreters` has, to find the interpreter; building a `PageContent` splits the whole text
  // into lines, and until 2026-11-01 the interpreter it chose split it again. An interpreter
  // that works on the `PageContent` ([[TraitInterpreterOfPageContent]]) keeps the one it is
  // given; the rest take the text as before.
  def toHtmlString(pageContent: PageContent)(implicit wikiContext: ContextWikiPage): String = toHtmlString(pageContent.raw)

  def toSeqLink(pageContent: PageContent)(implicit wikiContext: ContextWikiPage): Seq[CalculatedLink] = toSeqLink(pageContent.raw)

  def toSeqSchemaOrg(pageContent: PageContent)(implicit wikiContext: ContextWikiPage): Seq[CalculatedSchemaOrg] = toSeqSchemaOrg(pageContent.raw)

  def toText(content: String)(implicit wikiContext: ContextWikiPage): String = toText(PageContent(content))

  def toText(pageContent: PageContent)(implicit wikiContext: ContextWikiPage): String = {
    val html = toHtmlString(pageContent)
    // Taken apart, the HTML is many times its own size.
    RenderLimit.spend(4L * html.length)
    val document = Jsoup.parse(html)
    document.select(".headingNumber").remove()
    // The contents list a page of seven or more headings gets. It is the headings again, so the
    // text -- a page's description, its link preview, its terms for similar pages -- began with
    // every heading title in a row until 2026-11-21. Matched by its toggle button, because an
    // author's own `#!var class toc` wraps the whole page in a plain `div.toc`.
    document.select("div.toc:has(> button.tocToggle)").remove()
    // document.select(".schema dt").remove()
    // What a Copyable shows is its field's value, which is not text; its one piece of text is the
    // note its button shows for a second. Until 2026-12-18 a description or a link preview read
    // «Copied!!» where the value was. A Secret is drawn with the same field (MacroSecret), and
    // nothing of it is text: it goes first, so that what is left is every Copyable.
    document.select("span.MacroSecret").remove()
    document.select("span.MacroCopyable").asScala.foreach(copyable => copyable.replaceWith(new TextNode(copyable.select("input").attr("value"))))
    document.text()
  }
}

/**
 * An interpreter whose work starts from the split text. It implements the `PageContent` forms;
 * the `String` forms split and delegate, here, once, rather than as a copy in each such
 * interpreter -- there were two the day this was written.
 */
trait TraitInterpreterOfPageContent extends TraitInterpreter {

  import models.tables.CalculatedLink
  import models.tables.CalculatedSchemaOrg

  override def toHtmlString(pageContent: PageContent)(implicit wikiContext: ContextWikiPage): String

  override def toSeqLink(pageContent: PageContent)(implicit wikiContext: ContextWikiPage): Seq[CalculatedLink]

  override def toSeqSchemaOrg(pageContent: PageContent)(implicit wikiContext: ContextWikiPage): Seq[CalculatedSchemaOrg]

  final override def toHtmlString(content: String)(implicit wikiContext: ContextWikiPage): String = toHtmlString(PageContent(content))

  final override def toSeqLink(content: String)(implicit wikiContext: ContextWikiPage): Seq[CalculatedLink] = toSeqLink(PageContent(content))

  final override def toSeqSchemaOrg(content: String)(implicit wikiContext: ContextWikiPage): Seq[CalculatedSchemaOrg] = toSeqSchemaOrg(PageContent(content))
}
