package logics.wikis.interpreters
import logics.wikis.RawHtml
import models.{PageContent, ContextWikiPage}
import scala.util.matching.Regex

/**
 * Markdown, by txtmark. txtmark hands on whatever HTML the text holds and links to any address,
 * `javascript:` too, so a block is HTML written to go out as written, as `#!Html` is -- RawHtml
 * decides what a render does with it, and who may add one.
 *
 * Not txtmark's safe mode, nor a cleaner over its output: the blocks on the owner's wikis would
 * draw differently, and telling what in a Markdown text makes HTML from what does not is the
 * cleaner's whole job, which nothing here would do better than leaving the block to the people the
 * site names.
 */
object InterpreterMarkdown extends TraitInterpreter {

  import models.tables.CalculatedLink

  private val regexMarkdownInlineLink: Regex = """(?<!\!)\[([^\]]*)\]\(([^)]*)\)""".r
  private val regexMarkdownAutoLink: Regex = """<([a-zA-Z][a-zA-Z0-9+.-]*://[^>\s]+)>""".r

  override def toHtmlString(content: String)(implicit wikiContext: ContextWikiPage): String = {
    val body = PageContent(content).content
    wikiContext.rawHtml(RawHtml.Kind.Markdown, body, com.github.rjeschke.txtmark.Processor.process(body))
  }

  override def toSeqLink(content: String)(implicit wikiContext: ContextWikiPage): Seq[CalculatedLink] = {
    val inlineLinks = regexMarkdownInlineLink
      .findAllMatchIn(content)
      .flatMap { m =>
        parseDestination(m.group(2)).map(dst => CalculatedLink(wikiContext.name, dst, m.group(1)))
      }
      .toSeq

    val autoLinks = regexMarkdownAutoLink
      .findAllMatchIn(content)
      .map(m => CalculatedLink(wikiContext.name, m.group(1), ""))
      .toSeq

    inlineLinks ++ autoLinks
  }

  private def parseDestination(raw: String): Option[String] = {
    val trimmed = Option(raw).getOrElse("").trim
    if (trimmed.isEmpty) {
      None
    } else if (trimmed.startsWith("<")) {
      val index = trimmed.indexOf('>')
      if (index > 1) {
        Some(trimmed.substring(1, index))
      } else {
        None
      }
    } else {
      Some(trimmed.takeWhile(!_.isWhitespace))
    }
  }
}
