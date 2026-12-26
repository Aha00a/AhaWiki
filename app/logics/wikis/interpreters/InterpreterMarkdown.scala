package logics.wikis.interpreters
import logics.wikis.RawHtml
import logics.wikis.RenderLimit
import logics.wikis.RenderLimit.LimitedPattern
import models.{PageContent, ContextWikiPage}
import org.commonmark.node.AbstractVisitor
import org.commonmark.node.FencedCodeBlock
import org.commonmark.parser.IncludeSourceSpans
import org.commonmark.parser.Parser
import org.commonmark.renderer.html.HtmlRenderer
import scala.util.matching.Regex

/**
 * Markdown, by commonmark-java. It hands on whatever HTML the text holds and links to any address,
 * `javascript:` too, so a block is HTML written to go out as written, as `#!Html` is -- RawHtml
 * decides what a render does with it, and who may add one.
 *
 * Not its `escapeHtml` and `sanitizeUrls`, nor a cleaner over its output: the blocks on the owner's
 * wikis would draw differently, and telling what in a Markdown text makes HTML from what does not is
 * the cleaner's whole job, which nothing here would do better than leaving the block to the people
 * the site names.
 *
 * Until 2026-12-26 it was txtmark, whose last release is of 2015. At every mark of emphasis txtmark
 * tries the rest of the text anew, so a few hundred characters could keep a thread for longer than
 * anyone waited, and a preview draws what anyone sends. Nothing can stop a library that asks nobody,
 * and what it takes cannot be told from the text without doing it. commonmark-java drew 31 of the 32
 * blocks on the wikis the same, and the last one right, a fenced code block; and 3,023 of
 * schema.org's 3,031 descriptions, most of the others better: a list right under a paragraph is a
 * list.
 */
object InterpreterMarkdown extends TraitInterpreter {

  import models.tables.CalculatedLink

  private val regexMarkdownInlineLink: Regex = """(?<!\!)\[([^\]]*)\]\(([^)]*)\)""".limited
  private val regexMarkdownAutoLink: Regex = """<([a-zA-Z][a-zA-Z0-9+.-]*://[^>\s]+)>""".limited

  private val parser: Parser = Parser.builder().build()
  private val renderer: HtmlRenderer = HtmlRenderer.builder().build()

  override def toHtmlString(content: String)(implicit wikiContext: ContextWikiPage): String = {
    val body = PageContent(content).content
    wikiContext.rawHtml(RawHtml.Kind.Markdown, body, draw(body))
  }

  private def draw(body: String): String = {
    RenderLimit.spendOnLines(body)
    RenderLimit.spend(5L * body.length + costOfMarks(body))
    // An address defined once may be used a thousand times, so what is made is counted as it is made.
    val html = new RenderLimit.Counted
    renderer.render(parser.parse(body), html)
    html.toString
  }

  /** A mark is a text of its own until the library has seen what it is for: that, in RenderLimit's characters. */
  private val CostOfMark = 40L

  /**
   * What the marks of `body` may cost at the worst, in RenderLimit's characters. The library goes
   * over most texts once, but not over all: from a mark that may close something it goes back over
   * the marks before it, and for a `]` that may end a link it copies what stands since the `[`. It
   * does both within a paragraph, so a blank line ends the count. Of 6,700 texts of random marks that
   * this let through, up to a megabyte and a half long, none took two seconds.
   */
  private def costOfMarks(body: String): Long = {
    var cost, marks, closers, length = 0L
    def endParagraph(): Unit = {
      cost += CostOfMark * marks + marks * marks / 32 + closers * length / 12
      marks = 0; closers = 0; length = 0
    }
    body.linesIterator.foreach { line =>
      if (line.isBlank) endParagraph()
      length += line.length
      line.foreach {
        case '*' | '_' | '[' => marks += 1
        case ']' => marks += 1; closers += 1
        case '!' | '&' | '<' | '`' | '\\' => cost += CostOfMark
        case _ =>
      }
    }
    endParagraph()
    cost
  }

  // Takes a text apart into its blocks and leaves what is written in them, which is what costs.
  private val blockParser: Parser = Parser.builder()
    .includeSourceSpans(IncludeSourceSpans.BLOCKS)
    .inlineParserFactory(_ => (_, _) => ())
    .build()

  /**
   * Where the code blocks between fences stand in `body`, the fences included, as the library reads
   * them: one in a quote ends with the quote though nothing closes it. For
   * ExtractConvertInjectBackQuote, which reads the backticks of the rest. Not those that are code only
   * for being indented: a line may be by mistake, and a short Secret on it would be shown.
   */
  def codeBlocks(body: String): Seq[(Int, Int)] = {
    RenderLimit.spendOnLines(body)
    val found = Seq.newBuilder[(Int, Int)]
    blockParser.parse(body).accept(new AbstractVisitor {
      override def visit(code: FencedCodeBlock): Unit = {
        val lines = code.getSourceSpans
        val last = lines.get(lines.size - 1)
        found += ((lines.get(0).getInputIndex, last.getInputIndex + last.getLength))
      }
    })
    found.result()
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
