package logics.wikis

import com.aha00a.commons.Implicits._
import com.aha00a.commons.utils.ShebangUtil
import logics.wikis.interpreters.Interpreters
import models.ContextWikiPage
import models.PageContent

class ExtractConvertInjectInterpreter() extends ExtractConvertInject {
  private case class InterpreterChunk(lineStart: Int, lineEnd: Int)
  private var extractedLineToOriginalLine: Vector[Int] = Vector(1)

  def originalLineNumber(extractedLineNumber: Int): Int = {
    if (extractedLineNumber <= 0) 1
    else extractedLineToOriginalLine.lift(extractedLineNumber - 1).getOrElse(extractedLineToOriginalLine.lastOption.getOrElse(1))
  }

  private val chunkMap = scala.collection.mutable.Map.empty[String, InterpreterChunk]

  import models.tables.CalculatedLink
  import models.tables.CalculatedSchemaOrg

  override def extract(s: String): String = {
    if (s == null || !s.contains("[[[") || !s.contains("]]]")) {
      // No interpreter blocks: extracted content == original content (identity mapping).
      // Map line N → N so that originalLineNumber(N) == N for all lines.
      val lineCount = if (s == null || s.isEmpty) 1 else s.count(_ == '\n') + 1
      extractedLineToOriginalLine = (1 to lineCount).toVector
      s
    } else {
      val open = "[[["
      val close = "]]]"
      val builder = new StringBuilder
      val lineMap = scala.collection.mutable.ArrayBuffer[Int]()
      var currentOriginalLine = 1

      def appendText(text: String): Unit = {
        if (text.nonEmpty) {
          if (lineMap.isEmpty) lineMap += currentOriginalLine
          text.foreach { c =>
            builder.append(c)
            if (c == '\n') {
              currentOriginalLine += 1
              lineMap += currentOriginalLine
            }
          }
        }
      }

      var cursor = 0
      var openIndex = s.indexOf(open, cursor)

      while (openIndex >= 0) {
        val closeIndex = s.indexOf(close, openIndex + open.length)
        if (closeIndex < 0) {
          appendText(s.substring(cursor))
          extractedLineToOriginalLine = if (lineMap.nonEmpty) lineMap.toVector else Vector(1)
          return builder.toString()
        }

        appendText(s.substring(cursor, openIndex))

        val uniqueKey = getUniqueKey
        val body = s.substring(openIndex + open.length, closeIndex)
        val bodyLineBreaks = body.count(_ == '\n')

        // appendText has just counted every line break before the block, so currentOriginalLine
        // is the line the block opens on, and the markers hold no line break, so it closes
        // bodyLineBreaks further down. Until 2026-11-01 each of the two was read by copying the
        // text from its start to the block and counting the line breaks in the copy: twice the
        // length of the page per block, which on a page of many blocks was the render's largest
        // single cost after the ones fixed on 2026-10-07.
        arrayBuffer += uniqueKey -> body
        chunkMap += uniqueKey -> InterpreterChunk(
          lineStart = currentOriginalLine,
          lineEnd = currentOriginalLine + bodyLineBreaks,
        )

        appendText(uniqueKey)
        currentOriginalLine += bodyLineBreaks

        cursor = closeIndex + close.length
        openIndex = s.indexOf(open, cursor)
      }

      appendText(s.substring(cursor))
      extractedLineToOriginalLine = if (lineMap.nonEmpty) lineMap.toVector else Vector(1)
      builder.toString()
    }
  }

  // A block with no #! line is text: [[[ ... ]]] around a usage line or a code sample shows it as
  // it is. Everything that reads a block reads it through this, so the page, the class on its
  // wrapper, its links and its schema.org all agree on what the block is. Until 2026-10-03 only the
  // drawing did: the links were read from a bare block as wiki markup, so the `[options...]` of a
  // usage line was stored as a link to a page called "options...", and the wrapper was classed Wiki.
  private def withInterpreter(body: String): String = ShebangUtil.addWhenNotExist(body, "text")

  /** The blocks `extract` took out, in page order, each with its #! line. */
  def blocks: Seq[String] = arrayBuffer.map { case (_, body) => withInterpreter(body) }.toSeq

  /**
   * The same blocks, each with the lines of the text it opens and closes on, counted from 1. For
   * code that changes one block of a page's text without drawing the page (PageRating).
   */
  def blocksWithLines: Seq[(String, Int, Int)] = arrayBuffer.toSeq.flatMap { case (key, body) =>
    chunkMap.get(key).map(chunk => (withInterpreter(body), chunk.lineStart, chunk.lineEnd))
  }

  override def convert(s: String)(implicit wikiContext: ContextWikiPage): String = Interpreters.toHtmlString(withInterpreter(s))

  override def inject(s: String)(implicit wikiContext: ContextWikiPage): String = {
    lazy val source = TextSource.current
    injectEach(s) { (key, value) =>
      val maybeInterpreter = Interpreters.getInterpreter(withInterpreter(value))

      chunkMap.get(key) match {
        case Some(chunk) =>
          val body = PageContent(withInterpreter(value))
          // What the block draws counts its lines from the first after its #! lines. The one a bare block
          // was given here is on no line of the page.
          val linesBefore = chunk.lineStart - 1 + body.linesBeforeContent - (if (body.raw == value) 0 else 1)
          val converted = Interpreters.toHtmlString(body)(wikiContext.standing(source.after(linesBefore)))
          val lineEndExclusive = chunk.lineEnd + 1
          val (editLink, editTitle) = source.lines(chunk.lineStart, lineEndExclusive).fold(("", "")) { lines => (
            s"""data-edit-link="${PartialEdit.editUrl(lines)}"""",
            s"""data-edit-title="${PartialEdit.editTitle("Edit", lines).escapeHtmlAttribute()}"""",
          )}
          s"""<div class="InterpreterRenderMetaWrapper ${maybeInterpreter.map(_.name).getOrElse("")}" style="position: relative;"
             |  $editLink
             |  data-line-start="${chunk.lineStart}"
             |  data-line-end="$lineEndExclusive"
             |  $editTitle>
             |  <div class="InterpreterRenderContent">$converted</div>
             |</div>""".stripMargin
        case None =>
          convert(value)
      }
    }
  }

  def extractLink()(implicit wikiContext: ContextWikiPage): Seq[CalculatedLink] = {
    arrayBuffer.map(_._2).flatMap(c => Interpreters.toSeqLink(withInterpreter(c))).toSeq
  }

  def extractSchemaOrg()(implicit wikiContext: ContextWikiPage): Seq[CalculatedSchemaOrg] = {
    arrayBuffer.map(_._2).flatMap(c => Interpreters.toSeqSchemaOrg(withInterpreter(c))).toSeq
  }
}
