package logics.wikis.interpreters

import logics.wikis.PartialEdit
import com.aha00a.commons.utils.VariableHolder
import logics.wikis.RenderLimit.LimitedPattern
import logics.wikis._
import logics.wikis.interpreters.ahaMark.AhaMarkLink
import models.ContextWikiPage
import models.PageContent

import scala.collection.mutable.ArrayBuffer
import scala.util.matching.Regex




object InterpreterWiki extends TraitInterpreterOfPageContent {

  /**
   * A heading line: the `=`s, an optional collapse marker, the title, and an optional closing run
   * of `=`s with an id or class after it.
   *
   * It is the object's, not the handler's, so that what counts as a heading is decided in one place
   * for the renderer, the partial edit, and `PageSection`, which cuts a section out of a page.
   */
  val regexHeading: Regex = """^(={1,6})(>)?\s+(.+?)(\s+\1(?:\s+([#.].+))?)?$""".limited

  // What a line is. Compiled once: until 2026-12-26 each text drawn compiled them, a table's cells too.
  private val regexHr: Regex = """^-{4,}$""".limited
  private val regexHr2: Regex = """^={4,}$""".limited
  private val regexList: Regex = """^(\s+)([*-]|(\d+|[a-zA-Z]+|[ivxIVX]+|[가나다라마바사아자차카타파하]+|[ㄱㄴㄷㄹㅁㅂㅅㅇㅈㅊㅋㅌㅍㅎ]+)\.)\s*(.+)""".limited
  // A line indented with tabs but carrying no bullet marker is read as a bullet, nested by the
  // number of leading tabs (one tab per level, matching how regexList counts leading whitespace).
  // Only tabs, never spaces: a space-indented line stays a paragraph, as it always has. Tried
  // after regexList, so a tab-then-marker line (`\t* x`) is still an ordinary list item.
  private val regexTabList: Regex = """^(\t+)(\S.*)$""".limited
  private val regexListUnordered: Regex = """[*-]""".limited
  private val regexListDecimal: Regex = """\d+\.""".limited
  private val regexListLowerAlpha: Regex = """[a-z]+\.""".limited
  private val regexListUpperAlpha: Regex = """[A-Z]+\.""".limited
  private val regexListLowerRoman: Regex = """[ivx]+\.""".limited
  private val regexListUpperRoman: Regex = """[IVX]+\.""".limited
  private val regexListUpperHangul: Regex = """[가나다라마바사아자차카타파하]+\.""".limited
  private val regexListUpperHangulConsonant: Regex = """[ㄱㄴㄷㄹㅁㅂㅅㅇㅈㅊㅋㅌㅍㅎ]+\.""".limited
  private val regexColumnsStart: Regex = """^\s*<Columns(?:\s+([^>]*))?>\s*$""".limited
  private val regexColumnsEnd: Regex = """^\s*</Columns>\s*$""".limited
  private val regexDivStart: Regex = """^\s*<div(?:\s+([^>]*))?>\s*$""".limited
  private val regexDivEnd: Regex = """^\s*</div>\s*$""".limited
  private val regexSpanStart: Regex = """^\s*<span(?:\s+([^>]*))?>\s*$""".limited
  private val regexSpanEnd: Regex = """^\s*</span>\s*$""".limited

  import models.tables.CalculatedLink
  import models.tables.CalculatedSchemaOrg


  object State extends Enumeration {
    type State = Value
    val Normal, Hr, Heading, List = Value
  }

  abstract class Handler[T](val pageContent: PageContent)(implicit wikiContext: ContextWikiPage) {
    val extractConvertInjectVariable = {
      val eciv = new ExtractConvertInjectVariable()
      // Variables come from the #!var directives and nowhere else. There is no [[[#!Variable]]]
      // block: no interpreter is registered under that name, and no page uses one.
      eciv.variables ++= pageContent.variables
      eciv
    }
    // Each of the steps below makes a copy of the text.
    RenderLimit.spend(5L * pageContent.content.length)
    val extractConvertInjectInterpreter = new ExtractConvertInjectInterpreter()
    val extractConvertInjectMacro = new ExtractConvertInjectMacro()
    val extractConvertInjectBackQuote = new ExtractConvertInjectBackQuote(wikiContext.saidBySpan)

    // Step 1: nothing. extract returns the content untouched -- the variables were already read
    // from the #!var directives above. The step is kept so the numbering below still reads.
    val variableExtractedContent: String = extractConvertInjectVariable.extract(pageContent.content)
    // Step 2: 백틱 블록 먼저 추출 → 백틱 안의 {{key}}를 UUID로 보호
    val backQuoteExtracted: String = extractConvertInjectBackQuote.extract(variableExtractedContent)
    // Step 3: {{key}} 치환 (백틱 내부는 이미 UUID라 안전; [[[...]]] 블록 내부도 치환됨)
    val variableAppliedContent: String = extractConvertInjectVariable.applyVariables(backQuoteExtracted)
    // Step 4: [[[interpreter]]] 블록 추출 (변수가 이미 치환된 상태로 추출)
    val chunkExtracted: String = extractConvertInjectInterpreter.extract(variableAppliedContent)
    // Step 5: [[macro]] 추출
    val chunkMacroExtracted: String = extractConvertInjectMacro.extract(chunkExtracted)

    /**
     * What was read off the text while keys stand in it, a heading's title or what a page is stored
     * with, as words: a code span is what it says, and a macro nothing, since what one says is not known
     * before it is drawn.
     *
     * A heading's anchor held their HTML until 2026-11-21 -- `#<code>JsonResults</code>` for
     * `=== `JsonResults``, and an id attribute cut short by a quote in a code span or by any macro. A
     * page's links and values were stored with the keys until 2026-12-26, others at every calculation.
     */
    protected def withoutKeys(s: String): String =
      ExtractConvertInject.replaceKeys(s)(key => wikiContext.saidBySpan.get(key).orElse(Option.when(extractConvertInjectMacro.contains(key))("")))

    def process(): T
  }

  abstract class HandlerContentIterateBase[T](override val pageContent: PageContent)(implicit wikiContext: ContextWikiPage) extends Handler[T](pageContent) {
    override def process(): T = {
      for((s, index) <- chunkMacroExtracted.split("""(\r\n|\n)""", -1).zipWithIndex) {
        val lineNumber = extractConvertInjectInterpreter.originalLineNumber(index + 1)
        s match {
          case "" => emptyLine()
          case regexHr() => hr(s)
          case regexHr2() => hr2(s)
          case regexHeading(heading, collapseMarker, title, _, idAndClass) => this.heading(heading, title, idAndClass, lineNumber, collapseMarker != null)
          case regexList(indentString, style, _, content) => list(indentString, style, content, lineNumber);
          case regexTabList(tabs, content) => list(tabs, "*", content, lineNumber)
          case _ => others(s, lineNumber)
        }
      }
      result()
    }

    def emptyLine(): Unit
    def hr(s: String): Unit
    def hr2(s: String): Unit
    def heading(heading: String, title: String, id: String, lineNumber: Int, isInitiallyCollapsed: Boolean): Unit
    def list(indentString: String, style: String, content: String, lineNumber: Int): Unit
    def others(s: String, lineNumber: Int): Unit
    def result(): T
  }

  class HandlerToHtmlString(
                             override val pageContent: PageContent,
                             suppressToc: Boolean = false,
                             sourceAt: Int => Option[InlinedSource] = InlinedSource.nowhere
                           )(implicit wikiContext:ContextWikiPage) extends HandlerContentIterateBase[String](pageContent) {
    val arrayBuffer: ArrayBuffer[String] = ArrayBuffer[String]()
    private def put(html: String): Unit = arrayBuffer += RenderLimit.made(html)
    val arrayBufferHeading: ArrayBuffer[String] = ArrayBuffer[String]()
    val headingNumber = new HeadingNumber()
    /** The level of the folded section (`==>`) being written, until a heading as high ends it. */
    private var foldedLevel: Option[Int] = None
    private val revision = PartialEdit.revision
    private val headingLineRangeByLineStart: Map[Int, Int] = InterpreterWiki.buildHeadingLineRangeByLineStart(variableExtractedContent)

    var oldIndent = 0
    private def previewLineStartAttr(lineNumber: Int): String =
      if (wikiContext.renderingMode == RenderingMode.Preview) s""" data-line-start="$lineNumber"""" else ""

    val variableHolderState: VariableHolder[State.Value] = new VariableHolder(State.Normal, (_:State.State, after:State.State) => {
      if(after != State.List) {
        while (0 < oldIndent) {
          put("</ul>")
          oldIndent -= 1
        }
      }
    })

    override def process(): String = {
      val lines = chunkMacroExtracted.split("""(\r\n|\n)""", -1).toVector
      var index = 0
      while (index < lines.length) {
        val s = lines(index)
        val lineNumber = extractConvertInjectInterpreter.originalLineNumber(index + 1)
        s match {
          case _ =>
            s match {
              case regexColumnsStart(attrsRaw) =>
                variableHolderState := State.Normal
                put(renderColumnsOpen(attrsRaw))
              case regexColumnsEnd() =>
                variableHolderState := State.Normal
                put("</div>")
              case regexDivStart(attrsRaw) =>
                variableHolderState := State.Normal
                put(s"<div${renderAllowedAttributes(attrsRaw)}>")
              case regexDivEnd() =>
                variableHolderState := State.Normal
                put("</div>")
              case regexSpanStart(attrsRaw) =>
                variableHolderState := State.Normal
                put(s"<span${renderAllowedAttributes(attrsRaw)}>")
              case regexSpanEnd() =>
                variableHolderState := State.Normal
                put("</span>")
              case "" => emptyLine()
              case regexHr() => hr(s)
              case regexHr2() => hr2(s)
              case regexHeading(heading, collapseMarker, title, _, idAndClass) => this.heading(heading, title, idAndClass, lineNumber, collapseMarker != null)
              case regexList(indentString, style, _, content) => list(indentString, style, content, lineNumber)
              case regexTabList(tabs, content) => list(tabs, "*", content, lineNumber)
              case _ => others(s, lineNumber)
            }
            index += 1
        }
      }
      result()
    }


    override def emptyLine(): Unit = {
      variableHolderState := State.Normal
    }

    override def hr(s: String): Unit = {
      variableHolderState := State.Hr
      put(s"""<hr class="hr${s.length}"/>""")
    }

    override def hr2(s: String): Unit = {
      variableHolderState := State.Hr
      put(s"""<hr class="hr${s.length} pageBreakAfterAlways"/>""")
    }

    /**
     * Where a section's edit control should point: which page, at which lines of it.
     *
     * The page being rendered, normally. In a document assembled out of others — a month page
     * built by `InlineDays` — the page the section was spliced in from. A section whose end
     * falls outside what was spliced in, or inside the next page, stops at the end of its own
     * page rather than running on into a page it does not belong to.
     */
    private def editTarget(lineStart: Int, lineEndExclusive: Int): (String, Long, Int, Int) =
      sourceAt(lineStart) match {
        case None => (wikiContext.name, revision, lineStart, lineEndExclusive)
        case Some(source) =>
          val end = sourceAt(lineEndExclusive) match {
            case Some(atEnd) if atEnd.page == source.page => atEnd.line
            case _ => source.lineCount + 1
          }
          (source.page, source.revision, source.line, end)
      }

    override def heading(heading: String, title: String, id: String, lineNumber: Int, isInitiallyCollapsed: Boolean): Unit = {
      variableHolderState := State.Heading
      val headingLength = heading.length
      val listStyle = ",1.,A.,I.,a.,i.".split(",")
      val titleForToc = linksAsText(title)
      val headingAttributes = Option(id).map(_.trim).filter(_.nonEmpty).map { raw =>
        """([#.])([^#.\s]+)""".limited.findAllMatchIn(raw).toSeq
      }.getOrElse(Seq.empty)
      val headingId = headingAttributes.collectFirst { case m if m.group(1) == "#" => m.group(2) }
      val rawHeadingClasses = headingAttributes.collect { case m if m.group(1) == "." => m.group(2) }
      val headingClasses = rawHeadingClasses.map("Heading" + _)
      val idNotEmpty = headingId.getOrElse(withoutKeys(titleForToc).trim.replaceAll("""\s+""", "-"))
      val isGeneratedHeading = rawHeadingClasses.contains("generated")
      // A folded section says so in its class, and so does each section under it: the stylesheet draws
      // them folded until AhaWiki.Fold.js is there to fold them itself (wiki.less). `=>` folds nothing:
      // a level-one heading gets no fold.
      val isFolded = isInitiallyCollapsed && headingLength > 1
      val isUnderFolded = foldedLevel.exists(_ < headingLength)
      if (!isUnderFolded) foldedLevel = Option.when(isFolded)(headingLength)
      val wrapperClass = Seq(
        "HeadingWrapper" + idNotEmpty,
        if (isFolded) "sectionCollapsed" else "",
        if (isUnderFolded) "sectionUnderCollapsed" else "",
        if (isGeneratedHeading) "generatedSection" else "",
      ).filter(_.nonEmpty).mkString(" ")
      val normalizedHeadingClasses = if (isGeneratedHeading) headingClasses :+ "generated" else headingClasses
      val headingClassAttribute = normalizedHeadingClasses.distinct.mkString(" ")
      val lineEndExclusive = headingLineRangeByLineStart.getOrElse(lineNumber, lineNumber) + 1
      val (editPage, editRevision, editLineStart, editLineEnd) = editTarget(lineNumber, lineEndExclusive)
      val editUrl = PartialEdit.editUrl(editPage, editRevision, editLineStart, editLineEnd)
      val editTitle =
        if (editPage == wikiContext.name) s"Edit section (r$editRevision, L$editLineStart-L${editLineEnd - 1})"
        else s"Edit $editPage (r$editRevision, L$editLineStart-L${editLineEnd - 1})"
      val editDataAttrs = if (isGeneratedHeading) {
        ""
      } else {
        s""" data-edit-link="${escapeHtmlAttr(editUrl)}" data-line-start="$lineNumber" data-line-end="$lineEndExclusive" data-edit-title="${escapeHtmlAttr(editTitle)}""""
      }

      // The id comes from the heading title, and the title of a not-found page is the page name,
      // which is whatever the URL held. Emit it into the id, class and href as an escaped
      // attribute value; before 2026-09-15 it went in raw, so a name like `</script><b>x</b>`
      // broke out of the class attribute of a page that does not exist -- a reflected XSS.
      val idNotEmptyAttr = escapeHtmlAttr(idNotEmpty)
      arrayBufferHeading += s"${" " * (headingLength - 1)}${listStyle(headingLength - 1)} [#$idNotEmpty $titleForToc]"
      put(s"""</div><div class="${escapeHtmlAttr(wrapperClass)}"><div class="InterpreterRenderMetaWrapper" style="position: relative;"$editDataAttrs><div class="InterpreterRenderContent"><h$headingLength id="$idNotEmptyAttr" class="${escapeHtmlAttr(headingClassAttribute)}"><a href="#$idNotEmptyAttr" aria-label="Link to this heading" class="headingNumber">${headingNumber.incrGet(headingLength - 1)}</a> ${inlineToHtmlString(title)}</h$headingLength></div></div>""")
    }

    override def list(indentString: String, style: String, content: String, lineNumber: Int): Unit = {
      variableHolderState := State.List
      val indent = indentString.length


      if(oldIndent < indent) {
        val listType = style match {
          case regexListUnordered() => "disc"
          case regexListDecimal() => "decimal"
          case regexListLowerRoman() => "lower-roman"
          case regexListUpperRoman() => "upper-roman"
          case regexListLowerAlpha() => "lower-alpha"
          case regexListUpperAlpha() => "upper-alpha"
          case regexListUpperHangul() => "hangul"
          case regexListUpperHangulConsonant() => "hangul-consonant"
          case _ => "disc"
        }
        for(_ <- 0 until indent - oldIndent) {
          put("<ul style=\"list-style-type: " + listType + ";\">")
        }
      }
      if(oldIndent > indent) {
        for(_ <- 0 until oldIndent - indent) {
          put(s"</ul>")
        }
      }

      if(indent == 0) {
        put(inlineToHtmlString(content))
      } else {
        put(s"<li${previewLineStartAttr(lineNumber)}>" + inlineToHtmlString(content) + "</li>")
      }

      oldIndent = indent
    }

    override def others(s: String, lineNumber: Int): Unit = {
      variableHolderState := State.Normal

      if (extractConvertInjectInterpreter.contains(s) || extractConvertInjectBackQuote.contains(s)) {
        put(inlineToHtmlString(s))
      } else if (extractConvertInjectMacro.contains(s)) {
        if (extractConvertInjectMacro.isBlockToken(s)) {
          put(inlineToHtmlString(s))
        } else {
          put(s"<p${previewLineStartAttr(lineNumber)}>${inlineToHtmlString(s)}</p>")
        }
      } else {
        put(s"<p${previewLineStartAttr(lineNumber)}>${inlineToHtmlString(s)}</p>")
      }
    }

    override def result(): String = {
      variableHolderState := State.Normal
      val suppressTocFinal = suppressToc || extractConvertInjectVariable.variables.get("toc").exists(_.toLowerCase == "false")
      // The list is markup made of the headings' words, read once more, and two links' words may make
      // a macro between them. The page is drawn without the list when it is saved with few headings,
      // and the engine's own (See Also) bring one later, so HTML that comes of it is text.
      if (!suppressTocFinal && arrayBufferHeading.length > 6)
        arrayBuffer.insert(0,
          """<div class="toc" data-default-collapsed-mobile="true"><button type="button" class="tocToggle" aria-label="Toggle table of contents" aria-expanded="true"><i class="fas fa-chevron-down fa-fw"></i></button><div class="tocBody">""" +
            InterpreterWiki.toHtmlString(arrayBufferHeading.mkString("\n"))(wikiContext.withRawHtml(RawHtml.AsText)) +
            """</div></div>""")

      val str = arrayBuffer.mkString("<div>", "\n", "</div>")
      val injected = extractConvertInjectBackQuote.inject(
        extractConvertInjectInterpreter.inject(
          extractConvertInjectMacro.inject(str)
        )
      )

      extractConvertInjectVariable.variables.get("class")
        .map(_.replaceAll("[^a-zA-Z0-9 _-]", ""))
        .filter(_.nonEmpty)
        .fold(injected)(cls => s"""<div class="$cls">$injected</div>""")
    }

    private def renderColumnsOpen(attrsRaw: String): String = {
      val raw = Option(attrsRaw).getOrElse("")
      val count = extractIntAttr(raw, "count").filter(_ > 0).getOrElse(3)
      val gap = extractIntAttr(raw, "gap").filter(_ >= 0).getOrElse(16)
      val minWidth = extractIntAttr(raw, "minWidth").filter(_ > 0).getOrElse(220)
      s"""<div class="WikiColumns" style="column-count: $count; column-gap: ${gap}px; --column-min-width: ${minWidth}px;">"""
    }

    private def renderAllowedAttributes(attrsRaw: String): String = {
      val raw = Option(attrsRaw).getOrElse("")
      val allowedKeys = Set("id", "class", "style")
      val attrPattern = """([a-zA-Z_:][-a-zA-Z0-9_:.]*)\s*=\s*(?:"([^"]*)"|'([^']*)'|([^\s"'>]+))""".limited
      val sanitized = attrPattern.findAllMatchIn(raw).flatMap { m =>
        val key = Option(m.group(1)).map(_.toLowerCase).getOrElse("")
        if (!allowedKeys.contains(key)) None
        else {
          val value = Option(m.group(2)).orElse(Option(m.group(3))).orElse(Option(m.group(4))).getOrElse("")
          Some(s"""$key="${escapeHtmlAttr(value)}"""")
        }
      }.toSeq.mkString(" ")
      if (sanitized.nonEmpty) s" $sanitized" else ""
    }

    private def extractIntAttr(rawAttrs: String, key: String): Option[Int] = {
      (s"""\\b$key\\s*=\\s*"([0-9]+)"""".limited.findFirstMatchIn(rawAttrs).map(_.group(1))
        .orElse(s"""\\b$key\\s*=\\s*'([0-9]+)'""".limited.findFirstMatchIn(rawAttrs).map(_.group(1)))
        .orElse(s"""\\b$key\\s*=\\s*([0-9]+)""".limited.findFirstMatchIn(rawAttrs).map(_.group(1))))
        .flatMap(v => scala.util.Try(v.toInt).toOption)
    }

    private def escapeHtmlAttr(v: String): String =
      v
        .replace("&", "&amp;")
        .replace("\"", "&quot;")
        .replace("<", "&lt;")
        .replace(">", "&gt;")
  }

  /** The last line of each heading's section, by the line the heading is on, both counted from 1. */
  private def buildHeadingLineRangeByLineStart(content: String): Map[Int, Int] = {
    val lines = content.split("""\r\n|\n""", -1)
    val lineEnds = Map.newBuilder[Int, Int]
    // The headings whose sections go on, the innermost first: where each began, and its level.
    var open = List.empty[(Int, Int)]
    for ((line, index) <- lines.iterator.zipWithIndex) line match {
      case regexHeading(heading, _, _, _, _) =>
        val (ended, goingOn) = open.span(_._2 >= heading.length)
        ended.foreach { case (lineStart, _) => lineEnds += lineStart -> index }
        open = (index + 1, heading.length) :: goingOn
      case _ =>
    }
    open.foreach { case (lineStart, _) => lineEnds += lineStart -> lines.length }
    lineEnds.result()
  }


  class HandlerToSeqLink(override val pageContent: PageContent)(implicit wikiContext:ContextWikiPage) extends Handler[Seq[CalculatedLink]](pageContent) {
    override def process(): Seq[CalculatedLink] = {
      val seqLinkInterpreter: Seq[CalculatedLink] = extractConvertInjectInterpreter.extractLink().toList
      val seqLinkMacro: Seq[CalculatedLink] = extractConvertInjectMacro.toSeqLink().toList
      val seqLinkWikiText: Seq[CalculatedLink] = InterpreterWiki.extractLinkMarkup(chunkMacroExtracted).map(_.toLink(wikiContext.name)).filterNot(_.dst.startsWith("[")).toList
      (seqLinkInterpreter ++ seqLinkMacro ++ seqLinkWikiText)
        .map(link => link.copy(dst = withoutKeys(link.dst), alias = withoutKeys(link.alias)))
        .filter(_.dst.nonEmpty)
    }
  }

  class HandlerToSeqSchemaOrg(override val pageContent: PageContent)(implicit wikiContext:ContextWikiPage) extends Handler[Seq[CalculatedSchemaOrg]](pageContent) {
    override def process(): Seq[CalculatedSchemaOrg] = {
      extractConvertInjectInterpreter.extractSchemaOrg().map(schemaOrg => schemaOrg.copy(value = withoutKeys(schemaOrg.value)))
    }
  }


  // The alternatives are tried in order, and the order is the whole grammar. A space inside the
  // brackets is part of the page name: [Forrest Gump] is the page "Forrest Gump". Only a target
  // that is not a page title keeps the older [target label] reading, where the first space starts
  // the label: a URL, an anchor (#x, Page#x), a query (?x), or a prefixed target (schema:, wiki:,
  // User:, https:). For a page, | says where the label starts, and quotes still work.
  //
  // Until 2026-09-14 the first space started the label for every target, so [Forrest Gump] went to
  // Forrest and showed Gump. Links written in that sense were rewritten to [first|rest] in the
  // database the same day, before this shipped; scripts/README.md has the migration.
  //
  // A bare address runs to the next space, except that it leaves a '' ''' or ~~ at its end where it
  // is: ~~http://x/~~ is a struck address, not an address that ends in ~~. Until 2026-12-05 it took
  // them, and the address stored for that line was `http://x/~~`. A __ at the end stays in the
  // address, because addresses do end in one: .../datamodel.html#object.__init__.
  //
  // A scheme is looked for from the first letter of a word and not from the ones after it: they are
  // followed by the same `://`, or by none. Until 2026-12-26 it was, from each to the end of the word, so
  // a page name of 8,000 letters, which is an address anyone may ask for, kept the server for two
  // seconds. (Up to nine of `-+._` and digits between two letters: a look-behind has to have an end.)
  //
  // scripts/lib/ahamark.mjs holds this pattern again for the scripts; change the two together.
  val regexLink: Regex =
    """(?x)
          ((?<!\\)\\)?                                  # 1: Optional escape
          (?:
            ([a-zA-Z] (?<! [a-zA-Z] [-0-9+._]{0,9} [a-zA-Z])                    # 2: URL with scheme (http://...), the scheme from a word's first letter
              [-a-zA-Z0-9+._]++ :// \S+? (?= (?:'''?|~~)? (?:\s|$) )) |
            \[" ([^]"]+) "]                       |     # 3: ["Page"]
            \[ (?![?"]) ((?:(?!://)[^]|])+) \| ([^]]+) ] | # 4+5: [Page Name|Alias]
            \[ ([^]\s]+) ]                        |     # 6: [FrontPage]
            \[" ([^]"]+) " \s+ ([^]]+) ]          |     # 7+8: ["Page" Alias]
            \[ ((?:[a-zA-Z][-a-zA-Z0-9+._]*:|[\#?]|[^]\s\#]*\#)[^]\s]*) \s+ ([^]]+) ] |                  # 9+10: [https://x label], [#a label], [?q label], [schema:X label], [Page#a label]
            \[ ([^]\s](?:[^]]*[^]\s])?) ]               # 11: [Page Name], the whole text
          )
    """.limited

  // 4+5 deliberately refuses three shapes, and every one of them is a thing that owns `|` in its
  // own syntax rather than as a separator. A leading `"` means the quoted forms below should have
  // it. A leading `?` is a query link, and `[?Tag=술&Address=서교|합정 술집]` is real on this wiki.
  // A target containing `://` is a URL, where `|` is a legal character. Checked against every page
  // before the rule was added: of the fifteen brackets holding a `|`, thirteen are URLs, two are
  // query links, and none changes meaning.

  /** (uri group, alias group) per alternative, in the order the pattern tries them. */
  private val linkAlternatives: Seq[(Int, Option[Int])] =
    Seq(2 -> None, 3 -> None, 4 -> Some(5), 6 -> None, 7 -> Some(8), 9 -> Some(10), 11 -> None)

  /** The uri and alias a match names. None only if the pattern gains an alternative and not a pair. */
  def uriAndAlias(m: Regex.Match): Option[(String, String)] =
    linkAlternatives.collectFirst {
      case (uriGroup, aliasGroup) if m.group(uriGroup) != null =>
        (m.group(uriGroup), aliasGroup.map(m.group).getOrElse(""))
    }

  /**
   * `s` with each link replaced by the words a reader sees for it: its alias, or the page it names
   * when it has none. A heading's anchor and its table-of-contents entry are made of these. Until
   * 2026-09-14 that was a second copy of the grammar, six replaceAll calls that knew only the
   * space form, so a heading holding [KR|대한민국] got the anchor "KR|대한민국" and a table of
   * contents entry that read "대한민국 KR|대한민국". An escaped link stays as written, as it did then.
   */
  def linksAsText(s: String)(implicit wikiContext: ContextWikiPage): String =
    regexLink.replaceAllIn(s, m => Regex.quoteReplacement(
      if (m.group(1) != null) m.matched
      else uriAndAlias(m).map { case (uri, alias) => AhaMarkLink(uri, alias).aliasWithDefault }.getOrElse(m.matched)
    ))

  private val regexEmptyCheckbox: Regex = """\[ \]""".limited
  private val emptyCheckbox: String = Regex.quoteReplacement("""<input type="checkbox" disabled>""")

  /**
   * `line` with a key where each link was, the link's HTML held in `links` under that key. An
   * escaped link is given back as it was written, without the backslash, and is text like the
   * rest of the line.
   */
  private def holdLinks(line: String, links: HtmlPlaceholders)(implicit wikiContext: ContextWikiPage): String = {
    val set: Set[String] = wikiContext.setPageNameByPermission

    regexLink.replaceAllIn(line, m => Regex.quoteReplacement(
      if (m.group(1) != null) {
        // Escaped: give back what was written, without the backslash. Rebuilding it from the
        // groups meant every new alternative needed a branch here too, and one that was forgotten
        // would have printed "wrong : ..." into the page.
        m.matched.substring(1)
      } else {
        uriAndAlias(m) match {
          // A bare URL is passed no page set, so it is never marked as a missing page.
          case Some((uri, _)) if m.group(2) != null => links.hold(AhaMarkLink(uri).toHtmlString())
          case Some((uri, alias))                   => links.hold(AhaMarkLink(uri, alias).toHtmlString(set))
          case None                                 => "wrong : " + m.matched
        }
      }
    ))
  }

  // What a link found is charged: it becomes a row to store.
  private val CostOfLink = 200

  def extractLinkMarkup(content:String)(implicit wikiContext:ContextWikiPage):Iterator[AhaMarkLink] = {
    // Line by line, as the renderer draws links (inlineToHtmlString gets one line), so a link never
    // spans lines. Over the whole text, an unclosed [ -- the half-open interval [0, size) in a
    // programming note -- ran to the next ] lines further on, and that stretch of text was stored as
    // a link to a page of that name; with a newline in it, it also broke the page map's script.
    content.linesIterator.flatMap(regexLink.findAllMatchIn)
      .filter(_.group(1) == null)   // an escaped link is text, not a link
      .flatMap(uriAndAlias)
      .map { case (uri, alias) =>
        RenderLimit.spend(CostOfLink)
        AhaMarkLink(uri, alias)
      }
      // An anchor (#x) and a query (?x) both point back at the page they are on, so neither is a
      // link to another page. The query was kept until 2026-10-03: it was stored as a link to a
      // page named "?q=10", and the adjacent-pages graph asked /api/links for it and got a 404.
      // Either one written after `wiki:` was kept until 2026-12-19, when this read the link as
      // written; it now asks what the link is drawn as.
      .filterNot(_.staysOnPage)
  }

  // Compiled once. They were compiled for every line drawn.
  private val inlineReplacements: List[(Regex, String)] = List(
    ("""<""".limited, "&lt;"),
    ("""'''(.+?)'''""".limited, "<b>$1</b>"),
    ("""''(.+?)''""".limited, "<i>$1</i>"),
    ("""__(.+?)__""".limited, "<u>$1</u>"),
    ("""~~(.+?)~~""".limited, "<s>$1</s>"),
  )

  /** `s` with every `<` as text and its bold, italic, underline and strike drawn. */
  private def formatInline(s: String): String =
    inlineReplacements.foldLeft(s) { case (drawn, (regex, replacement)) => regex.replaceAllIn(drawn, replacement) }

  /**
   * One line of a page's text as HTML: its links, its bold, italic, underline and strike, and its
   * empty checkboxes; every `<` in it as text.
   *
   * The links are read first, from the line as it was written, and stand aside as keys
   * (HtmlPlaceholders) while the rest is escaped and formatted. A link is then the link that was
   * written -- the one extractLinkMarkup stores, which has always read the line as written -- and
   * what AhaMarkLink makes of it is not touched again.
   *
   * Until 2026-12-05 the links were read last, from what the other steps had made of the line. A
   * `<` in a link's words reached AhaMarkLink as `&lt;` and was escaped again, so [Page|a<b] showed
   * `a&lt;b`, and a page whose name holds a `<` could not be linked. A `__` in an address became
   * `<u>`: http://x/__init__ went to `http://x/<u>init</u>`. And the contents list, whose entries
   * are links written as markup ([#id title]), lost its way to any heading with one of these in
   * its title. A link's words were never markup -- '''bold''' in them showed as the tag it had been
   * turned into -- and still are not: they show as written.
   */
  def inlineToHtmlString(line: String)(implicit wikiContext:ContextWikiPage): String = {
    // Every alternative of regexLink, and the checkbox, needs a `[` or a `://`. Most lines have
    // neither, and trying the pattern at every position of such a line still costs.
    if (line.indexOf('[') < 0 && !line.contains("://")) {
      formatInline(line)
    } else {
      val links = new HtmlPlaceholders
      val formatted = formatInline(holdLinks(line, links))
      links.restore(regexEmptyCheckbox.replaceAllIn(formatted, emptyCheckbox))
    }
  }


  override def toHtmlString(pageContent: PageContent)(implicit wikiContext: ContextWikiPage): String =
    Interpreters.limited(new HandlerToHtmlString(pageContent).process())(Interpreters.notDrawn)

  /**
   * Renders a document assembled out of other pages, knowing where each line came from.
   *
   * Only the edit controls change. `sourceAt` answers, for a line of `content`, which page that
   * line was taken from and where it sits in it; a line it has no answer for is treated as
   * belonging to the page being rendered, exactly as [[toHtmlString]] treats every line.
   *
   * Separate from [[toHtmlString]] rather than an extra parameter on it, because that name is
   * passed around as a function value and an overload would make those call sites ambiguous.
   */
  def toHtmlStringInlined(content: String, sourceAt: Int => Option[InlinedSource])(implicit wikiContext: ContextWikiPage): String = {
    val pageContent: PageContent = PageContent(content)
    Interpreters.limited(new HandlerToHtmlString(pageContent, sourceAt = sourceAt).process())(Interpreters.notDrawn)
  }

  override def toSeqLink(pageContent: PageContent)(implicit wikiContext: ContextWikiPage): Seq[CalculatedLink] = {
    pageContent.redirect match {
      // Stored as any other link is, by the page's name: `#!redirect Page#section` goes to Page.
      case Some(v) => Seq(AhaMarkLink(v, CalculatedLink.RedirectAlias).toLink(wikiContext.name))
      case None => Interpreters.limited(new HandlerToSeqLink(pageContent).process())(_ => Seq())
    }
  }

  /**
   * The page's `[[[...]]]` blocks as the renderer finds them -- after the backquotes and the
   * variables, so a block quoted in backquotes is not one -- each with its #! line, and with what a
   * code span in it says where the span was.
   */
  def blocks(pageContent: PageContent)(implicit wikiContext: ContextWikiPage): Seq[String] =
    Interpreters.limited(new Handler[Seq[String]](pageContent) {
      override def process(): Seq[String] = extractConvertInjectInterpreter.blocks.map(withoutKeys)
    }.process())(_ => Seq())

  override def toSeqSchemaOrg(pageContent: PageContent)(implicit wikiContext: ContextWikiPage): Seq[CalculatedSchemaOrg] = {
    pageContent.redirect match {
      case Some(_) => Seq()
      case None => Interpreters.limited(new HandlerToSeqSchemaOrg(pageContent).process())(_ => Seq())
    }
  }
}
