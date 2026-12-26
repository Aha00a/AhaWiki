package logics.wikis

import com.aha00a.commons.Implicits._
import logics.HtmlJson
import logics.wikis.RenderLimit.LimitedPattern
import logics.wikis.interpreters.InterpreterMarkdown
import logics.wikis.macros.{MacroCopyable, MacroSecret}
import models.ContextWikiPage

import scala.collection.mutable
import scala.collection.mutable.ArrayBuffer
import scala.util.matching.Regex

/** `said`: what each span says, for where its HTML has no place. A Secret says what stands for it. */
class ExtractConvertInjectBackQuote(said: mutable.Map[String, String] = mutable.HashMap()) extends ExtractConvertInject {
  import ExtractConvertInjectBackQuote._

  // Backticks are pulled before [[[blocks]]] are, so a backtick can shield a [[[ or {{var}} written
  // inside it. But a block whose body is not wiki text must keep the backtick it was written with.
  // Two kinds:
  //
  //   - What the block SHOWS verbatim -- #!Text, #!Vim, the Raw side of #!WikiSyntaxPreview, and a
  //     bare [[[...]]] which defaults to Text. A code span there is not what the page said, and a
  //     Vim block's cache key (md5 of its body) shifted every render because the body held a fresh
  //     placeholder.
  //   - What the block HANDS ON as source -- #!Kanban, #!Gantt, #!Mermaid, #!Math, #!Html, #!Map,
  //     #!Graph. The body goes to a client-side consumer or straight into the page, so <code> lands
  //     inside a Mermaid diagram, a MathJax expression, the author's own HTML or a map's data. Worst
  //     is Kanban: the board reads its source with textContent, which drops the tags, so the next
  //     board save wrote the page back with the backticks silently gone. Its card text is rendered
  //     as AhaMark by the client anyway, which is where a backtick there becomes a code span -- as
  //     the author meant.
  //
  // Wiki-like blocks (#!Quote, #!Table, #!Fold, #!Paper, #!Wiki, ...) re-render their body as wiki
  // and turn the backtick into a code span either way, so they are left exactly as before: pulling
  // the backtick here rather than in the nested render keeps their <p> wrapping and line breaks
  // unchanged. #!Markdown is left alone too, except for its code blocks (literalParts).
  //
  // So the text is read once, left to right: a literal block's [[[...]]] is set aside untouched,
  // everything else (plain text and non-literal blocks) keeps having its backticks pulled. Backtick
  // spans are stepped over while scanning so a [[[ inside a backtick opens no block. The blocks
  // themselves are still pulled afterwards by ExtractConvertInjectInterpreter.
  override def extract(s: String): String =
    partitionLiteralBlocks(s).map {
      case (true, block) => block
      case (false, text) => extractBackQuotes(text)
    }.mkString

  /**
   * Only what the renderer reads as markup: literal blocks left out, code spans replaced by
   * placeholders. A [[Macro]] found in what is left is one the page runs; one written in a code
   * span or a #!Vim block is one the page only shows. For code that reads a page's markup without
   * rendering it -- PageLogic's representative image -- and must tell the two apart the same way.
   */
  def markupOnly(s: String): String =
    partitionLiteralBlocks(s).collect {
      case (false, text) => extractBackQuotes(text)
    }.mkString

  private def extractBackQuotes(s: String): String = {
    val s1 = regexDoubleBackquote.replaceAllIn(s, _ match {
      case regexDoubleBackquote(secret, _) if secret != null =>
        hold(MacroSecret.doToHtmlString(secret), MacroSecret.placeholder)
      case regexDoubleBackquote(_, body) =>
        hold(MacroCopyable.doToHtmlString(body), body)
      case _ => "error"
    })
    regexSingleBackquote.replaceAllIn(s1, _ match {
      case regexSingleBackquote(body) =>
        // Its quotes escaped too, unlike other text's. The key may have ended up inside an attribute
        // -- a link's address, a heading's id, a #!Schema value's class -- and until 2026-12-26 the span's
        // HTML was put back wherever the key was, with its quotes as they were written. One ended the
        // attribute, so [a`" onmouseover="..."`] ran a script when the pointer passed over the link: anyone
        // with an account could write one on an open wiki, past RawHtml, which sees the three constructs
        // that are for HTML. `inject` puts no HTML into a tag now, as far as it can tell what is one.
        hold(s"<code>${body.escapeXml()}</code>", body)
      case _ => "error"
    })
  }

  private def hold(html: String, text: String): String = {
    val key = getUniqueKey
    arrayBuffer += key -> RenderLimit.made(html)
    said(key) = RenderLimit.made(text)
    key
  }

  override def convert(s: String)(implicit wikiContext: ContextWikiPage): String = s

  /**
   * Each key replaced by its span's HTML where that is text of the page, and where it is not by what
   * the span says:
   *
   *   - In a tag, a picture's address or its alternative text. (A link's address holds no key by now:
   *     AhaMarkLink.)
   *   - In a script, written as the string around it holds it: the JSON-LD of a #!Schema, the name of
   *     a #!Map's sheet. Until the same day the HTML's quotes ended the string there, and one whose text
   *     held `</script>` ended the script, with whatever came after it read as markup.
   */
  override def inject(s: String)(implicit wikiContext: ContextWikiPage): String =
    if (arrayBuffer.isEmpty) s
    else {
      val sb = new StringBuilder
      var end = 0
      for (script <- regexScript.findAllMatchIn(s)) {
        sb.append(injectInMarkup(s.substring(end, script.start)))
        sb.append(ExtractConvertInject.replaceKeys(script.matched)(said.get(_).map(HtmlJson.inString)))
        end = script.end
      }
      val rest = injectInMarkup(s.substring(end))
      if (end == 0) rest else sb.append(rest).toString
    }

  private def injectInMarkup(s: String): String = {
    val tags = new Tags(s)
    ExtractConvertInject.replaceKeysAt(s)((key, at) => if (tags.hold(at)) said.get(key).map(_.escapeXml()) else extracted(key))
  }
}

object ExtractConvertInjectBackQuote {
  // The reading of literal blocks below is the companion's, not the extractor's, so that
  // redactShortSecrets reads a page the way the extractor renders it: one partition for both.
  private val regexSpan = """``.+?``|`.+?`""".limited
  private val literalInterpreters = Set(
    "text", "vim", "wikisyntaxpreview", // shown verbatim
    "kanban", "gantt", "mermaid", "math", "html", "map", "graph", // handed on as source
  )

  // A script element, to its end or the text's: possessive, so that a long one takes no stack.
  private val regexScript = """(?i)<script\b(?:[^<]|<(?!/script))*+""".limited

  /**
   * Which places of some HTML stand in a tag, asked from its start on. It is read as a browser reads
   * it: a tag begins with a `<` and a letter of a to z or a `/`, and ends at the next `>` that is not
   * in the quotes of a value.
   */
  private final class Tags(html: String) {
    private var at = 0
    private var inTag = false
    // The one that ends the value being read, or none.
    private var quote = ' '
    private var afterEquals = false

    private def beginsTag(c: Char): Boolean = c == '/' || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')

    def hold(place: Int): Boolean = {
      while (at < place) {
        val c = html.charAt(at)
        if (!inTag) inTag = c == '<' && at + 1 < html.length && beginsTag(html.charAt(at + 1))
        else if (quote != ' ') { if (c == quote) quote = ' ' }
        else if (c == '>') inTag = false
        else if (afterEquals && (c == '"' || c == '\'')) quote = c
        if (!c.isWhitespace) afterEquals = c == '='
        at += 1
      }
      inTag
    }
  }

  // The interpreter a [[[block]]] body reads as, matching how Interpreters/ShebangUtil resolve it:
  // a body with no shebang is Text, a body that has only directives (#!read etc.) is Wiki, otherwise
  // the first shebang word.
  private def interpreterOf(body: String): String =
    if (!body.trim.startsWith("#!")) "text"
    else {
      val normalized = if (body.startsWith("\n#!")) body.substring(1) else body
      normalized.linesIterator
        .takeWhile(_.startsWith("#!"))
        .map(_.substring(2))
        .filterNot(_.startsWith("read"))
        .filterNot(_.startsWith("write"))
        .filterNot(_.startsWith("redirect"))
        .filterNot(d => d == "var" || d.startsWith("var ") || d.startsWith("var\t"))
        .flatMap(_.split("""\s+"""))
        .find(_.nonEmpty)
        .map(_.toLowerCase)
        .getOrElse("wiki")
    }

  /**
   * What of a [[[block]]] keeps its backticks: all of it for the ones named above, and of a #!Markdown
   * its code blocks, whose fences are backticks themselves -- until 2026-12-26 the first two of a fence
   * were taken for a span, and the block fell apart. The rest of a #!Markdown is pulled as a page's text
   * is: a code span comes out as Markdown would make it, and a page may have a Copyable or a short
   * Secret there, which Markdown would show.
   */
  private def literalParts(block: String): Seq[(Int, Int)] = {
    val body = block.substring(3, block.length - 3)
    interpreterOf(body) match {
      case "markdown" =>
        val start = 3 + directivesEnd(body)
        InterpreterMarkdown.codeBlocks(block.substring(start, block.length - 3)).map { case (from, until) => (start + from, start + until) }
      case name if literalInterpreters.contains(name) => Seq((0, block.length))
      case _ => Seq.empty
    }
  }

  // Split s into (isLiteral, text) runs. What a block keeps literal (literalParts) is its own run,
  // verbatim, so its backticks are untouched. Everything else -- plain text and the rest of the
  // blocks -- accumulates into runs where extractBackQuotes pulls backticks exactly as when the
  // whole document was scanned at once. A backtick span is single-line (the extract regexes
  // forbid a newline) and is stepped over so a [[[ inside it opens no block; a [[[ pairs with the
  // first following ]]], as ExtractConvertInjectInterpreter does.
  private def partitionLiteralBlocks(s: String): Seq[(Boolean, String)] = {
    val out = ArrayBuffer[(Boolean, String)]()
    val span = regexSpan.matcher(s)
    val lastClose = s.lastIndexOf("]]]")
    val n = s.length
    var runStart = 0
    var i = 0
    while (i < n) {
      if (s.charAt(i) == '`') {
        span.region(i, n)
        i = if (span.lookingAt()) span.end else i + 1
      } else if (i + 3 <= lastClose && s.startsWith("[[[", i)) {
        val end = s.indexOf("]]]", i + 3) + 3
        for ((from, until) <- literalParts(s.substring(i, end))) {
          out += ((false, s.substring(runStart, i + from)))
          out += ((true, s.substring(i + from, i + until)))
          runStart = i + until
        }
        i = end
      } else i += 1
    }
    out += ((false, s.substring(runStart)))
    out.toSeq
  }

  // Compiled once; they were compiled on every call, which is once per stretch of text between blocks.
  //
  // A double backtick is Copyable, and `s` right before it makes it Secret (MacroSecret) -- the way
  // a tag goes before a template literal in JavaScript. Both are matched by one pattern, left to
  // right, so a span is paired before anything inside it is looked at: in ``hosts``, the `s``` at
  // the end is the span's closing backticks, not a Secret opening. The `s` counts only when what
  // precedes it is not an ASCII letter, digit or underscore, so `items``x``` stays Copyable; a
  // Hangul syllable does not count as one, so `비번s``x``` is a Secret.
  private val regexDoubleBackquote = """(?<![A-Za-z0-9_])s``(.+?)``|``(.+?)``""".limited
  private val regexSingleBackquote = """`(.+?)`""".limited

  /**
   * The text with each short-form Secret's value replaced, Copyable spans and everything else
   * left as they are. For MacroSecret.redact; it lives here so the short form is read as rendering
   * reads it: by the one pattern that renders it, past the page's directive lines, and once per
   * stretch between literal blocks -- the runs `extract` pulls. Until 2026-12-01 the pattern ran
   * over the whole source, so a backtick inside a one-line literal block paired with the opening of
   * a value written after the block and left that value in search results: `[[[#!Text ``]]] s``x```.
   * The directive lines are skipped for the same reason: rendering never sees them, so a [[[ written
   * in one must not open a block here. A literal block's own interior is searched as well, which
   * rendering does not do: a `s``x``` shown there is hidden in search results too, which costs nothing.
   */
  private[wikis] def redactShortSecrets(s: String, placeholder: String): String = {
    def redactRun(text: String): String = regexDoubleBackquote.replaceAllIn(text, m =>
      Regex.quoteReplacement(if (m.group(1) != null) s"s``$placeholder``" else m.matched))
    val (directives, content) = s.splitAt(directivesEnd(s))
    redactRun(directives) + partitionLiteralBlocks(content).map { case (_, run) => redactRun(run) }.mkString
  }

  // Where a page's leading #! lines end: what PageContent takes off before rendering starts. It reads
  // the same lines, but keeps no offsets and joins the rest with \n; a redaction has to leave every
  // character where it was, so this walks the raw text instead of asking PageContent.
  private def directivesEnd(s: String): Int = {
    var i = if (s.startsWith("\n#!")) 1 else 0
    while (s.startsWith("#!", i)) {
      val nl = s.indexOf('\n', i)
      i = if (nl < 0) s.length else nl + 1
    }
    i
  }
}
