package logics.wikis.interpreters

import com.aha00a.commons.Implicits._
import com.aha00a.commons.utils.Using
import logics.wikis.RenderLimit.LimitedPattern
import models.ContextWikiPage
import models.PageContent
import models.tables.CalculatedLink
import play.api.Logging

import java.io.File
import java.nio.charset.CodingErrorAction
import java.security.MessageDigest
import java.util.concurrent.TimeUnit
import scala.annotation.tailrec
import scala.io.Codec
import scala.util.control.NonFatal

object InterpreterVim extends TraitInterpreter with Logging {

  private val ColorScheme = "ron"
  private val Shebang = "#!Vim"

  // What a syntax name is made of: the name of a Vim syntax file -- letters, digits, `_`, `-`, and
  // `.` (Vim reads `c.doxygen` as two syntaxes at once).
  private val regexSyntaxName = """[A-Za-z0-9_.-]{1,40}""".limited

  /**
   * The syntax name in what the author wrote after `#!Vim` (or after `#!` on the next line): its
   * first word when that is a syntax name, and otherwise none -- the block then shows without
   * highlighting, as a block that names no syntax does.
   *
   * The name goes into the command line that runs vi (buildCacheEntry) and into an HTML attribute.
   * Until 2026-11-21 it went there as written, so `#!Vim $(...)` ran a command in a shell on the
   * server -- and a preview renders a block for anyone, logged in or not. Even without a shell the
   * name is an Ex command's argument, where `|` starts the next command and `!` runs one, so it is
   * restricted rather than quoted, and it is restricted here, where the block is read, so nothing
   * downstream ever holds anything else.
   */
  private def syntaxName(written: String): String =
    written.trim.split("""\s+""").headOption.filter(regexSyntaxName.matches).getOrElse("")

  case class Parser(raw: String) {
    val (syntax:String, content:String, isError:Boolean) = {
      // The interpreter lookup ignores case (Interpreters.getInterpreter), so `#!vim` reaches
      // here too, and this check has to agree with it. It was case-sensitive until 2026-09-12,
      // and a `#!vim` block showed "Error!".
      if (!raw.regionMatches(true, 0, Shebang, 0, Shebang.length)) {
        ("", "", true)
      } else {
        val lines: Array[String] = raw.split( """\r\n|\n""")
        val writtenOnFirstLine = lines.head.substring(Shebang.length).trim
        val rest = lines.drop(1)
        if (writtenOnFirstLine.nonEmpty) {
          (syntaxName(writtenOnFirstLine), rest.mkString("\n"), false)
        } else {
          rest.headOption match {
            case Some(l2) if l2.startsWith("#!") => (syntaxName(l2.substring(2)), rest.drop(1).mkString("\n"), false)
            // No syntax name: the body shows without highlighting. Until 2026-09-12 it came
            // out empty.
            case _ => ("", rest.mkString("\n"), false)
          }
        }
      }
    }
  }

  override def toHtmlString(content: String)(implicit wikiContext: ContextWikiPage): String =
    toHtmlString(content, getCacheDir)

  /**
   * The cache directory is a parameter so a caller -- a test -- can point it somewhere that cannot
   * be written, which is the case this has to survive: see the fallback below.
   */
  def toHtmlString(content: String, cacheDir: File)(implicit wikiContext: ContextWikiPage):String = {
    implicit val codec:Codec = Codec.UTF8
    val pageContent: PageContent = PageContent(content)

    codec.onMalformedInput(CodingErrorAction.REPLACE)
    codec.onUnmappableCharacter(CodingErrorAction.REPLACE)

    val raw = pageContent.raw
    val parser: Parser = Parser(raw.trim)


    val body = parser.content
    val syntax = parser.syntax
    if(parser.isError) {
      "Error!"
    } else {
      val colorscheme = ColorScheme

      val md5 = MessageDigest.getInstance("MD5").digest((colorscheme + raw).getBytes).map("%02x".format(_)).mkString
      val cacheFileHtmlRaw: File = getCacheFileHtmlRaw(cacheDir, md5)
      val cacheFileHtml: File = getCacheFileHtml(cacheDir, md5)
      // Highlighting is a nicety; the code itself is not. Anything that goes wrong while producing
      // the cache entry -- an unwritable cache directory, no `sh` on the PATH -- degrades to the
      // plain block rather than taking the page down with it. Only the failure to RUN vi was caught
      // before, and only as a RuntimeException, so an IOException from the file work or from
      // starting the process answered 500 for the whole page. On ahawiki.net that is what a
      // freshly written Vim block did: a block already in the cache rendered, a new one 500'd.
      val cachedHtml = try {
        buildCacheEntry(cacheDir, cacheFileHtml, cacheFileHtmlRaw, md5, body, syntax, colorscheme)
        linked(Using(scala.io.Source.fromFile(cacheFileHtml))(_.mkString))
      } catch {
        case NonFatal(e) =>
          logger.error(s"Vim highlighting unavailable, falling back to plain text (md5=$md5, cacheDir=${cacheDir.getPath}): $e")
          plain(body)
      }

      s"""<div data-md5="$md5" data-delete="${controllers.routes.Dev.deleteVimCache(md5)}" class="class_$md5 Interpreter Vim vim notranslate" data-lang="$syntax">""" + cachedHtml + """</div>"""
    }
  }

  private def plain(body: String): String = s"<pre>${body.escapeHtml()}</pre>"

  private val regexScheme = """https?://""".limited
  // `https://<your wiki>` and `http://$HOST/` in an example name none.
  private val regexNamesAHost = """(?s)https?://[\p{L}\p{N}\[].*""".limited
  private val regexTag = """<[^>]*>""".limited
  private val regexSpan = """<span[^>]*>|</span>""".limited

  /**
   * The highlighted block with its addresses as links: every one that names a host.
   *
   * 2html.vim makes links too, and they are taken out here. It looks for addresses after it has
   * written the colours, and ends one at the first `<`. A colour is a tag: `http://127.0.0.1:9000`
   * in a shell command, where numbers have a colour, came out as a link to `http://`, and a page's
   * `/lib/1.8/lib.js` as one to `/lib/`. Here an address goes on over the tags.
   *
   * It is done when a block is read, not when it is cached: an entry lasts for as long as it is
   * drawn, and those from before 2026-12-26 would keep the links Vim made.
   */
  def linked(html: String): String =
    if (!html.contains("://")) html
    else html.split("\n", -1).map(line => if (line.contains("://")) linkedLine(line.replaceAll("<a [^>]*>|</a>", "")) else line).mkString("\n")

  // By the line: 2html.vim closes its spans at the end of each, and puts none inside another.
  private def linkedLine(line: String): String = {
    // The colour that is open after `html`, when `open` was before it.
    def openAfter(open: String, html: String): String =
      regexSpan.findAllIn(html).foldLeft(open)((_, tag) => if (tag == "</span>") "" else tag)

    val out = new StringBuilder
    var at = 0
    var open = ""
    for (scheme <- regexScheme.findAllMatchIn(line) if scheme.start >= at) {
      val before = line.substring(at, scheme.start)
      at = addressEnd(line, scheme.end)
      val text = line.substring(scheme.start, at)
      val address = regexTag.replaceAllIn(text, "")
      val openBefore = openAfter(open, before)
      open = openAfter(openBefore, text)
      out ++= before
      if (!regexNamesAHost.matches(address)) out ++= text
      else if (address == text) out ++= s"""<a href="$address">$text</a>"""
      else {
        // The link holds whole colours: one that is open where it begins or ends is closed there
        // and opened again on the other side.
        if (openBefore.nonEmpty) out ++= "</span>"
        out ++= s"""<a href="$address">$openBefore$text"""
        out ++= (if (open.isEmpty) "</a>" else s"</span></a>$open")
      }
    }
    out ++= line.substring(at)
    out.toString.replaceAll("<span[^>]*></span>", "")
  }

  /** Where the address whose scheme ends at `from` ends, tags passed over. */
  private def addressEnd(line: String, from: Int): Int = {
    def ends(i: Int): Boolean = line.charAt(i) match {
      case '"' | '\'' | '`' | '<' | '>' | '\\' => true
      case '&' => Seq("&quot;", "&lt;", "&gt;", "&#39;").exists(line.startsWith(_, i))
      case c => c.isWhitespace
    }
    def textEnd(i: Int): Int = Iterator.range(i, line.length).find(ends).getOrElse(line.length)
    @tailrec def pastTags(i: Int): Int = {
      val close = if (line.startsWith("<", i)) line.indexOf('>', i) else -1
      if (close < 0) i else pastTags(close + 1)
    }
    // Right after a colour, a bracket or a comma is the language's own, not the address's.
    @tailrec def goOn(end: Int): Int = {
      val next = pastTags(end)
      if (next == end || next == line.length || ends(next) || ")]},;|*".indexOf(line.charAt(next)) >= 0) end
      else goOn(textEnd(next))
    }
    @tailrec def beforeTags(i: Int): Int =
      if (i > from && line.charAt(i - 1) == '>') beforeTags(line.lastIndexOf('<', i - 1)) else i
    val end = goOn(textEnd(from))
    // Nor is a mark that ends the sentence, which the semicolon of an `&amp;` does not.
    val following = pastTags(end)
    val endsASentence = following == line.length || line.charAt(following).isWhitespace
    val isMark = end > from && ".,;:}".indexOf(line.charAt(end - 1)) >= 0 && !line.startsWith("&amp;", end - 5)
    if (endsASentence && isMark) beforeTags(end - 1) else end
  }

  /**
   * How vi is run: as a program with its arguments, not through a shell. Until 2026-11-22 the same
   * command line was written to `{md5}.sh` and run with `sh`, so a block left four files behind --
   * the code, the script, vi's own HTML and the HTML the page reads -- and only the last was ever
   * read again. Without the shell there is no quoting for anything to escape from; the syntax
   * name is still restricted (syntaxName), because it is an Ex command's argument either way.
   *
   * `--not-a-term` because it is not one: without it vi says so and waits two seconds for somebody
   * to have read that. Until 2026-12-26 it did, at each new block.
   */
  def viCommand(syntax: String, colorscheme: String, rawHtmlOut: File, textIn: File): Seq[String] = Seq(
    "vi", "--not-a-term", "-T", "xterm",
    "+set encoding=utf-8", s"+colorscheme $colorscheme", "+syntax on", "+set nonu", s"+set syntax=$syntax",
    "+runtime! syntax/2html.vim", s"+wq! ${rawHtmlOut.getSlashBasedPath}", "+q!",
    textIn.getSlashBasedPath,
  )

  /** What a working directory under the cache is called. The cleanup removes one left behind by a
    * process that died while vi ran (CacheFileCleanupService). */
  val WorkDirPrefix = "work-"

  // The largest block there is takes vi a fifth of a second.
  private val ViSeconds = 10L

  /**
   * Whether vi was done in time. It is ended when it is not: what it takes is up to the text, and a
   * syntax can go over a long line for minutes, one `synID` for each of its characters.
   */
  private def runVi(command: Seq[String]): Boolean = {
    val vi = new ProcessBuilder(command: _*).redirectErrorStream(true).redirectOutput(ProcessBuilder.Redirect.DISCARD).start()
    val isDone = vi.waitFor(ViSeconds, TimeUnit.SECONDS)
    if (!isDone) vi.destroyForcibly().waitFor(1, TimeUnit.SECONDS)
    isDone
  }

  private def buildCacheEntry(
    cacheDir: File,
    cacheFileHtml: File,
    cacheFileHtmlRaw: File,
    md5: String,
    body: String,
    syntax: String,
    colorscheme: String,
  )(implicit codec: Codec): Unit = {
    if (isCacheFileHtmlInvalid(cacheFileHtml)) {
      cacheDir.mkdirs()
      // vi's input and output live in a directory of their own, inside the cache so the finished
      // file moves into place on the same file system, and the directory goes when this is done.
      val workDir = java.nio.file.Files.createTempDirectory(cacheDir.toPath, WorkDirPrefix).toFile
      try {
        val textIn = new File(workDir, "in.txt")
        val rawHtmlOut = new File(workDir, cacheFileHtmlRaw.getName)
        textIn.writeAll(body)
        val command = viCommand(syntax, colorscheme, rawHtmlOut, textIn)
        logger.info(command.mkString(" "))
        val finished = new File(workDir, cacheFileHtml.getName)
        if (runVi(command)) writeCacheFileHtml(rawHtmlOut, finished, md5)
        else {
          // Kept as it is, unlike when there is no vi: it would take as long at every view.
          logger.warn(s"vi took more than $ViSeconds seconds, the block stays without highlighting (md5=$md5)")
          finished.writeAll(plain(body))
        }
        java.nio.file.Files.move(finished.toPath, cacheFileHtml.toPath, java.nio.file.StandardCopyOption.REPLACE_EXISTING)
      } finally {
        Option(workDir.listFiles()).toSeq.flatten.foreach(_.delete())
        workDir.delete()
      }
    } else {
      markUsed(cacheFileHtml)
    }
  }

  /**
   * An entry's modification time is when it was last drawn, at a day's grain: that is what the
   * monthly cleanup reads to drop entries nothing has drawn for a year. The access time looked like
   * it would do and did not -- anything that reads the directory sets it, and one read of every
   * file on 2026-11-21 made all 7,043 entries look used that day.
   */
  def markUsed(cacheFileHtml: File, now: Long = System.currentTimeMillis()): Unit =
    if (now - cacheFileHtml.lastModified() > 24L * 60 * 60 * 1000) cacheFileHtml.setLastModified(now)

  private def writeCacheFileHtml(cacheFileHtmlRaw: File, cacheFileHtml: File, md5: String)(implicit codec: Codec): Unit = {
    {
      if(cacheFileHtmlRaw.exists()) {
        val lines = Using(scala.io.Source.fromFile(cacheFileHtmlRaw))(_.getLines().toSeq)
        val style = lines.dropWhile(!_.startsWith("<style")).takeWhile(_ != "</style>")
        val styleReplaced = style
          .filterNot(l => l.startsWith("*"))
          .map(_.replaceAll("^(\\.)", s".AhaWiki .wikiContent .class_$md5 pre $$1"))
          .map(_.replaceAll("^pre", s".AhaWiki .wikiContent .class_$md5 pre"))
          .map(_.replaceAll("^body", s".AhaWiki .wikiContent .class_$md5 pre"))
        val styleString = styleReplaced.mkString("\n") + "</style>"
        val pre = lines.dropWhile(!_.startsWith("<pre")).takeWhile(_ != "</pre>").mkString("\n") + "</pre>"

        cacheFileHtml.writeAll(styleString + pre)
      } else {
        // vi wrote nothing -- it is missing, or it failed. The caller then shows the code escaped
        // and caches nothing, so installing vim later fixes the block. Until 2026-11-21 this
        // wrote the code into the cache as it was, unescaped: `List<String>` lost `<String>`, an
        // HTML example ran as markup, and it stayed so after vim was installed.
        throw new java.io.IOException(s"vi wrote no highlighted file for ${cacheFileHtmlRaw.getName}")
      }
    }
  }

  private def isCacheFileHtmlInvalid(cacheFileHtml: File): Boolean = {
    if(!cacheFileHtml.exists())
      return true

    if(cacheFileHtml.length() > 310)
      return false

    val s = Using(scala.io.Source.fromFile(cacheFileHtml))(_.mkString)
    s.endsWith("</style><pre>\n</pre>") || s.endsWith("</style><pre id='vimCodeElement'>\n</pre>")
  }

  def getCacheDir: File = new File(new File("cache"), "Vim")

  def getCacheFileHtmlRaw(cacheDir: File, md5: String): File = new File(cacheDir, md5 + ".raw.html")

  def getCacheFileHtml(cacheDir: File, md5: String): File = new File(cacheDir, md5 + ".html")

  override def toSeqLink(content: String)(implicit wikiContext: ContextWikiPage): Seq[CalculatedLink] = Seq()
}
