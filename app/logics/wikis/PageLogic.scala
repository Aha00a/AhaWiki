package logics.wikis

import actors.ActorPageCalculator.Calculate
import anorm.SqlParser.flatten
import anorm.SqlParser.int
import anorm.SqlParser.str
import anorm.SqlStringInterpolation
import com.aha00a.commons.Implicits._
import com.aha00a.commons.utils.StopWatch
import logics.AhaWikiCache
import logics.ApplicationConf
import logics.wikis.RenderLimit.LimitedPattern
import logics.wikis.interpreters.InterpreterSchema
import logics.wikis.interpreters.Interpreters
import logics.wikis.macros.MacroAttachment
import logics.wikis.macros.MacroImage
import models.HighScoredTerm
import models._
import models.tables.CalculatedCosineSimilarity
import models.tables.CalculatedTerm
import models.tables.CalculatedTermFrequency
import models.tables.CalculatedLink
import models.tables.Page
import models.tables.CalculatedSchemaOrg
import models.tables.Attachment
import models.tables.PageMeta
import models.tables.Permission
import models.tables.PictureSize
import play.api.Logger
import play.api.db.Database

import java.net.URLDecoder
import java.nio.charset.StandardCharsets
import java.sql.Connection
import java.time.LocalDateTime
import scala.collection.immutable
import scala.util.matching.Regex

object PageLogic {
  private val percentEncodedRegex: Regex = """(?:%[0-9A-Fa-f]{2})+""".limited
  private val DescriptionMaxLength = 180

  private[wikis] def decodePercentEncodedText(text: String): String =
    percentEncodedRegex.replaceAllIn(text, m =>
      Regex.quoteReplacement(URLDecoder.decode(m.matched, StandardCharsets.UTF_8.name()))
    )

  private def truncateDescription(text: String): String = {
    if (text.length <= DescriptionMaxLength) text else text.take(DescriptionMaxLength).trim + "..."
  }

  private def textOf(content: String)(implicit wikiContext: ContextWikiPage): String =
    decodePercentEncodedText(Interpreters.toSnippet(content)).replaceAll("""\s+""", " ").trim

  /**
   * What a page says, as against what it is: its text without its #!Schema blocks. An infobox is
   * drawn over a page's text and reads «Movie Name Parasite Director …», and a few words about the
   * page should not begin there. Empty for a page that is nothing but such blocks.
   */
  def bodyText(content: String)(implicit wikiContext: ContextWikiPage): String =
    Interpreters.limited(textOf(regexSchemaBlock.replaceAllIn(content, "")))(_ => "")

  def extractDescription(content: String)(implicit wikiContext: ContextWikiPage): Option[String] =
    if (PageContent(content).redirect.nonEmpty) None else bodyText(content).toOption.map(truncateDescription)

  /**
   * The text a link's preview shows the start of: what the page says, and for a page that says
   * nothing, what its infobox does -- which is all such a page has. Until 2026-12-18 it was the
   * page's whole text, so a film's preview began with its infobox while its description, cut from
   * the same page, began with its first sentence.
   */
  def previewText(content: String)(implicit wikiContext: ContextWikiPage): String =
    Interpreters.limited(bodyText(content).toOption.getOrElse(textOf(content)))(_ => "")


  private val regexMacroImage = MacroImage.regexInText
  private val regexMacroAttachment = MacroAttachment.regexInText
  private val regexSchemaBlock = """(?is)\[\[\[#!\s*Schema[^\n]*\n(.*?)]]]""".limited

  private def normalizeImageValue(value: String, pageName: String)(implicit site: models.tables.Site): String = {
    regexMacroAttachment.findFirstMatchIn(value) match {
      case Some(m) =>
        val rawKey = m.group(1).split(",").headOption.map(_.trim).getOrElse("")
        MacroAttachment.toAttachmentUri(rawKey, site.seq, pageName)
      case None => value
    }
  }

  /** The pictures the page's `#!Schema` blocks name, as they are written there. */
  private[wikis] def extractSchemaImages(content: String): Seq[String] =
    regexSchemaBlock.findAllMatchIn(content).flatMap(block => InterpreterSchema.imagesOf(block.group(1))).map(_.trim).filter(_.nonEmpty).toSeq

  // A page's markup as the renderer reads it (ExtractConvertInjectBackQuote.markupOnly). The image
  // macros are looked for in this rather than in the raw text, because a [[Image(...)]] written in
  // a code span or a #!Vim block is shown, not run. Until 2026-10-03 it became the page's image
  // anyway: Dev Page, which lists the image sources in backticks, had "..." for its image, and
  // every graph that showed the page asked for /... and got a 404.
  private[wikis] def markupOnly(content: String): String = new ExtractConvertInjectBackQuote().markupOnly(content)

  private[wikis] def extractMacroImage(markup: String): Option[String] = {
    regexMacroImage.findAllMatchIn(markup).flatMap { m =>
      m.group(1).split(",").headOption.map(_.trim).filter(_.nonEmpty)
    }.toSeq.headOption
  }

  private[wikis] def extractMacroAttachmentKey(markup: String): Option[String] = {
    regexMacroAttachment.findAllMatchIn(markup).flatMap { m =>
      m.group(1).split(",").headOption.map(_.trim).filter(_.nonEmpty)
    }.toSeq.headOption
  }

  private def extractAttachmentImage(pageName: String)(implicit connection: Connection, site: models.tables.Site): Option[String] = {
    Attachment.selectUploadedByPage(site.seq, pageName).headOption.map(att => logics.AttachmentLogic.toUri(site.seq, att.objectKey))
  }

  /**
   * The page's picture: the first of what its `#!Schema` block names, its newest attachment, an
   * Image macro, an Attachment macro. Not an attachment that was deleted, whichever of them names
   * it: while it is kept its object is there, and the page's picture is handed out to whoever is
   * shown a link to the page -- a preview, the graph, `[[AroundThisDay]]` (PageImageUrl.forReader
   * signs what is here and asks nothing). Deleting an attachment and restoring one have the page
   * calculated again for that (WikiAttachment.deleteAttachment, ApiAdminSite).
   */
  private def extractRepresentativeImage(content: String, pageName: String)(implicit connection: Connection, site: models.tables.Site, wikiContext: ContextWikiPage): Option[String] = Interpreters.limited {
    lazy val markup = markupOnly(content)
    def notDeleted(image: String): Boolean =
      logics.AttachmentLogic.objectKeyFromUri(site.seq, image).forall(key => Attachment.selectDeletedObjectKeysAmong(site.seq, Seq(key)).isEmpty)
    Seq[() => Option[String]](
      () => extractSchemaImages(content).headOption.map(normalizeImageValue(_, pageName)),
      () => extractAttachmentImage(pageName),
      () => extractMacroImage(markup),
      () => extractMacroAttachmentKey(markup).map(MacroAttachment.toAttachmentUri(_, site.seq, pageName)),
    ).view.flatMap(_()).find(notDeleted)
  }(_ => None)

  import models.RequestWrapper
  import models.tables.Site

  def insert(name: String, revision: Long, dateTime: LocalDateTime, comment: String, isMinorEdit: Boolean, body: String, viaApi: Boolean = false, userApiKey: Option[Long] = None)(implicit wikiContext: ContextWikiPage, connection: Connection): Unit = {
    insertRow(name, revision, dateTime, comment, isMinorEdit, body, viaApi, userApiKey)
    wikiContext.pageCalculationActor ! Calculate(wikiContext.site, name)
  }

  /**
   * `text` without the control characters a wrong key leaves in it: Ctrl+] is U+001D. Nothing draws
   * them, and in a link they are part of the name, so it goes to a page that is not there under a
   * name that looks right. Tab and the ends of lines stay.
   *
   * Every save takes them out of the text it is given, before it asks anything of it, and `insert`
   * stores the text it was asked about. For an hour of 2026-12-26 they were taken out in `insert`,
   * after RawHtml.refusal had looked: `[[Ht`, a control character and `ml(...)]]` is no macro to it,
   * and was one once saved.
   */
  def withoutControlCharacters(text: String): String = text.filterNot(c => (c < ' ' && !"\t\n\r".contains(c)) || c == '\u007f')

  private def insertRow(name: String, revision: Long, dateTime: LocalDateTime, comment: String, isMinorEdit: Boolean, body: String, viaApi: Boolean, userApiKey: Option[Long])(implicit wikiContext: ContextWikiPage, connection: Connection): Unit = {
    import models.tables.Page
    import models.tables.Site
    implicit val site: Site = wikiContext.site
    val user = wikiContext.requestWrapper.getUser
    Page.insert(Page(name, revision, dateTime, None, user.map(_.seq), wikiContext.requestWrapper.remoteAddress, comment, isMinorEdit, body, viaApi, userApiKey))
  }

  /**
   * Moves a page to `newName` and leaves a redirect under the old one. The web form and API v1 each
   * did this themselves until 2026-11-18, and the form did it without a transaction: a failed
   * redirect left the page moved and its old address answering nothing. Call it inside
   * [[logics.AfterCommit.withTransaction]]; the calculations of both names wait for the commit, or
   * the one for the new name could read before it and find no page there.
   *
   * The old name is calculated too: it is a page now, the redirect, and without a PageMeta row
   * nothing that lists pages off that table sees it -- the PageList macro and the script that mirrors the
   * wiki into docs/ among them.
   *
   * The heading the page begins with moves with it, when it reads as the page's name (`withTitle`): since
   * 2026-12-30, by the owner's word that of course it does. Until then a renamed page went on calling
   * itself what it had been called, until somebody edited the line.
   *
   * With `rewriteLinks` the pages that link to the old name, and those that have it as a value of a
   * `#!Schema` block, are written to the new one (LinkRename), each as a minor edit of whoever
   * renames. When none of them names the old name any more there is no redirect either: the owner's
   * rule of 2026-12-30 for a page that moves, until then followed by hand, a page at a time. A link
   * stays where it cannot be rewritten -- on a page the renamer may not edit, or in a macro or a
   * block that reads its text its own way -- and then the redirect stays with it. What is rewritten
   * goes with the rename: the transaction rolls back as one.
   *
   * The rules written for the page's own name move with it (`Exact` rows of Permission: what the edit
   * screen's «who may read» writes), in the place of any the new name had. Until 2027-01-02 they
   * stayed on the old name, and a page only its owner could read was anyone's to read under its
   * new one: a page of the owner's was, for 67 seconds, the day it was renamed through the API. They
   * stay under the old name too, a copy: a redirect there names the page, and a file of the page's
   * that could not be deleted there once it was copied is still listed by the old name, with an
   * address that opens it (WikiAttachment.pageAttachments). For an hour of that day the rules were
   * taken off an old name with no redirect, while every attachment was still listed there.
   * A rule for a shape of name (`StartsWith`, a regular expression) is the name's, not the
   * page's, and a page renamed out of one is open as the rules say: `openedToAnyone` tells whoever
   * renamed it, who may have meant just that.
   *
   * The page's attachments move with it, files and rows, since that evening
   * (AttachmentLogic.moveWithPage, which has why and in what order). If they cannot,
   * [[logics.AttachmentLogic.MoveFailed]] goes up through the transaction and nothing is renamed;
   * the two callers answer with its message.
   */
  def rename(name: String, newName: String, comment: String, viaApi: Boolean, userApiKey: Option[Long], rewriteLinks: Boolean = false)(
    implicit wikiContext: ContextWikiPage, connection: Connection, after: logics.AfterCommit, database: Database, ahaWikiCache: AhaWikiCache, crossInstanceBus: logics.CrossInstanceBus,
  ): Renamed = {
    implicit val site: models.tables.Site = wikiContext.site
    val now = LocalDateTime.now()
    // Before anything is written: it asks S3 for every file, and fails before there is anything to undo.
    val attachments = logics.AttachmentLogic.moveWithPage(site.seq, name, newName)(connection, wikiContext.applicationConf, after)
    val note = s"rename: $name → $newName"
    val links = if (rewriteLinks) linksTo(name, Some(newName)) else Seq.empty
    val (own, others) = links.partition(_.name == name)
    val rewrittenOthers = others.collect { case LinkingPage(page, revision, linkCount, valueCount, _, _, Some(text), _, rowCount) =>
      insertRow(page, revision + 1, now, note, isMinorEdit = true, text, viaApi, userApiKey)
      RewrittenPage(page, revision + 1, linkCount, valueCount, rowCount)
    }
    // The page itself: its links to itself, when they were asked for, and the heading it begins with.
    // One revision for the two, under the old name, which moves with the others a line below.
    val latest = Page.selectLastRevision(name)
    val ownText = latest.map(page => withTitle(own.headOption.flatMap(_.text).getOrElse(page.content), name, newName))
    val ownRevision = (for (page <- latest; text <- ownText if text != page.content) yield {
      insertRow(name, page.revision + 1, now, note, isMinorEdit = true, text, viaApi, userApiKey)
      page.revision + 1
    }).orElse(latest.map(_.revision)).getOrElse(0L)
    val rewrittenOwn = own.collect { case linking if linking.links + linking.rows > 0 => RewrittenPage(newName, ownRevision, linking.links, 0, linking.rows) }
    val left = others.filter(_.left).map(_.name)
    // Read inside the transaction, not from the cache: what is decided here is written here.
    val rules = Permission.select()
    val ownRules = rules.filter(_.isOfPage(name))
    val readableByAnyoneBefore = new logics.PermissionLogic(rules).permitted(name, "", Permission.Action.Read.id)
    Page.rename(name, newName)
    val redirect = !rewriteLinks || left.nonEmpty
    if (redirect) insertRow(name, 1, now, comment, isMinorEdit = false, s"#!redirect $newName", viaApi, userApiKey)
    if (ownRules.nonEmpty) {
      Permission.deleteExactTarget(newName)
      ownRules.foreach(rule => Permission.upsert(rule.copy(target = newName)))
      after.always(logics.AhaWikiCacheMemoryPermission.invalidate(site.seq))
    }
    val openedToAnyone = !readableByAnyoneBefore && new logics.PermissionLogic(Permission.select()).permitted(newName, "", Permission.Action.Read.id)
    after.always(ahaWikiCache.PageMeta.SeqPageLatestSummary.invalidate()((database, site)))
    val editor = wikiContext.requestWrapper.getUser.map(_.nickname).getOrElse("Guest")
    after {
      wikiContext.pageCalculationActor ! Calculate(site, newName)
      // The old name too, redirect or none: without one the calculation finds no page and does nothing.
      wikiContext.pageCalculationActor ! Calculate(site, name)
      for (page <- rewrittenOthers) {
        wikiContext.pageCalculationActor ! Calculate(site, page.name)
        crossInstanceBus.publishPageUpdated(site.seq, page.name, page.revision, editor, now, None)
      }
    }
    val readable = wikiContext.wikiPermission
    Renamed((rewrittenOthers ++ rewrittenOwn).sortBy(_.name), left.filter(readable.isReadable), left.filterNot(readable.isReadable).size, redirect, ownRevision, ownRules.size, openedToAnyone, attachments)
  }

  /**
   * `text` with the heading it begins with written for `newName`, when that heading reads as `name`
   * and nothing else: the first line under the `#!` lines, `= Name` or, as most pages of a wiki
   * with a hierarchy have it, `= [Parent] Name` -- a link to the page above in the place of the words
   * it shares with it. A heading is read as a reader reads it, each link as its words.
   *
   * A link in the heading stays where the new name still has its words standing as they stood, a
   * word of their own or not: `= [Dev] Api` moved to `Dev Api Keys` is `= [Dev] Api Keys`, and
   * `= [Shop](Branch)` moved to `Shop(Other)` is `= [Shop](Other)`. Where it does not, the page has
   * left what the link named, and the heading is the new name alone: moved to `Developer Api` it is
   * `= Developer Api`, not `= [Dev]eloper Api`.
   *
   * Any other first line is the author's own words and stays. So does every one when the new name
   * could not stand in a heading as itself -- a mark of markup in it, or an end that a heading reads
   * as its own.
   *
   * For a few hours of 2026-12-30 only `= Name` was rewritten. The owner pointed out how many headings
   * have a link: on the wiki this repository mirrors, 90 pages of 139, and 32 with the name alone.
   */
  def withTitle(text: String, name: String, newName: String)(implicit wikiContext: ContextWikiPage): String = {
    import logics.wikis.interpreters.InterpreterWiki
    val lines = text.split("\n", -1)
    val first = PageContent(text).linesBeforeContent
    val Heading = InterpreterWiki.regexHeading
    def titleOf(line: String): Option[String] = line match {
      case Heading("=", null, title, null, null) => Some(title)
      case _ => None
    }
    val written = for {
      line <- lines.lift(first)
      lineEnd = if (line.endsWith("\r")) "\r" else ""
      title <- titleOf(line.stripSuffix("\r"))
      if WikiSnippet.holdsNoMarkup(newName) && InterpreterWiki.linksAsText(title) == name
      newTitle = titleWithItsLinks(title, name, newName).getOrElse(newName)
      newLine = s"= $newTitle"
      // Read back: the line is a heading of these words, and they read as the new name.
      if titleOf(newLine).contains(newTitle) && InterpreterWiki.linksAsText(newTitle) == newName
    } yield lines.updated(first, newLine + lineEnd).mkString("\n")
    written.getOrElse(text)
  }

  /**
   * A heading that reads as `name`, written for `newName` with its links kept: each where its words
   * stand in the new name, after the one before it, with what is between them taken from the new
   * name. None when it has no link, or one whose words the new name has not got standing as they
   * did: beside a letter or a digit only where they stood beside one.
   */
  private def titleWithItsLinks(title: String, name: String, newName: String)(implicit wikiContext: ContextWikiPage): Option[String] = {
    import logics.wikis.interpreters.InterpreterWiki
    import logics.wikis.interpreters.ahaMark.AhaMarkLink
    val links = InterpreterWiki.regexLink.findAllMatchIn(title).filter(_.group(1) == null).toSeq
    val words = links.map(link => InterpreterWiki.uriAndAlias(link).map { case (uri, alias) => AhaMarkLink(uri, alias).aliasWithDefault }.getOrElse(""))
    def inAWord(c: Option[Char]): Boolean = c.exists(_.isLetterOrDigit)
    // Where each link's words begin in the old name: the heading's own text up to it, read as the name is.
    val oldStarts = links.map(link => InterpreterWiki.linksAsText(title.substring(0, link.start)).length)
    if (links.isEmpty || words.exists(_.isEmpty) || links.exists(_.group(2) != null)) None
    else {
      val starts = scala.collection.mutable.ArrayBuffer[Int]()
      var from = 0
      val placed = links.indices.forall { index =>
        val word = words(index)
        val (besideBefore, besideAfter) = (inAWord(name.lift(oldStarts(index) - 1)), inAWord(name.lift(oldStarts(index) + word.length)))
        Iterator.iterate(newName.indexOf(word, from))(at => newName.indexOf(word, at + 1)).takeWhile(_ >= 0)
          .find(at => (besideBefore || !inAWord(newName.lift(at - 1))) && (besideAfter || !inAWord(newName.lift(at + word.length)))) match {
            case Some(at) => starts += at; from = at + word.length; true
            case None => false
          }
      }
      Option.when(placed) {
        val ends = starts.zip(words).map { case (at, word) => at + word.length }
        val between = (0 +: ends.toSeq).zip(starts.toSeq :+ newName.length).map { case (from, until) => newName.substring(from, until) }
        between.head + links.zip(between.tail).map { case (link, after) => link.matched + after }.mkString
      }
    }
  }

  /** A page whose links, values and rows of a map a rename wrote to the new name, with the revision that holds them. */
  final case class RewrittenPage(name: String, revision: Long, links: Int, values: Int, rows: Int = 0)

  /**
   * What a rename did beside moving the page: the pages it rewrote, the pages that still name the
   * old name -- those the renamer may read by name, the others counted -- whether a redirect was
   * left, and the revision the page itself has now, which is one more when its heading or its links
   * to itself were rewritten. And of who may read it: how many rules written for its own name moved
   * with it, and whether anyone may read it now who could not before -- it left a rule for a
   * shape of name. And how many attachments moved with it.
   */
  final case class Renamed(rewritten: Seq[RewrittenPage], left: Seq[String], leftUnnamed: Int, redirect: Boolean, revision: Long, rules: Int = 0, openedToAnyone: Boolean = false, attachments: Int = 0)

  /**
   * A page that links to another or names it as a value, as a rename of that other finds it.
   *
   * @param links  how many of its links can be written to a new name
   * @param values how many values of its `#!Schema` blocks can
   * @param rows   how many rows of its `#!Map` blocks can: those named as the page is
   * @param props  the properties it has the name as a value of, as they are stored
   * @param left   whether it names the page in a way that stays: a link or a value that cannot be
   *               rewritten, or any at all on a page the renamer may not edit
   * @param text   its text with those rewritten, when it has any
   * @param editable whether the renamer may read and edit it: nothing of a page that is not is rewritten
   */
  final case class LinkingPage(name: String, revision: Long, links: Int, values: Int, props: Seq[String], left: Boolean, text: Option[String], editable: Boolean = true, rows: Int = 0)

  /** The pages that link to `name` or name it as a value of a `#!Schema` block, the page itself left out. */
  def pagesLinkingTo(name: String)(implicit connection: Connection, site: Site): Seq[String] =
    (linkingTo(name) ++ namingAsValue(name).keys).distinct.filterNot(_ == name).sorted

  private def linkingTo(name: String)(implicit connection: Connection, site: Site): Seq[String] =
    CalculatedLink.selectDst(name).map(_.src).distinct

  // The pages that have the name as a value, each with the properties it is a value of. A value is a
  // name, drawn as a link to the page of that name. The page's own values say what the thing is
  // called and stay as they are, whatever its page is renamed to.
  private def namingAsValue(name: String)(implicit connection: Connection, site: Site): Map[String, Seq[String]] =
    CalculatedSchemaOrg.selectWhereValue(name).filterNot(_.page == name).groupBy(_.page).map { case (page, rows) => page -> rows.map(_.prop).distinct.sorted }

  /** Whether more pages link to `name` than one rename rewrites (LinkRename.MaxPages): asked before one is begun. */
  def tooManyLinkTo(name: String)(implicit connection: Connection, site: Site): Boolean =
    pagesLinkingTo(name).size > LinkRename.MaxPages

  /**
   * What the rename form says before a page is renamed: the heading that moves with it, if one does, how many
   * pages link to it or have it as a value, and of each the renamer may read, what a rename would do
   * to it. Of more than one rename rewrites, their number alone. And how many rules of who may read
   * and change it are written for its own name, which move with it, and how many attachments it has,
   * which do too.
   */
  final case class RenameLinks(count: Int, pages: Seq[LinkingPage], unnamed: Int, title: Option[String], rules: Int = 0, attachments: Int = 0) {
    def tooMany: Boolean = count > LinkRename.MaxPages
    def someStay: Boolean = unnamed > 0 || pages.exists(_.left)
  }

  def renameLinks(page: Page)(implicit wikiContext: ContextWikiPage, connection: Connection): RenameLinks = {
    implicit val site: Site = wikiContext.site
    val name = page.name
    // The heading as it is written, when a rename would write it anew.
    val title = Option.when(withTitle(page.content, name, name + StandInSuffix) != page.content) {
      page.content.split("\n", -1).lift(PageContent(page.content).linesBeforeContent).fold("")(_.stripSuffix("\r"))
    }
    val count = pagesLinkingTo(name).size
    val rules = Permission.select().count(_.isOfPage(name))
    val attachments = Attachment.selectUploadedByPage(site.seq, name).size
    if (count > LinkRename.MaxPages) RenameLinks(count, Seq.empty, 0, title, rules, attachments)
    else {
      val (named, unnamed) = linksTo(name, None).filterNot(_.name == name).partition(linking => wikiContext.wikiPermission.isReadable(linking.name))
      RenameLinks(count, named, unnamed.size, title, rules, attachments)
    }
  }

  /**
   * The pages that link to `name` or name it as a value, by name, with what a rename of it could do
   * to each: its links and values written to `newName`, or to a name that stands in for one while
   * none is chosen, as the rename form asks before it. A page the renamer may not read is among
   * them, for the rename to count; the form and the answers leave its name out. The page itself is
   * among them when it links to itself: its text moves with it, and its values stay.
   */
  def linksTo(name: String, newName: Option[String])(implicit wikiContext: ContextWikiPage, connection: Connection): Seq[LinkingPage] = {
    implicit val site: models.tables.Site = wikiContext.site
    val permission = wikiContext.wikiPermission
    val naming = namingAsValue(name)
    (linkingTo(name) ++ naming.keys).distinct.sorted.flatMap { page =>
      val props = naming.getOrElse(page, Seq.empty)
      Page.selectLastRevision(page).map { latest =>
        if (!permission.isReadable(page) || !permission.isWritable(page, pageExists = true)) LinkingPage(page, latest.revision, 0, 0, props, left = true, None, editable = false)
        else {
          val context = wikiContext.contextForPage(Seq(page), RenderingMode.Normal, wikiContext.localDateNow).holding(connection)
          val rewritten = LinkRename.rewrite(latest.content, name, newName.getOrElse(name + StandInSuffix), values = page != name)(context)
          val changed = rewritten.rewritten > 0 || rewritten.values > 0 || rewritten.rows > 0
          // What every save is asked (RawHtml): a text that would put new HTML on the page, from someone
          // who may not, is not saved. A name written in another's place adds none; this is for the day one does.
          val refused = changed && RawHtml.refusal(page, Some(latest.content), rewritten.text)(context, connection).isDefined
          val result =
            if (refused) LinkRename.Result(latest.content, 0, rewritten.left + rewritten.rewritten + rewritten.rows, 0, rewritten.valuesLeft + rewritten.values)
            else rewritten
          LinkingPage(page, latest.revision, result.rewritten, result.values, props, result.left > 0 || result.valuesLeft > 0, Some(result.text).filter(_ => changed && !refused), rows = result.rows)
        }
      }
    }
  }

  // What a name not chosen yet is taken to end with: letters every form of link, and a heading, holds.
  private val StandInSuffix = " (renamed)"

  def getListPageByPermission()(implicit provider: RequestWrapper, connection: Connection, contextSite: ContextSite, ahaWikiCache: AhaWikiCache): Seq[PageLatestSummary] = {
    implicit val site: Site = contextSite.site
    implicit val tupleDatabaseSite: (Database, Site) = contextSite.tupleDatabaseSite

    val wikiPermission = contextSite.wikiPermission

    val list: Seq[PageLatestSummary] = ahaWikiCache.PageMeta.SeqPageLatestSummary.get()
    // Every rule of most sites targets every page, and then one answer serves the whole list
    // instead of one match per page -- see WikiPermission.isReadableRegardlessOfTarget.
    wikiPermission.isReadableRegardlessOfTarget match {
      case Some(true) => list
      case Some(false) => Seq.empty
      case None => list.filter(p => wikiPermission.isReadable(p.name))
    }
  }

  /**
   * How long a calculation stands before a view may redo it.
   *
   * Almost everything `calculate` derives -- description, image, term frequencies, links, schema.org
   * -- comes from the page's own text, which only an edit changes, and every edit queues its own
   * calculation. What goes stale without one is the page's similar pages: `CalculatedCosineSimilarity`
   * rows are written from the calculated page's side only, so another page's edit reaches this page's
   * list when this page is calculated again. A view is what does that, and until 2026-10-12 one view
   * in ten did it every time. In the first 80 minutes of one instance taking every request, views
   * started 16 calculations, 8.7s in all and up to 3.8s each, three of them for a page calculated
   * less than half an hour before.
   *
   * A day is how far behind a similar-pages list may now run. It is also how long a change to the
   * calculation itself takes to reach a page that is viewed but not edited.
   *
   * What it bought, measured on the production log over 12.9 days before and 6.3 days after it
   * went live on 2026-10-24: the repeats. Calculations started by views ran 18.6 times per 80
   * minutes before and 20.2 after -- crawlers spread their views over pages that have not been
   * calculated in a day -- while a page recalculated within half an hour of the last time went
   * from 293 cases to 3, about 7% of the runs. How the runs were told apart and why the cost of
   * one run went up afterwards are on the wiki page Dev Page, «Calculation». Kept: the price is a
   * similar-pages list up to a day late, which is the same as before, and the repeats are gone.
   */
  val ViewRecalculationInterval: java.time.Duration = java.time.Duration.ofDays(1)

  /**
   * A term held by more than this share of all calculated pages is left out of a page's
   * similarity: out of the dot product and out of the page's norm.
   *
   * The similarity of a page is a join of its terms against every page that shares one, so a
   * term's cost is the number of pages holding it, and a handful of terms that nearly every page
   * holds -- particles, "page", "wiki" -- are most of the work and say nothing about which pages
   * are alike. The English stop words in `seqStopWord` were the whole defence until 2026-11-01;
   * the wiki is mostly Korean. Measured on the 130 wiki pages in this repository (tokenised the
   * same way): 64 of 12,299 terms stood in more than a fifth of the pages and made 38% of the
   * join work, the squared frequencies summed. A fifth keeps a term that a strong theme of the
   * wiki shares.
   *
   * The common terms stay in the stored vectors. The first version dropped them from the vector
   * itself, and the count that decides which terms are common was read from those same vectors:
   * each page calculated under the cut lowered the count by one, until it fell to the cutoff and
   * the next page kept the term again -- every common term would have settled at the cutoff with
   * a holder set that changed on every recalculation, which the daily recalculation from views
   * would never let rest. Read from vectors the cut does not touch, the count is a fact about the
   * text, and the decision is the same on every calculation.
   *
   * The cut applies when a page is calculated, so a pair of pages agrees on a term once the one
   * being compared has been calculated under it. Setting the ratio above 1 restores the old
   * similarity at the next calculation of each page.
   */
  val MaxDocumentFrequencyRatio: Double = 0.2

  /**
   * Below this many pages the cut does nothing: on a wiki of thirty pages, a fifth is six, and a
   * term six pages share is a subject, not noise. Also what keeps the specs' small fixtures whole.
   */
  val MinDocumentFrequencyCutoff: Long = 20

  /** The document frequency above which a term is left out, for a corpus of this many pages. */
  def documentFrequencyCutoff(calculatedPages: Long): Long =
    math.max(MinDocumentFrequencyCutoff, math.ceil(calculatedPages * MaxDocumentFrequencyRatio).toLong)

  /**
   * The terms of a page that are too common to count, given how many other pages hold each
   * (`documentFrequencyOfOthers`, absent for a term no other page holds). The page holds every one
   * of its own terms, so its own count is the others' plus one.
   */
  def commonTermsOf(terms: Seq[Long], documentFrequencyOfOthers: Map[Long, Int], cutoff: Long): Seq[Long] =
    terms.filter(term => documentFrequencyOfOthers.getOrElse(term, 0) + 1 > cutoff)

  /** True when the page was calculated at its latest revision less than ViewRecalculationInterval
    * ago. No row, no update time or a revision behind the latest all mean it was not. */
  def isCalculatedRecently(meta: Option[PageMeta], lastRevision: Option[Long], now: LocalDateTime): Boolean =
    meta.exists(m => lastRevision.contains(m.revision) && m.dateUpdated.exists(_.isAfter(now.minus(ViewRecalculationInterval))))

  /**
   * What is stored of a page beside its text: its image, its description, its words, its links and its
   * schema.org values. A page that is too much to draw (RenderLimit) has none of them, but it has its
   * PageMeta row like any other: a page without one is what ActorPageCalculator looks for, so until
   * 2026-12-26 one that ended the process here would have ended it again a minute after each start.
   */
  def calculate(name: String)(
    implicit
    database: Database,
    connection: Connection,
    applicationConf: ApplicationConf,
    ahaWikiCache: AhaWikiCache,
    wikiActors: WikiActors,
    requestWrapper: RequestWrapper,
    logger: Logger,
    site: Site,
  ): Unit = {
    val verbose = false;
    val seqStopWord: Seq[String] = """at in on of by to is the gmail com http https""".split("""\s""").toSeq

    Page.selectLastRevision(name) foreach { page =>
      implicit val contextWikiPage: ContextWikiPage = new ContextWikiPage(Seq(page.name), RenderingMode.Normal).holding(connection)

      val revisionIsStillThere = PageMeta.upsert(
        pageName = page.name,
        revision = page.revision,
        image = extractRepresentativeImage(page.content, page.name),
        description = extractDescription(page.content),
        size = page.content.length,
      )

      if (!revisionIsStillThere) {
        // Deleted or renamed since it was read a few lines up. Nothing more is derived from a
        // revision that is gone; the request that removed it queues its own calculation.
        logger.info(s"\t\tCalculate: ${site.name}(${site.seq})\t$name\trevision ${page.revision} is gone, skipped")
      } else {
        // The row is committed now (the connection autocommits), so the page lists may be read
        // again -- see AhaWikiCache.PageMeta.invalidateLists for what happened without this.
        ahaWikiCache.PageMeta.invalidateLists()((database, site))
        // Split once; the text, the links and the schema.org rows are all read from this.
        val pageContent = PageContent(page.content)
        // Read before the page's words are counted and compared, which may take seconds: where the page
        // says it is gets looked up from here, and whoever views the page next is to find it known.
        val seqSchemaOrg: Seq[CalculatedSchemaOrg] = Interpreters.toSeqSchemaOrg(pageContent)
        logics.wikis.interpreters.InterpreterQuery.placeOf(seqSchemaOrg)
        val text = Interpreters.toText(pageContent)
        if (!text.isNullOrEmpty) {
          val seqWord = decodePercentEncodedText(text)
            .replaceAll("""([a-z])([A-Z])""", "$1 $2")
            .replaceAll("""(\d{4})-(\d{2})-(\d{2})""", "$1$2$3")
            .replaceAll("""(\d{2}):(\d{2}):(\d{2})""", "$1$2$3")
            .replaceAll("""[{}\[\]/?.,;:|)*~`!^\-_+<>@#$%&\\=('"]""", " ")
            .toLowerCase()
            .split("""\s""").toSeq
            .flatMap(s => s.replaceAll("""^(\d{8})t(\d{6})$""", "$1").split(" ").toSeq)
            .filterNot(s => s.length < 2)
            .filterNot(s => s.length > 15)
            .filterNot(s => s.matches("""\d{1,2}"""))
          val seqWordFiltered = seqWord.filter(w => !seqStopWord.contains(w))
          val wordCount = seqWordFiltered.groupByCount()
          val seqWordCountSorted = wordCount.toSeq.sortBy(-_._2)

          val termByWord = CalculatedTerm.ensureSeqByTerm(seqWordCountSorted.map(_._1))
          val seqTermFrequency = seqWordCountSorted.flatMap { case (term, frequency) => termByWord.get(term).map(_ -> frequency) }
          // Every term is stored; the common ones are left out of the norm and the dot product.
          // Counted among the other pages, plus this one, which holds each of its own terms.
          val commonTerms = commonTermsOf(
            termByWord.values.toSeq,
            CalculatedTermFrequency.selectDocumentFrequencyOfOthers(termByWord.values.toSeq, name),
            documentFrequencyCutoff(CalculatedTermFrequency.countCalculatedPages()),
          )
          CalculatedTermFrequency.replace(name, seqTermFrequency, excludedFromNorm = commonTerms)

          if(verbose)
            logger.info(seqWordCountSorted.take(10).mkString(" "))

          CalculatedCosineSimilarity.recalc(name, excludedTerms = commonTerms)
        } else {
          CalculatedTermFrequency.delete(name)
          CalculatedCosineSimilarity.delete(name)
        }

        val seqLink = Interpreters.toSeqLink(pageContent).filterNot(_.isDstExternal) ++ Seq(CalculatedLink(page.name, "", ""))
        CalculatedLink.delete(name)
        CalculatedLink.insert(seqLink)

        CalculatedSchemaOrg.delete(name)
        CalculatedSchemaOrg.insert(seqSchemaOrg)

        // To be asked how large they are, so that the page keeps their places (ServicePictureSize): the
        // pictures its #!Schema blocks name, and those it drew into its text when that was read above.
        val seqSchemaPicture = Interpreters.limited(InterpreterSchema.pictureUrls(extractSchemaImages(page.content)))(_ => Seq.empty)
        PictureSize.want(seqSchemaPicture ++ contextWikiPage.pictures.drawn, LocalDateTime.now())
      }
    }
  }

  def selectHighScoredTerm(name: String, similarPageNames: Seq[String])(implicit connection: Connection, site: models.tables.Site): Seq[HighScoredTerm] = {
    selectHighScoredTerm(site, name, site, similarPageNames)
  }

  /**
   * The terms a page shares with each of its similar pages, strongest first.
   *
   * The caller keeps the first ten per page, so the ordering has to be total. Ranking by the
   * summed frequency alone left every tie to the database, which does not answer the same way
   * twice: `SimilarPages` rendered a different set of terms, in a different order, on two
   * consecutive requests for a page nobody had edited.
   *
   * The ORDER BY names the columns, not the aliases the SELECT gives them. It is the same order;
   * H2 does not read an alias inside an expression there, and until 2026-11-21 that kept every
   * spec from drawing a `[[SimilarPages]]` list that had a row in it.
   */
  def selectHighScoredTerm(
    sourceSite: models.tables.Site,
    name: String,
    targetSite: models.tables.Site,
    similarPageNames: Seq[String],
  )(implicit connection: Connection): Seq[HighScoredTerm] = {
    if (similarPageNames.isEmpty) {
      immutable.Seq()
    } else {
      SQL"""
SELECT
    CTF2.name, CT.term, CTF1.frequency frequency1, CTF2.frequency frequency2
    FROM CalculatedTermFrequency CTF1
    INNER JOIN CalculatedTermFrequency CTF2 ON CTF1.term = CTF2.term
    INNER JOIN CalculatedTerm CT ON CTF1.term = CT.seq
    WHERE
        CTF1.site = ${sourceSite.seq} AND CTF1.name = $name AND
        CTF2.site = ${targetSite.seq} AND CTF2.name IN ($similarPageNames)
    ORDER BY CTF1.frequency + CTF2.frequency DESC, CTF1.frequency DESC, CT.term ASC
      """
        .as(str("name") ~ str("term") ~ int("frequency1") ~ int("frequency2") *).map(flatten)
        .map(HighScoredTerm.tupled)
    }
  }
}
