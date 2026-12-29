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

  private def extractRepresentativeImage(content: String, pageName: String)(implicit connection: Connection, site: models.tables.Site, wikiContext: ContextWikiPage): Option[String] = Interpreters.limited {
    lazy val markup = markupOnly(content)
    extractSchemaImages(content).headOption.map(normalizeImageValue(_, pageName))
      .orElse(extractAttachmentImage(pageName))
      .orElse(extractMacroImage(markup))
      .orElse(extractMacroAttachmentKey(markup).map(MacroAttachment.toAttachmentUri(_, site.seq, pageName)))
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
   */
  def rename(name: String, newName: String, comment: String, viaApi: Boolean, userApiKey: Option[Long])(implicit wikiContext: ContextWikiPage, connection: Connection, after: logics.AfterCommit, database: Database, ahaWikiCache: AhaWikiCache): Unit = {
    implicit val site: models.tables.Site = wikiContext.site
    Page.rename(name, newName)
    insertRow(name, 1, LocalDateTime.now(), comment, isMinorEdit = false, s"#!redirect $newName", viaApi, userApiKey)
    after.always(ahaWikiCache.PageMeta.SeqPageLatestSummary.invalidate()((database, site)))
    after {
      wikiContext.pageCalculationActor ! Calculate(site, newName)
      wikiContext.pageCalculationActor ! Calculate(site, name)
    }
  }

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
        // Read before the page's words are counted and compared, which may take seconds: where the page
        // says it is gets looked up from here, and whoever views the page next is to find it known.
        val seqSchemaOrg: Seq[CalculatedSchemaOrg] = Interpreters.toSeqSchemaOrg(pageContent)
        logics.wikis.interpreters.InterpreterQuery.placeOf(seqSchemaOrg)
