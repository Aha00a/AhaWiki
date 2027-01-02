package controllers

import logics.wikis.PageNameUrl
import actors.ActorPageCalculator.Calculate
import org.apache.pekko.actor._
import org.apache.pekko.stream.scaladsl.{Flow, Sink, Source}
import org.apache.pekko.stream.{Materializer, OverflowStrategy}
import com.aha00a.commons.Implicits._
import com.aha00a.commons.utils.BooleanUtil

import com.aha00a.play.Implicits._
import com.github.difflib.UnifiedDiffUtils
import logics._
import logics.wikis.LineDiff
import logics.wikis.LinkRename
import logics.wikis.PageLogic
import logics.wikis.PageRating
import logics.wikis.PageTemplate
import logics.wikis.RawHtml
import logics.wikis.RenderLimit
import logics.wikis.WikiPermission
import logics.wikis.WikiPermissionDetail
import logics.wikis.WikiSnippet
import logics.wikis.SignedReadUrlLogic
import logics.wikis.interpreters.InterpreterQuery
import logics.wikis.interpreters.Interpreters
import logics.wikis.macros.MacroAroundThisDay
import logics.wikis.macros.MacroBacklinks
import logics.wikis.macros.MacroTwinPages
import models.RequestWrapper
import models._
import models.tables.CalculatedCosineSimilarity
import models.tables.Config
import models.tables.Page
import models.tables.PageWithoutContent
import models.tables.Permission
import models.tables.Site
import models.tables.User
import models.tables.UserEmail
import play.api.Environment
import play.api.Configuration
import play.api.Logging
import play.api.Mode
import play.api.data.Form
import play.api.data.Forms._
import play.api.db.Database
import play.api.libs.json.JsValue
import play.api.libs.json.Json
import play.api.libs.ws.WSClient
import play.api.mvc._

import java.net.URLEncoder
import java.sql.Connection
import java.time.LocalDateTime
import javax.inject._
import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.concurrent.duration._
import scala.jdk.CollectionConverters._
import scala.util.Try

object Wiki {
  // What blame spends (RenderLimit): on a line, which becomes a row of a table, some 770 characters of HTML
  // and what the template makes of them on the way; and on reading a revision, one character for this many.
  private val CostOfBlameLine = 1800L
  private val ReadPerCharacter = 16

  private[controllers] def shouldNotifyTelegramForPageSave(isMinorEdit: Boolean, viaApi: Boolean): Boolean =
    !isMinorEdit && !viaApi

  /**
   * What the editor opens with for a section's Edit link: the lines `lineStart` to `lineEnd`
   * (exclusive) of the page, and the range in the page as stored -- or the whole page, when the
   * range is missing, backwards or past the end.
   *
   * The link's numbers count the page's content lines, its `#!` lines left out, so the directive
   * lines are added here. Every link has to count that way: a #!Paper page's and a month page's
   * counted the directives too until 2026-11-21, and they were added twice (InterpreterBlockUnit
   * renders a section's link and checks it opens that section).
   */
  def partialEdit(pageContent: String, lineStart: Option[Int], lineEnd: Option[Int]): (String, Option[(Int, Int)]) = {
    val linesBeforeContent = models.PageContent(pageContent).linesBeforeContent
    val partialRange = for {
      start <- lineStart.filter(_ > 0).map(_ + linesBeforeContent)
      end <- lineEnd.filter(_ > 0).map(_ + linesBeforeContent)
      if end >= start
    } yield (start, end)

    val pageLines = pageContent.split("""\r\n|\n""", -1).toSeq
    val partialRangeInBounds = partialRange.filter { case (_, end) => end <= pageLines.length + 1 }
    val initialEditorText = partialRangeInBounds
      .map { case (start, end) => pageLines.slice(start - 1, end - 1).mkString("\n") }
      .getOrElse(pageContent)

    (initialEditorText, partialRangeInBounds)
  }
}

/**
 * Reading and writing a wiki page: view, save, delete, rename, and the preview the editor
 * asks for while typing.
 *
 * What used to sit alongside moved out by concern — [[WikiAttachment]] puts bytes in S3,
 * [[WikiRealtime]] holds the page WebSocket, and [[WikiSpreadsheet]] pulls in someone else's
 * service. The rendering helpers stayed because view and preview render the same way, and
 * the page-permission helpers stayed because view shows the summary and save applies it.
 *
 * `save` still announces the change to watchers, through [[logics.CrossInstanceBus]]. That is
 * deliberate: the bus and the [[logics.PageCursorHub]] under it are shared with the WebSocket
 * rather than owned by it, so the two can live apart without each keeping half the watchers.
 * The other paths that write a revision announce it the same way — see the bus.
 */
class Wiki @Inject()(implicit val
controllerComponents: ControllerComponents,
                     actorSystem: ActorSystem,
                     database: Database,
                     environment: Environment,
                     wikiActors: WikiActors,
                     applicationConf: ApplicationConf,
                     ahaWikiCache: AhaWikiCache,
                     wsClient: WSClient,
                     executionContext: ExecutionContext,
                     configuration: Configuration,
                     telegramLogic: TelegramLogic,
                     crossInstanceBus: CrossInstanceBus,
) extends BaseController with JsonResults with FormResults with AdminAuth with Logging {
  implicit class RichResult(result: Result) {
    def withHeaderRobotNoIndexNoFollow: Result = result.withHeaders("X-Robots-Tag" -> "noindex, nofollow")
  }

  private lazy val signedReadUrlSecret: String = configuration.getOptional[String]("play.http.secret.key").getOrElse("")

  private val pagePermissionModeKeep = "keep"
  private val pagePermissionModeGeneral = "general"
  private val pagePermissionModePrivateRead = "privateRead"
  private val pagePermissionModePrivateWrite = "privateWrite"
  private val pagePermissionModes = Set(
    pagePermissionModeKeep,
    pagePermissionModeGeneral,
    pagePermissionModePrivateRead,
    pagePermissionModePrivateWrite,
  )

  private def normalizePagePermissionMode(value: Option[String], isNewPage: Boolean): String = {
    val mode = value.map(_.trim).filter(pagePermissionModes.contains).getOrElse(pagePermissionModeKeep)
    if (isNewPage && mode == pagePermissionModeKeep) pagePermissionModeGeneral else mode
  }

  private def pagePermissionSummary(name: String)(implicit request: RequestHeader, connection: Connection, site: Site): Seq[(String, String)] = {
    val permissions = Permission.select()
    val permissionLogic = new PermissionLogic(permissions)
    val currentActors = SessionLogic.getUser(request)
      .map { user =>
        val emails = UserEmail.selectEmailsByUser(user.seq)
        if (emails.nonEmpty) emails else user.loginEmail.toSeq
      }
      .getOrElse(Seq.empty)
    val matchingTargetPermissions = permissionLogic.seq.filter(_.targetMatches(name))

    def actionName(action: Int): String =
      Permission.Action.values.find(_.id == action).map(_.toString).getOrElse(action.toString)

    def permissionLabel(permission: Permission): String = {
      val target = if (permission.targetType == Permission.TargetType.All) "*" else permission.target
      val actor = if (permission.actorType == Permission.ActorType.All) "*" else permission.actor
      s"${permission.targetType}($target), ${permission.actorType}($actor) -> ${actionName(permission.action)}"
    }

    val currentMatch = permissionLogic.matched(name, currentActors)
      .map(permission => "Current User" -> permissionLabel(permission))
      .getOrElse("Current User" -> "None")
    val anonymousMatch = permissionLogic.matched(name, "")
      .map(permission => "Anonymous User" -> permissionLabel(permission))
      .getOrElse("Anonymous User" -> "None")
    val targetMatches = if (matchingTargetPermissions.isEmpty) {
      Seq("Page Matching" -> "None")
    } else {
      matchingTargetPermissions.map(permission => "Page Matching" -> permissionLabel(permission))
    }

    currentMatch +: anonymousMatch +: targetMatches
  }

  private def applyPagePermissionMode(name: String, mode: String, actor: String)
                                     (implicit connection: Connection, site: Site): Unit = {
    mode match {
      case `pagePermissionModeKeep` =>
      case `pagePermissionModeGeneral` =>
        Permission.deleteExactTarget(name)
        AhaWikiCacheMemoryPermission.invalidate(site.seq)
      case `pagePermissionModePrivateRead` =>
        Permission.deleteExactTarget(name)
        Permission.upsert(Permission(name, Permission.TargetType.Exact, "", Permission.ActorType.All, Permission.Action.None.id))
        Permission.upsert(Permission(name, Permission.TargetType.Exact, actor, Permission.ActorType.Exact, Permission.Action.Admin.id))
        AhaWikiCacheMemoryPermission.invalidate(site.seq)
      case `pagePermissionModePrivateWrite` =>
        Permission.deleteExactTarget(name)
        Permission.upsert(Permission(name, Permission.TargetType.Exact, "", Permission.ActorType.All, Permission.Action.Read.id))
        Permission.upsert(Permission(name, Permission.TargetType.Exact, actor, Permission.ActorType.Exact, Permission.Action.Admin.id))
        AhaWikiCacheMemoryPermission.invalidate(site.seq)
      case _ =>
    }
  }

  // Every name under the parent domain reaches this server through the wildcard, and a host with
  // no site otherwise draws an empty wiki titled notFound.
  def view(nameEncoded: String, revision: Int, action: String): Action[AnyContent] = Action { implicit request =>
    if (SiteLogic.get(request.host).isNotFound && OAuthHandoff.isUnderParent(request.host, applicationConf.AhaWiki.siteRequest.parentDomain()))
      NotFound("There is no wiki at this address.").withHeaderRobotNoIndexNoFollow
    else
      renderView(nameEncoded, revision, action)
  }

  private def renderView(nameEncoded: String, revision: Int, action: String)(implicit request: Request[AnyContent]): Result = {
    database.withConnection { implicit connection =>
      implicit val site: Site = SiteLogic.get(request.host)

      val name = PageNameUrl.decode(nameEncoded)

      implicit val contextWikiPage: ContextWikiPage = ContextWikiPage(name).holding(connection)
      implicit val provider: RequestWrapper = contextWikiPage.requestWrapper

      val pageFirstRevision = Page.selectFirstRevision(name)
      val pageLastRevision = Page.selectLastRevision(name)
      // Revision 0 is the latest, which was just read. Page.select would read it a second time.
      val pageSpecificRevision = if (revision == 0) pageLastRevision else Page.select(name, revision)

      // The one split of the revision shown; renderReadablePage takes it rather than making its own.
      val pageSpecificRevisionContent = pageSpecificRevision.map(s => PageContent(s.content))
      val pageExists = pageLastRevision.isDefined
      val wikiPermission = contextWikiPage.wikiPermission
      val hasReadPermissionRestriction = !wikiPermission.isReadableByAnonymous(name)
      val permissionDetail = Some(wikiPermission.detail(name, pageExists))
      val isReadableByPermission = wikiPermission.isReadable(name)
      val isReadableBySignedUrl = SignedReadUrlLogic.verifyReadRequest(
        host = request.host,
        name = name,
        revision = revision,
        action = action,
        expiresAtEpochSeconds = SignedReadUrlLogic.parseEpochSecond(request.getQueryString(SignedReadUrlLogic.QueryParamExpires)),
        signature = request.getQueryString(SignedReadUrlLogic.QueryParamSignature),
        secret = signedReadUrlSecret,
      )
      val isReadable = isReadableByPermission || isReadableBySignedUrl
      val isWritable = wikiPermission.isWritable(name, pageExists)
      val isRenamable = wikiPermission.isRenamable(name)
      val isDeletable = wikiPermission.isDeletable(name)

      //noinspection ScalaUnusedSymbol
      (pageSpecificRevision, action, isReadable, isWritable) match {
        // A name the reader may not read is denied before anything else is looked at: whether a
        // page has it, whether the engine ships one (conf/Page), the revision or action asked for.
        // Until 2026-12-01 it came after, so a name that was a page came back denied and one that
        // was not came back missing, or drawn from conf/Page -- typing names told a stranger which
        // pages a private wiki had (wiki page AccessControl, «읽을 수 없는 이름»). Writing needs
        // more than reading (Permission.Action), so no case below that writes is cut off by this.
        case (_, _, false, _) =>
          Forbidden(views.html.Wiki.error(name)).withHeaderRobotNoIndexNoFollow

        case (None, "edit", _, true) =>
          // `?template=Template:Person` starts the page from that template, if the reader may read it.
          // Anything else asked for under that name falls through to the usual starting text.
          val fromTemplate: Option[String] = request.getQueryString("template")
            .filter(PageTemplate.isTemplate)
            .flatMap(templateName => Page.selectLastRevision(templateName)
              .filter(template => wikiPermission.isReadable(templateName)))
            .map(template => PageTemplate.start(template.content, name))
          // The name as text (WikiSnippet.asLiteralText): the editor draws the preview of what it opens
          // with by itself, and the name is whatever the address held. Until 2026-12-26 a link to the
          // editor of a page called `[[Html(<img src=x onerror=...>)]]` ran that in the browser of
          // whoever followed it and may write there -- the wiki's owner, on a wiki of one.
          val content = fromTemplate.getOrElse(DefaultPageLogic.getOption(name).getOrElse(s"= ${WikiSnippet.asLiteralText(name)}\n"))
          val page = Page(name, 0, LocalDateTime.now(), Some("AhaWiki"), None, "127.0.0.1", "", isMinorEdit = false, content)
          val (initialEditorText, partialRange) = buildEditFormState(page.content, request)
          Ok(views.html.Wiki.edit(
            page,
            applicationConf,
            initialEditorText,
            partialRange,
            canManagePagePermission = isAdmin,
            pagePermissionDefault = pagePermissionModeGeneral,
            pagePermissionSummary = pagePermissionSummary(name),
            isNewPage = true,
            isRenamable = isRenamable,
            isDeletable = isDeletable,
          )).withHeaders("X-Robots-Tag" -> "noindex, nofollow")

        case (None, "edit", _, false) =>
          Forbidden(views.html.Wiki.error(name)).withHeaderRobotNoIndexNoFollow


        case (None, _, _, _) =>
          renderNotFoundPage(name, isWritable, pageFirstRevision, pageLastRevision)

        case (Some(page), "" | "view", true, _) =>
          renderReadablePage(page, pageSpecificRevisionContent.getOrElse(PageContent(page.content)), name, isWritable, hasReadPermissionRestriction, permissionDetail, pageFirstRevision, pageLastRevision)
        case (Some(page), "diff", true, _) =>
          renderDiffPage(name)

        case (Some(page), "raw", true, _) => Ok(page.content).withHeaderRobotNoIndexNoFollow
        case (Some(page), "history", true, _) => Ok(views.html.Wiki.history(name, Page.selectHistory(name))).withHeaderRobotNoIndexNoFollow
        case (Some(_), "blame", true, _) =>
          renderBlamePage(name, isWritable, pageFirstRevision, pageLastRevision)

        case (Some(page), "edit", _, true) =>
          val (initialEditorText, partialRange) = buildEditFormState(page.content, request)
          Ok(views.html.Wiki.edit(
            page,
            applicationConf,
            initialEditorText,
            partialRange,
            canManagePagePermission = isAdmin,
            pagePermissionDefault = pagePermissionModeKeep,
            pagePermissionSummary = pagePermissionSummary(name),
            isNewPage = false,
            isRenamable = isRenamable,
            isDeletable = isDeletable,
          )).withHeaderRobotNoIndexNoFollow
        case (Some(page), "rename", _, _) if isRenamable => Ok(views.html.Wiki.rename(page, PageLogic.renameLinks(page))).withHeaderRobotNoIndexNoFollow
        case (Some(page), "delete", _, _) if isDeletable => Ok(views.html.Wiki.delete(page)).withHeaderRobotNoIndexNoFollow
        case _ => Forbidden(views.html.Wiki.error(name)).withHeaderRobotNoIndexNoFollow
      }
    }
  }

  private def buildEditFormState(pageContent: String, request: RequestHeader): (String, Option[(Int, Int)]) = {
    val lineStart = request.getQueryString("lineStart").flatMap(v => scala.util.Try(v.toInt).toOption).filter(_ > 0)
    val lineEnd = request.getQueryString("lineEnd").flatMap(v => scala.util.Try(v.toInt).toOption).filter(_ > 0)
    Wiki.partialEdit(pageContent, lineStart, lineEnd)
  }

  private def renderNotFoundPage(name: String, isWritable: Boolean, pageFirstRevision: Option[PageWithoutContent], pageLastRevision: Option[Page])
                                (implicit wikiContext: ContextWikiPage, connection: Connection, site: Site): Result = {
    val additionalInfo = getAhaMarkAdditionalInfo(name)

    def render(status: Status, content: String): Result = {
      val contentInterpreted = Interpreters.toHtmlString(content + additionalInfo)
      status(views.html.Wiki.view(name, name, "", contentInterpreted, isWritable, pageFirstRevision, pageLastRevision))
    }

    // A page shipped with the engine is a page. One made up from its name is too, but the names are
    // without end -- any date, any schema value -- and most hold nothing, so it is kept out of the
    // index and its links are not followed. A date far from any the site uses is not made up at all,
    // so the calendar has an end. The wiki page Dev Page has why.
    val templates = wikiContext.setPageNameByPermission.filter(PageTemplate.isTemplate).toSeq.sorted
    DefaultPageLogic.getOption(name).toOption
      .filter(_ => DefaultPageLogic.isWithinCalendarSpan(name, wikiContext.setPageNameByPermission, wikiContext.localDateNow.getYear))
      .map(content => render(Ok, content))
      .map(result => if (DefaultPageLogic.isShippedPage(name)) result else result.withHeaderRobotNoIndexNoFollow)
      .getOrElse(render(NotFound, WikiSnippet.notFound(name, templates, logics.ScreenLanguage.Language.current,
        logics.wikis.SimilarPageNames.of(name, wikiContext.setPageNameByPermission))))
  }

  private def renderReadablePage(page: Page,
                                 pageContent: PageContent,
                                 name: String,
                                 isWritable: Boolean,
                                 hasReadPermissionRestriction: Boolean,
                                 permissionDetail: Option[WikiPermissionDetail],
                                 pageFirstRevision: Option[PageWithoutContent],
                                 pageLastRevision: Option[Page])
                                (implicit request: Request[AnyContent], wikiContext: ContextWikiPage, connection: Connection, site: Site): Result = {
    try {
      val additionalInfo = getAhaMarkAdditionalInfo(name)
      pageContent.redirect match {
        case Some(directive) =>
          val redirectFromEditLink = s"/w/${PageNameUrl.encode(page.name)}?action=edit"
          val message = s"""Redirected from <a href="$redirectFromEditLink">${page.name.escapeHtml()}</a>"""
          val newMessage = request.flash.get("success").map(v => v + "<br/>" + message).getOrElse(message)
          // This is one more hop, and a flash lives for one. Whatever arrived goes on with it, not
          // only the message added to here: a login that comes back through a redirecting
          // FrontPage is carrying what it has to say to the page after this one.
          Redirect(routes.Wiki.view(PageNameUrl.encode(directive), 0, "")).flashing(request.flash + ("success" -> newMessage))
        case None =>
          SessionLogic.getUser(request).foreach(user => models.tables.UserViewHistory.insert(user.seq, site.seq, page.name))
          val description = wikiContext.seqPageByPermission
            .find(_.name == name)
            .flatMap(_.description)
            .orElse(PageLogic.extractDescription(page.content))
            .getOrElse(name)
          val (interpreter, contentInterpreted) = pageContent.interpreter match {
            case None | Some("Wiki") =>
              ("Wiki", Interpreters.toHtmlString(page.content + additionalInfo))
            case Some("Paper") =>
              // additionalInfo (See Also and the rest) is rendered outside the paper, on the page's own surface color.
              ("Paper", Interpreters.toHtmlString(pageContent) +
                s"""<div class="paperAdditionalSection">${Interpreters.toHtmlString(additionalInfo)}</div>""")
            case Some(other) =>
              (other, s"""<h1>${name.escapeHtml()}</h1>""" + Interpreters.toHtmlString(pageContent) + Interpreters.toHtmlString(additionalInfo))
          }
          // `page` is the revision asked for, which is not always the latest: the view tells an old
          // revision apart by comparing it with pageLastRevision.
          val socialImageUrl = models.tables.PageMeta.select(name).flatMap(_.image).flatMap(logics.wikis.PageImageUrl.forSocialPreview(_, request.host))
          val pageColor = models.tables.CalculatedSchemaOrg.selectPageColorMap(Seq(name)).get(name)
          Ok(views.html.Wiki.view(name, description, interpreter, contentInterpreted, isWritable, pageFirstRevision, pageLastRevision, hasReadPermissionRestriction, permissionDetail, Some(page), socialImageUrl, pageColor))
      }
    }
    finally {
      // A view only refreshes what other pages' edits change, and only once the last calculation
      // has aged -- PageLogic.ViewRecalculationInterval says why. One view in ten asks, so the age
      // check costs one small query per ten views; a developer on localhost always recalculates.
      if (environment.mode == Mode.Dev && request.isLocalhost)
        wikiActors.pageCalculation ! Calculate(site, name)
      else if (BooleanUtil.random(0.1))
        wikiActors.pageCalculation ! Calculate(site, name, onlyIfStale = true)
    }
  }
  private def renderDiffPage(name: String)(implicit request: Request[AnyContent], contextWikiPage: ContextWikiPage, connection: Connection, site: Site): Result = {
    // Scanners put injection strings into these; until 2026-10-31 `.toInt` on them answered 500
    // six times in a month. A number that is not one is the caller's mistake, so 400.
    val afterOption = request.getQueryString("after").fold(Option(0))(_.toIntOption)
    val beforeOption = afterOption.flatMap(after => request.getQueryString("before").fold(Option(after - 1))(_.toIntOption))
    (afterOption, beforeOption) match {
      case (Some(after), Some(before)) => renderDiffPage(name, before, after)
      case _ => BadRequest("before and after must be revision numbers").withHeaderRobotNoIndexNoFollow
    }
  }

  private def renderDiffPage(name: String, before: Int, after: Int)(implicit request: Request[AnyContent], contextWikiPage: ContextWikiPage, connection: Connection, site: Site): Result =
    ofRevisions(s"Diff of $name") {
      val beforePage = Page.selectSpecificRevision(name, before)
      val afterPage = Page.selectSpecificRevision(name, after)

      def lines(page: Option[Page]): Seq[String] = {
        val content = page.map(_.content).getOrElse("")
        RenderLimit.spendOnLines(content)
        content.splitLinesSeq()
      }
      val beforeContent = lines(beforePage)
      val diff = LineDiff(beforeContent, lines(afterPage))

      val beforeComment = beforePage.map(_.comment).getOrElse("")
      val afterComment = afterPage.map(_.comment).getOrElse("")

      val unifiedDiff = UnifiedDiffUtils.generateUnifiedDiff(name, name, beforeContent.asJava, diff, 10).asScala.mkString("\n")
      Ok(views.html.Wiki.diff(name, before, beforeComment, after, afterComment, unifiedDiff))
    }

  private def renderBlamePage(name: String, isWritable: Boolean, pageFirstRevision: Option[PageWithoutContent], pageLastRevision: Option[Page])(implicit request: Request[AnyContent], contextWikiPage: ContextWikiPage, connection: Connection, site: Site): Result =
    ofRevisions(s"Blame of $name") {
      import com.aha00a.colors.GradientPreset
      var mostLines = 0
      val blame = Page.selectHistoryStream(name, new Blame[PageMetaData, String](), (blame: Blame[PageMetaData, String], p) => {
        RenderLimit.spend(p.content.length / Wiki.ReadPerCharacter)
        // The lines are held, if not to the last revision then until the next. Counted before there are any.
        val lines = 1 + p.content.count(_ == '\n')
        if (lines > mostLines) {
          RenderLimit.spend(Wiki.CostOfBlameLine * (lines - mostLines))
          mostLines = lines
        }
        blame.next(new PageMetaData(p), p.content.splitLinesSeq())
      })
      val seqRevision: Seq[Long] = blame.seqBlameLine.map(_.metaData.revision).distinct.sorted
      val mapRevisionColorLight = seqRevision.map(v => (v, GradientPreset.ahaWikiBlame.getColor(seqRevision.indexOf(v).toDouble / seqRevision.size).toHashString)).toMap
      val mapRevisionColorDark = seqRevision.map(v => (v, GradientPreset.ahaWikiBlameDark.getColor(seqRevision.indexOf(v).toDouble / seqRevision.size).toHashString)).toMap
      Ok(views.html.Wiki.blame(blame, mapRevisionColorLight, mapRevisionColorDark, isWritable, pageFirstRevision, pageLastRevision))
    }

  /** A page made of the revisions of one, which may be too much as a drawing may: then a page that says so. */
  private def ofRevisions(title: String)(made: => Result)(implicit contextWikiPage: ContextWikiPage): Result =
    Interpreters.limited(made)(reason => Ok(views.html.Wiki.notDrawn(title, reason))).withHeaderRobotNoIndexNoFollow

  private case class MarkupContext(otherYears: Option[String], nearbyPlaces: Boolean, schema: String, backlinks: Boolean, twinPages: Boolean, similarPages: Boolean, adjacentPages: Int)

  def getAhaMarkAdditionalInfo(name: String)(implicit wikiContext: ContextWikiPage, connection: Connection, site: Site): String = {
    val schemaMarkup = getMarkupSchema(name)
    val hasBacklinks = MacroBacklinks.visibleLinksTo(name).nonEmpty
    val sameSiteSimilarPages = CalculatedCosineSimilarity.selectSameSite(name).view.filter(_.and(wikiContext.pageCanSee)).take(1).toSeq
    val crossSiteSimilarPages = CalculatedCosineSimilarity.selectCrossSite(name).view.filter(c => anonymousCanRead(c.site2, c.name2)).take(1).toSeq
    val adjacentPagesCount = Adjacent.getSeqLinkFiltered(name).length

    val context = MarkupContext(
      otherYears = MacroAroundThisDay.monthDayOfOtherYears,
      nearbyPlaces = InterpreterQuery.placeOf(name).isDefined,
      schema = schemaMarkup.toOption.map(generateSchemaMarkup).getOrElse(""),
      backlinks = hasBacklinks,
      twinPages = hasTwinPages(name),
      similarPages = sameSiteSimilarPages.nonEmpty || crossSiteSimilarPages.nonEmpty,
      adjacentPages = adjacentPagesCount,
    )

    // The titles in the reader's language (FrameText); the ids stay, so links to them hold.
    if (context.otherYears.isEmpty && !context.nearbyPlaces && isEmptyMarkup(context)) "" else generateFullMarkup(context, logics.ScreenLanguage.Language.current)
  }

  /**
   * That day alone, as the title says. With the blank line after it, so that a page without this section is
   * drawn as if there were no such section.
   */
  private def generateOtherYearsMarkup(t: String => String, monthDay: String): String =
    s"=== ${t("otherYears").replace("{day}", monthDay)} === #Other-Years-Generated.generated\n[[AroundThisDay(0)]]\n\n"

  /**
   * The small map of a page that says where it is, with the places near it. With the blank line after it,
   * as the section above has it: a page without this one is drawn as if there were no such section.
   */
  private def generateNearbyPlacesMarkup(t: String => String): String =
    s"=== ${t("nearbyPlaces")} === #Nearby-Places-Generated.generated\n[[NearbyPlaces]]\n\n"

  private def generateSchemaMarkup(schema: String): String =
    s"=== [schema:Schema Schema] === #Schema-Generated.generated\n$schema"

  private def generateBacklinksMarkup(t: String => String): String =
    sm"""=== ${t("backlinks")} === #Backlinks-Generated.generated
      |<Columns count="3" gap="16" minWidth="220">
      |[[Backlinks]]
      |</Columns>"""

  private def generateSimilarPagesMarkup(t: String => String): String =
    s"=== ${t("similarPages")} === #Similar-Pages-Generated.generated\n${t("similarPages.note")}\n[[SimilarPages]]"

  private def generateAdjacentPagesMarkup(t: String => String): String =
    s"=== ${t("adjacentPages")} === #Adjacent-Pages-Generated.generated\n[[AdjacentPages]]"

  private def generateTwinPagesMarkup(t: String => String): String =
    s"=== ${t("twinPages")} === #Twin-Pages-Generated.generated\n[[TwinPages]]"

  /** Whether no page is joined to this one: a day page that only shares its day with others has no graph to draw. */
  private def isEmptyMarkup(context: MarkupContext): Boolean =
    context.schema.isEmpty && !context.backlinks && !context.twinPages && !context.similarPages && context.adjacentPages == 0

  private def generateFullMarkup(context: MarkupContext, language: logics.ScreenLanguage.Language): String = {
    val t: String => String = key => logics.FrameText(key, language)
    val otherYearsMarkup = context.otherYears.map(generateOtherYearsMarkup(t, _)).getOrElse("")
    val nearbyPlacesMarkup = if (context.nearbyPlaces) generateNearbyPlacesMarkup(t) else ""
    val backlinksMarkup = if (context.backlinks) generateBacklinksMarkup(t) else ""
    val twinPagesMarkup = if (context.twinPages) generateTwinPagesMarkup(t) else ""
    val similarPagesMarkup = if (context.similarPages) generateSimilarPagesMarkup(t) else ""
    val adjacentPagesMarkup = if (isEmptyMarkup(context)) "" else generateAdjacentPagesMarkup(t)

    sm"""
       |== ${t("seeAlso")} == #See-Also-Generated.generated
       |$otherYearsMarkup$nearbyPlacesMarkup${context.schema}
       |
       |$backlinksMarkup
       |
       |$twinPagesMarkup
       |
       |$similarPagesMarkup
       |
       |[[Html(<div style="clear: both;"></div>)]]
       |$adjacentPagesMarkup
       |"""
  }

  private def hasTwinPages(name: String)(implicit wikiContext: ContextWikiPage, connection: Connection): Boolean =
    MacroTwinPages.twinSites(name).nonEmpty

  private def anonymousCanRead(siteSeq: Long, pageName: String)(implicit wikiContext: ContextWikiPage, connection: Connection): Boolean =
    PermissionLogic.anonymousCanRead(siteSeq, pageName)(connection, wikiContext.databaseHeldFirst)

  private def getMarkupSchema(name: String)(implicit wikiContext: ContextWikiPage, connection: Connection, site: Site) = {
    import models.tables.CalculatedSchemaOrg
    // Not the page itself. A block names its own page -- `name` above all, on 350 of aha00a.com's
    // 773 #!Schema pages -- and until 2026-12-24 every one of them listed `name of <itself>` here,
    // which the box at the top of the page already shows.
    val listSchemaOrg = CalculatedSchemaOrg.selectWhereValue(name).filter(s => s.page != name && s.and(wikiContext.pageCanSee))
    val mapClsList = listSchemaOrg.groupBy(_.cls)
    // A class or property that neither schema.org nor public/schema.org/custom.jsonld defines -- a
    // label copied from an infobox, as `Services` on aha00a.com's Microsoft -- has no schema: page,
    // and until 2026-12-19 was a link to a 404 here all the same (click-sweep's crawl of every
    // schema: page found two). It is a word, as the #!Schema box shows it
    // (InterpreterSchema.renderPropertyTitle). The other one found, `designer`, was given a page
    // the same day, in custom.jsonld.
    def term(t: String): String = if (logics.DefaultPageLogic.isDefined(s"schema:$t")) s"[schema:$t $t]" else WikiSnippet.asLiteralText(t)
    // A page that points here, read from here: by the name schema.org gives the property from this
    // end where it gives one, so the series a film says it `isPartOf` lists it as `hasPart <film>`.
    // Otherwise `director of <film>`, which reads well for a property that is a noun. Until
    // 2026-12-24 every line was the second kind, and the series read `isPartOf of <film>`.
    // A verb with no inverse (`isBasedOn`, `inLanguage`) still reads `of`: putting the page first
    // for those alone would put two word orders in one list, and the owner chose not to.
    def line(t: CalculatedSchemaOrg): String = logics.CalculatedSchemaOrg.inverseOf(t.prop) match {
      case Some(inverse) => s"${term(inverse)} ${WikiSnippet.pageLink(t.page)}"
      case None => s"${term(t.prop)} of ${WikiSnippet.pageLink(t.page)}"
    }
    mapClsList.keys.toSeq.sorted.map(k => {
      sm"""==== ${term(k)} ==== #${WikiSnippet.headingId(k)}-Generated.generated
         |${WikiSnippet.columns(mapClsList(k).map(line))}
         |"""
    }).mkString("\n")
  }


  private val saveForm = Form(tuple(
    "revision" -> number,
    "text" -> text,
    "comment" -> text,
    "minorEdit" -> optional(boolean),
    "recaptcha" -> default(text, ""),
    "lineStart" -> optional(number),
    "lineEnd" -> optional(number),
    "saveSenderId" -> optional(text),
    "pagePermissionMode" -> optional(text),
  ))

  def save(nameEncoded: String): Action[AnyContent] = Action.async { implicit request =>
    val name = PageNameUrl.decode(nameEncoded)
    // A POST that does not carry the save form is the caller's mistake, not the server's. It used
    // to be `.get` on the bound form, which threw and answered 500: bots posting junk to the front
    // page made that the most common 500 the application produced. See FormResults.
    saveForm.bindFromRequest().fold(
      withErrors => Future.successful(badForm(withErrors)),
      bound => saveBound(name, bound),
    )
  }

  private def saveBound(
    name: String,
    bound: (Int, String, String, Option[Boolean], String, Option[Int], Option[Int], Option[String], Option[String]),
  )(implicit request: Request[AnyContent]): Future[Result] = {
    val (revision, body, comment, minorEdit, recaptcha, partialLineStart, partialLineEnd, saveSenderId, pagePermissionModeRaw) = bound
    val isMinorEdit = minorEdit.getOrElse(false)
    val reCaptcha = applicationConf.AhaWiki.google.reCAPTCHA
    val remoteAddress = request.remoteAddressWithXRealIp

    def doSave() = {
      database.withConnection { implicit connection =>
        implicit val site: Site = SiteLogic.get(request.host)
        implicit val contextWikiPage: ContextWikiPage = ContextWikiPage(name).holding(connection)
        implicit val provider: RequestWrapper = contextWikiPage.requestWrapper
        val latestPage = Page.selectLastRevision(name)
        val (latestText, latestRevision, latestTime) = latestPage.map(w => (w.content, w.revision, w.dateTime)).getOrElse(("", 0, LocalDateTime.now()))
        val canManagePagePermission = isAdmin
        val pagePermissionMode = if (canManagePagePermission) {
          normalizePagePermissionMode(pagePermissionModeRaw, latestPage.isEmpty)
        } else {
          pagePermissionModeKeep
        }
        val willChangePagePermission = pagePermissionMode != pagePermissionModeKeep

        if (!WikiPermission().isWritable(name, pageExists = latestPage.isDefined)) {
          Forbidden("Permission denied.")
        } else if (revision != latestRevision) {
          Conflict("revision != latestRevision")
        } else {
          val mergedBodyEither = ((partialLineStart, partialLineEnd) match {
            case (Some(lineStart), Some(lineEnd)) =>
              mergePartialBody(latestText, body, lineStart, lineEnd)
            case (None, None) =>
              Right(body)
            case _ =>
              Left("partial line range mismatch")
          }).map(PageLogic.withoutControlCharacters)
          // HTML the page did not have, from someone the site's permissions do not name (RawHtml).
          lazy val refusal = mergedBodyEither.toOption.filter(_ != latestText)
            .flatMap(body => RawHtml.refusal(name, latestPage.map(_.content), body))
          mergedBodyEither match {
            case Left(error) =>
              BadRequest(error)
            case Right(mergedBody) if mergedBody == latestText && !willChangePagePermission =>
              BadRequest("body == latestText")
            case Right(_) if refusal.isDefined =>
              Forbidden(refusal.mkString)
            case Right(mergedBody) =>
              val now = LocalDateTime.now()
              val bodyChanged = mergedBody != latestText
              val nextRevision = if (bodyChanged) revision + 1 else revision
              if (bodyChanged) {
                PageLogic.insert(name, nextRevision, now, comment, isMinorEdit, mergedBody)
              }
              if (willChangePagePermission) {
                provider.getUser.flatMap { user =>
                  UserEmail.selectPrimaryEmailByUser(user.seq).orElse(user.loginEmail)
                }.filter(_.nonEmpty).foreach { actor =>
                  applyPagePermissionMode(name, pagePermissionMode, actor)
                }
              }

              val editorNickname = provider.getUser.map(_.nickname).getOrElse("Guest")
              val shouldNotifyTelegram = bodyChanged && Wiki.shouldNotifyTelegramForPageSave(isMinorEdit = isMinorEdit, viaApi = false)
              if (shouldNotifyTelegram) {
                if (latestPage.isEmpty)
                  telegramLogic.notifyPageCreated(request.host, name, editorNickname, comment, Config.Query.Telegram.chatId())
                else
                  telegramLogic.notifyPageEdited(request.host, name, nextRevision, editorNickname, comment, Config.Query.Telegram.chatId())
              }
              crossInstanceBus.publishPageUpdated(site.seq, name, nextRevision, editorNickname, now, saveSenderId)

              name match {
                case ".footer" => ahaWikiCache.Footer.invalidate()
                case _ => // do nothing
              }

              implicit val tupleDatabaseSite: (Database, Site) = (database, site)
              ahaWikiCache.PageMeta.SeqPageLatestSummary.invalidate()

              Ok("")
          }
        }
      }
    }

    // A web save carries a token whenever reCAPTCHA is on. The editor and Kanban ask Google for a
    // new one on every save (public/js/AhaWiki.ReCaptcha.js); API v1 saves use their own key and
    // do not come through here. Until 2026-09-13 an empty token skipped the check, so any client
    // could save unchecked by leaving the token out, and Kanban did: its page had none to send.
    if (!reCaptcha.enabled()) {
      Future {
        doSave()
      }
    } else if (recaptcha.trim.isEmpty) {
      logger.warn(s"reCAPTCHA token missing - host=${request.host}, name=$name, remote=$remoteAddress")
      Future.successful(Forbidden("reCAPTCHA token is required"))
    } else {
      wsClient.url("https://www.google.com/recaptcha/api/siteverify").post(Map(
        "secret" -> Seq(reCaptcha.secretKey()),
        "response" -> Seq(recaptcha),
        "remoteip" -> Seq(remoteAddress)
      )).map(response => {
        logger.info(response.body.replaceAll("""\s+""", " "))
        val json: JsValue = response.json
        if (!(json \ "success").as[Boolean]) {
          val errorCodes: Seq[String] = (json \ "error-codes").as[Seq[String]]
          logger.error(s"robot - ${errorCodes.mkString("\t")}")
          Forbidden("reCAPTCHA failed")
        } else {
          doSave()
        }
      })
    }
  }

  private def mergePartialBody(latestText: String, partialBody: String, lineStart: Int, lineEnd: Int): Either[String, String] = {
    if (lineStart <= 0 || lineEnd < lineStart) {
      Left("invalid partial line range")
    } else {
      val latestLines = latestText.split("""\r\n|\n""", -1).toVector
      if (lineEnd > latestLines.length + 1) {
        Left("partial line range out of bounds")
      } else {
        val partialLines = stripGeneratedSeeAlso(partialBody.split("""\r\n|\n""", -1).toVector)
        val mergedLines = latestLines.take(lineStart - 1) ++ partialLines ++ latestLines.drop(lineEnd - 1)
        Right(mergedLines.mkString("\n"))
      }
    }
  }

  private def stripGeneratedSeeAlso(lines: Vector[String]): Vector[String] = {
    val seeAlsoGeneratedLineIndex = lines.indexWhere(_.contains("#See-Also-Generated"))
    if (seeAlsoGeneratedLineIndex == -1) lines
    else lines.take(seeAlsoGeneratedLineIndex)
  }

  /**
   * Sets the rating a page holds, or takes it out when `ratingValue` is empty: the request behind
   * the button `PageRating.control` draws in a #!Query list and in the page's own Rating block.
   *
   * What it does to the text is `PageRating.rate`, and who may ask is `PageRating.mayRate`: one of
   * the site's admins, who may edit the page. The save is `saveBound`'s, over the revision read
   * here, so past that question it is a save from the editor in everything but where the text
   * came from: the same permission, reCAPTCHA, notification and history, and a 409 when the page
   * was saved in between, which the client answers by asking again. It is a minor edit.
   *
   * A rating that is the one the page has saves nothing and answers as a success. The answer is
   * the rating the page now holds, as it is written.
   */
  def rating(): Action[AnyContent] = Action.async { implicit request =>
    Form(tuple(
      "name" -> text,
      "ratingValue" -> text,
      "recaptcha" -> default(text, ""),
      "saveSenderId" -> optional(text),
    )).bindFromRequest().fold(
      withErrors => Future.successful(badForm(withErrors)),
      { case (name, input, recaptcha, saveSenderId) =>
        val read: Either[Result, (Page, PageRating.Rated)] = database.withConnection { implicit connection =>
          implicit val site: Site = SiteLogic.get(request.host)
          implicit val contextWikiPage: ContextWikiPage = ContextWikiPage(name).holding(connection)
          implicit val provider: RequestWrapper = contextWikiPage.requestWrapper
          // A page that is not there answers as one the caller may not rate: which it is, is not theirs to learn.
          Page.selectLastRevision(name).filter(_ => PageRating.mayRate(name)) match {
            case None => Left(Forbidden("Permission denied."))
            case Some(page) => PageRating.rate(page.content, input).left.map(reason => BadRequest(reason)).map(rated => (page, rated))
          }
        }
        read match {
          case Left(refusal) => Future.successful(refusal)
          case Right((page, rated)) =>
            val answer = Ok(Json.obj("ratingValue" -> rated.ratingValue))
            if (rated.text == page.content) {
              Future.successful(answer)
            } else {
              val comment = rated.ratingValue.map(value => s"Rating $value").getOrElse("Rating removed")
              saveBound(name, (page.revision.toInt, rated.text, comment, Some(true), recaptcha, None, None, saveSenderId, None))
                .map(saved => if (saved.header.status == OK) answer else saved)
            }
        }
      },
    )
  }

  def delete(): Action[AnyContent] = Action { implicit request => withForm(Form("name" -> text)) { name =>
    AfterCommit.withTransaction(database) { implicit after => implicit connection =>
      implicit val site: Site = SiteLogic.get(request.host)
      implicit val contextWikiPage: ContextWikiPage = ContextWikiPage(name).holding(connection)
      implicit val provider: RequestWrapper = contextWikiPage.requestWrapper
      Page.selectLastRevision(name) match {
        case Some(_) =>
          if (WikiPermission().isDeletable(name)) {
            trashPage(name)
          } else {
            Forbidden("")
          }
        case None =>
          Forbidden("")
      }
    }
  }}

  /** Keeps the page for a site admin to restore (PageTrashLogic). The caller has checked isDeletable. */
  private def trashPage(name: String)(implicit request: Request[AnyContent], connection: java.sql.Connection, site: Site, provider: RequestWrapper, after: AfterCommit): Result = {
    after.always(ahaWikiCache.PageMeta.SeqPageLatestSummary.invalidate()((database, site)))
    PageTrashLogic.trash(name, provider.getUser.map(_.seq), viaApi = false) match {
      case Left(failure) =>
        logger.error(s"Page delete failed: host=${request.host}, name=$name, $failure")
        throw new RuntimeException(failure.toString)
      case Right(_) =>
        val chatId = Config.Query.Telegram.chatId()
        after(telegramLogic.notifyPageDeleted(request.host, name, provider.getUser.map(_.nickname).getOrElse("Guest"), chatId))
        Ok("")
    }
  }

  def deleteLastRevision(): Action[AnyContent] = Action { implicit request => withForm(Form("name" -> text)) { name =>
    AfterCommit.withTransaction(database) { implicit after => implicit connection =>
      implicit val site: Site = SiteLogic.get(request.host)
      implicit val contextWikiPage: ContextWikiPage = ContextWikiPage(name).holding(connection)
      implicit val provider: RequestWrapper = contextWikiPage.requestWrapper
      // Denied before whether it is a page is asked, as in view.
      if (!WikiPermission().isReadable(name)) Forbidden("") else Page.selectLastRevision(name) match {
        case Some(page) if page.revision <= 1 && WikiPermission().isDeletable(name) =>
          // The only revision: deleting it deletes the page, so the page is kept like any other
          // deleted page. Before 2026-11-16 this path removed the row and left the attachments.
          trashPage(name)
        case Some(page) =>
          if (WikiPermission().isDeletable(name)) {
            after.always(ahaWikiCache.PageMeta.SeqPageLatestSummary.invalidate()((database, site)))
            Page.deleteSpecificRevisionWithRelatedData(name, page.revision)
            val chatId = Config.Query.Telegram.chatId()
            after {
              wikiActors.pageCalculation ! Calculate(site, name)
              telegramLogic.notifyLastRevisionDeleted(request.host, name, page.revision, provider.getUser.map(_.nickname).getOrElse("Guest"), chatId)
            }
            Ok("")
          } else {
            logger.warn(s"deleteLastRevision forbidden: host=${request.host}, name=$name, user=${provider.getUser.map(u => s"${u.nickname}(${u.loginEmail.getOrElse("no-email")})").getOrElse("anonymous")}, remote=${request.remoteAddress}")
            Forbidden("")
          }
        case None =>
          NotFound("")
      }
    }
  }}

  def rename(): Action[AnyContent] = Action { implicit request => withForm(Form(tuple("name" -> text, "newName" -> text, "rewriteLinks" -> optional(boolean)))) { case (name, newName, rewriteLinksAsked) =>
    val rewriteLinks = rewriteLinksAsked.contains(true)
    try AfterCommit.withTransaction(database) { implicit after => implicit connection =>
      implicit val site: Site = SiteLogic.get(request.host)
      implicit val contextWikiPage: ContextWikiPage = ContextWikiPage(name).holding(connection)
      implicit val provider: RequestWrapper = contextWikiPage.requestWrapper
      val permission = WikiPermission()
      // Denied before whether either is a page is asked, as in view: «already exists» was the
      // answer for a new name the caller may not read. So a page cannot be moved to a name its
      // mover may not read -- no answer to that would keep the name's page a secret.
      if (!permission.isReadable(name) || !permission.isReadable(newName)) Forbidden("") else (Page.selectLastRevision(name), Page.selectLastRevision(newName)) match {
        case (Some(_), None) =>
          if (!permission.isRenamable(name)) {
            Forbidden("")
          } else if (rewriteLinks && PageLogic.tooManyLinkTo(name)) {
            // The form does not offer it for such a page; this is for a form opened before the links came.
            BadRequest(s"More than ${LinkRename.MaxPages} pages link to this page: their links cannot be rewritten in one rename.")
          } else {
            val renamed = PageLogic.rename(name, newName, "redirect", viaApi = false, userApiKey = None, rewriteLinks = rewriteLinks)
            val chatId = Config.Query.Telegram.chatId()
            after(telegramLogic.notifyPageRenamed(request.host, name, newName, provider.getUser.map(_.nickname).getOrElse("Guest"), chatId))
            // Where the form goes next: the old name while a redirect answers there, as it always did, and
            // the new one when none was left. And the pages whose links stayed, for it to say so.
            Ok(Json.obj(
              "url" -> s"/w/${PageNameUrl.encode(if (renamed.redirect) name else newName)}",
              "left" -> renamed.left,
              "leftUnnamed" -> renamed.leftUnnamed,
              "openedToAnyone" -> renamed.openedToAnyone,
            ))
          }
        case (Some(_), Some(_)) => Conflict("")
        case _ => Forbidden("")
      }
    } catch {
      // As ApiV1.renamePage: nothing was renamed, and the form shows the message.
      case failed: logics.AttachmentLogic.MoveFailed => statusOf(failed)(failed.message)
    }
  }}


  def preview(): Action[AnyContent] = Action { implicit request => withForm(Form(tuple(
      "name" -> text,
      "text" -> text,
      "lineStart" -> optional(number),
      "lineEnd" -> optional(number)
    ))) { case (name, body, partialLineStart, partialLineEnd) =>
    database.withConnection { implicit connection =>
      implicit val site: Site = SiteLogic.get(request.host)
      val pageContext: ContextWikiPage = ContextWikiPage.preview(name).holding(connection)
      val part = for (lineStart <- partialLineStart; lineEnd <- partialLineEnd) yield (lineStart, lineEnd)
      val isPartialEditPreview = part.isDefined
      // A part of the page is drawn by itself, out of the block it may stand in, so of its HTML goes out
      // as written only what the page puts out with the part as it is now (RawHtml.PartOf).
      implicit val contextWikiPage: ContextWikiPage = part.fold(pageContext) { case (lineStart, lineEnd) =>
        pageContext.withRawHtml(new RawHtml.PartOf(
          Some(name).filter(pageContext.wikiPermission.isReadable(_)).flatMap(Page.selectLastRevision(_))
            .flatMap(saved => mergePartialBody(saved.content, body, lineStart, lineEnd).toOption)
            .fold(Seq.empty[(RawHtml.Kind, String)])(whole => RawHtml.written(whole)(pageContext))
        ))
      }
      val hasPaperContent = body.contains("#!Paper")
      val hasGanttContent = body.trim.toLowerCase.startsWith("#!gantt")
      val hasKanbanContent = body.trim.toLowerCase.startsWith("#!kanban")
      val additionalInfo = if (isPartialEditPreview || hasPaperContent) "" else getAhaMarkAdditionalInfo(name)
      val contentHtml = if (hasGanttContent || hasKanbanContent)
        Interpreters.toHtmlString(body) + Interpreters.toHtmlString(additionalInfo)
      else
        Interpreters.toHtmlString(body + additionalInfo)
      Ok(s"""<div class="wikiContent preview"><div class="limitWidth">$contentHtml</div></div>""")
    }
  }}

}
