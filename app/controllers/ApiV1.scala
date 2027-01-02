package controllers

import logics.wikis.PageNameUrl
import actors.ActorPageCalculator.Calculate
import anorm.SqlParser._
import anorm._
import com.aha00a.commons.utils.SqlLikeUtil
import com.aha00a.play.Implicits.RichRequest
import com.aha00a.play.AnormSqlParser.{localDateTime, optionLong, optionStr}
import io.circe.Json
import io.circe.syntax._
import logics.AfterCommit
import logics.AhaWikiCache
import logics.ApplicationConf
import logics.PageTrashLogic
import logics.CrossInstanceBus
import logics.SessionLogic
import logics.SearchSnippet
import logics.SiteLogic
import logics.wikis.PageLogic
import logics.wikis.RawHtml
import logics.wikis.RenderLimit
import logics.wikis.RenderingMode
import logics.wikis.WikiPermission
import models.ContextWikiPage
import models.PageContent
import models.RequestWrapper
import models.WikiActors
import models.tables.Page
import models.tables.Site
import models.tables.User
import models.tables.UserApiKey
import play.api.Logging
import play.api.db.Database
import play.api.mvc._

import java.net.URLDecoder
import java.security.MessageDigest
import java.time.LocalDateTime
import javax.inject._
import scala.util.Try

class ApiV1 @Inject()(
  implicit val
  controllerComponents: ControllerComponents,
  database: Database,
  wikiActors: WikiActors,
  applicationConf: ApplicationConf,
  ahaWikiCache: AhaWikiCache,
  crossInstanceBus: CrossInstanceBus,
) extends BaseController with JsonResults with Logging {

  private def decodePageName(nameEncoded: String): String =
    PageNameUrl.decode(nameEncoded)

  private def sha256Hex(text: String): String =
    MessageDigest.getInstance("SHA-256")
      .digest(text.getBytes("UTF-8"))
      .map(byte => f"${byte & 0xff}%02x")
      .mkString

  private def unauthorized: Result =
    JsonError(Unauthorized, "API key is required or invalid.")

  /**
   * The caller sent a revision that is no longer the latest one.
   *
   * This carries `latestRevision` alongside the message so the caller can re-read and
   * retry, which is why it does not go through JsonError.
   */
  private def revisionConflict(latestRevision: Long): Result =
    JsonResult(Conflict, Json.obj(
      "error" -> Json.fromString("revision != latestRevision"),
      "latestRevision" -> Json.fromLong(latestRevision),
    ))

  private def withApiUser(request: RequestHeader)(f: User.SessionUser => Result): Result =
    SessionLogic.getApiKeyUser(request)(database).map(f).getOrElse(unauthorized)

  private def withApiUserAndKey(request: RequestHeader)(f: (User.SessionUser, UserApiKey) => Result): Result =
    SessionLogic.getApiKeyWithUser(request)(database).map { case (apiKey, user) => f(user, apiKey) }.getOrElse(unauthorized)

  private def pageMetadataJson(page: Page, userApiKeyName: Option[String]): Json =
    Json.obj(
      "name" -> Json.fromString(page.name),
      "revision" -> Json.fromLong(page.revision),
      "dateTime" -> Json.fromString(page.dateTime.toString),
      "isMinorEdit" -> Json.fromBoolean(page.isMinorEdit),
      "viaApi" -> Json.fromBoolean(page.viaApi),
      "userApiKeyName" -> userApiKeyName.map(Json.fromString).getOrElse(Json.Null),
      "size" -> Json.fromInt(page.content.length),
      "contentHash" -> Json.fromString("sha256:" + sha256Hex(page.content)),
    )

  private def selectLatestPages(prefix: String, limit: Int)(implicit connection: java.sql.Connection, site: Site): Seq[Page] = {
    val prefixTrimmed = prefix.trim
    val prefixLike = SqlLikeUtil.startingWith(prefixTrimmed)
    val boundedLimit = limit.max(1).min(5000)
    SQL"""
      SELECT P.name, P.revision, P.dateTime, U.nickname AS nickname, P.`user` AS `user`, P.remoteAddress, P.comment, P.isMinorEdit, P.content, P.viaApi, P.userApiKey
      FROM Page P
      LEFT JOIN User U ON U.seq = P.user
      INNER JOIN (
        SELECT site, name, MAX(revision) AS revision
        FROM Page
        WHERE site = ${site.seq}
        GROUP BY site, name
      ) Latest
        ON Latest.site = P.site
        AND Latest.name = P.name
        AND Latest.revision = P.revision
      WHERE P.site = ${site.seq}
        AND ($prefixTrimmed = '' OR P.name LIKE $prefixLike)
      ORDER BY P.name ASC
      LIMIT $boundedLimit
    """.as((str("name") ~ long("revision") ~ localDateTime("dateTime") ~ get[Option[String]]("nickname") ~ optionLong("user") ~ str("remoteAddress") ~ str("comment") ~ bool("isMinorEdit") ~ str("content") ~ bool("viaApi") ~ optionLong("userApiKey")).map {
      // userApiKey has to be read here: Page defaults it to None, and until 2026-09-10 this
      // query left it out, so the list answered userApiKeyName: null for every page while the
      // single-page endpoint named the key.
      case name ~ revision ~ dateTime ~ nickname ~ user ~ remoteAddress ~ comment ~ isMinorEdit ~ content ~ viaApi ~ userApiKey =>
        Page(name, revision, dateTime, nickname, user, remoteAddress, comment, isMinorEdit, content, viaApi, userApiKey)
    }.*)
  }

  def listPages(prefix: String, limit: Int): Action[AnyContent] = Action { implicit request =>
    withApiUser(request) { user =>
      database.withConnection { implicit connection =>
        implicit val site: Site = SiteLogic.get(request.host)
        implicit val requestWrapper: RequestWrapper = RequestWrapper.forUser(user)
        implicit val contextWikiPage: ContextWikiPage = new ContextWikiPage(Seq(""), RenderingMode.Normal).holding(connection)
        val wikiPermission = WikiPermission()

        val readablePages = selectLatestPages(prefix, limit)
          .filter(page => wikiPermission.isReadable(page.name))
        val keyNames = UserApiKey.selectNamesBySeqs(readablePages.flatMap(_.userApiKey))
        val pages = readablePages.map(page => pageMetadataJson(page, page.userApiKey.flatMap(keyNames.get)))

        Ok(Json.obj("pages" -> Json.fromValues(pages)))
      }
    }
  }

  /**
   * A #!Query's answer as data, since 2026-12-21: `q` is the block's text -- its classes on the
   * first line, `#!Query` before them or not, then its `where` / `show` / `sort` / `group` / `limit`
   * lines, tab-separated -- and the answer is the pages it lists, of those the key's user may read,
   * each with the values the query named. The same answer a block draws (InterpreterQuery.answer),
   * a class standing for those under it as it does there, so an agent need not read a table off a
   * page to ask «the Korean films rated 8 or more».
   */
  def query(q: String): Action[AnyContent] = Action { implicit request =>
    withApiUser(request) { user =>
      if (q.trim.isEmpty) {
        JsonError(BadRequest, "q is required: a #!Query block's text, its classes on the first line.")
      } else {
        logics.wikis.interpreters.InterpreterQuery.specOf(q.replace("\r\n", "\n")) match {
          case Left(error) => JsonError(BadRequest, error)
          case Right(spec) =>
            database.withConnection { implicit connection =>
              implicit val site: Site = SiteLogic.get(request.host)
              implicit val requestWrapper: RequestWrapper = RequestWrapper.forUser(user)
              implicit val contextWikiPage: ContextWikiPage = new ContextWikiPage(Seq(""), RenderingMode.Normal).holding(connection)
              RenderLimit.within {
                val result = logics.wikis.interpreters.InterpreterQuery.answer(spec)
                Ok(Json.obj(
                  "total" -> Json.fromInt(result.total),
                  "show" -> Json.fromValues(spec.show.map(Json.fromString)),
                  "pages" -> Json.fromValues(result.rows.map(row => Json.obj(
                    "name" -> Json.fromString(row.page),
                    "values" -> Json.fromFields(row.values.toSeq.sortBy(_._1).map { case (prop, values) => prop -> Json.fromValues(values.map(Json.fromString)) }),
                  ))),
                ))
              }(reason => JsonError(BadRequest, s"The query is too much to answer - $reason."))
            }
        }
      }
    }
  }

  /**
   * Pages whose name or text contains `q`, newest first, each with the words around the hit.
   *
   * The same query as the search page, and the same readability filter, so what an API key sees is
   * what that user would see searching in a browser. `limit` is cut at 100: this is for finding the
   * page to open, not for exporting the wiki, and `/api/v1/pages` already lists by prefix.
   */
  def search(q: String, limit: Int): Action[AnyContent] = Action { implicit request =>
    withApiUser(request) { user =>
      if (q.trim.isEmpty) {
        JsonError(BadRequest, "q is required.")
      } else {
        database.withConnection { implicit connection =>
          implicit val site: Site = SiteLogic.get(request.host)
          implicit val requestWrapper: RequestWrapper = RequestWrapper.forUser(user)
          implicit val contextWikiPage: ContextWikiPage = new ContextWikiPage(Seq(""), RenderingMode.Normal).holding(connection)
          val wikiPermission = WikiPermission()
          val bounded = limit.max(1).min(100)

          val (readable, truncated) = logics.wikis.ReadablePages.search(Page.pageSearch(q.trim, _), bounded, wikiPermission.isReadable)

          Ok(Json.obj(
            "q" -> Json.fromString(q.trim),
            "truncated" -> Json.fromBoolean(truncated),
            "pages" -> Json.fromValues(RenderLimit.whole(readable.map(r => Json.obj(
              "name" -> Json.fromString(r.name),
              "dateTime" -> Json.fromString(r.dateTime.toString),
              "snippet" -> Json.fromString(SearchSnippet.of(r.content, q)),
            )))),
          ))
        }
      }
    }
  }

  def pageMetadata(): Action[AnyContent] = Action { implicit request =>
    withApiUser(request) { user =>
      request.body.asJson match {
        case None =>
          JsonError(BadRequest, "JSON body is required.")
        case Some(body) =>
          val names = (body \ "names").asOpt[Seq[String]].getOrElse(Seq.empty).map(_.trim).filter(_.nonEmpty).distinct.take(500)
          database.withConnection { implicit connection =>
            implicit val site: Site = SiteLogic.get(request.host)
            implicit val requestWrapper: RequestWrapper = RequestWrapper.forUser(user)
            implicit val contextWikiPage: ContextWikiPage = new ContextWikiPage(Seq(""), RenderingMode.Normal).holding(connection)
            val wikiPermission = WikiPermission()
            val pages = if (names.isEmpty) Seq.empty else Page.selectLastRevision(names)
            val pageByName = pages.map(page => page.name -> page).toMap
            val readablePages = names.flatMap(name => pageByName.get(name))
              .filter(page => wikiPermission.isReadable(page.name))
            val readableNames = readablePages.map(_.name).toSet
            val existingNames = pages.map(_.name).toSet
            val forbiddenNames = names.filter(name => existingNames.contains(name) && !readableNames.contains(name))
            val missingNames = names.filterNot(existingNames.contains)
            val keyNames = UserApiKey.selectNamesBySeqs(readablePages.flatMap(_.userApiKey))

            Ok(Json.obj(
              "pages" -> Json.fromValues(readablePages.map(page => pageMetadataJson(page, page.userApiKey.flatMap(keyNames.get)))),
              "missing" -> missingNames.asJson,
              "forbidden" -> forbiddenNames.asJson,
            ))
          }
      }
    }
  }

  def changes(name: String, prefix: String, since: String, afterRevision: Long, includeMinorEdit: Int, includeViaApi: Int, limit: Int): Action[AnyContent] = Action { implicit request =>
    withApiUser(request) { user =>
      database.withConnection { implicit connection =>
        implicit val site: Site = SiteLogic.get(request.host)
        implicit val requestWrapper: RequestWrapper = RequestWrapper.forUser(user)
        implicit val contextWikiPage: ContextWikiPage = new ContextWikiPage(Seq(""), RenderingMode.Normal).holding(connection)
        val wikiPermission = WikiPermission()
        val nameTrimmed = name.trim
        val prefixTrimmed = prefix.trim
        val prefixLike = SqlLikeUtil.startingWith(prefixTrimmed)
        val sinceOptEither: Either[Throwable, Option[LocalDateTime]] =
          if (since.trim.isEmpty) Right(None) else Try(LocalDateTime.parse(since.trim)).toEither.map(Some(_))
        if (sinceOptEither.isLeft) {
          JsonError(BadRequest, "since must be an ISO-8601 local date-time.")
        } else if (afterRevision > 0 && nameTrimmed.isEmpty) {
          JsonError(BadRequest, "afterRevision requires name because revisions are page-local.")
        } else {
          val sinceOpt = sinceOptEither.toOption.flatten
          val sinceValue = sinceOpt.getOrElse(LocalDateTime.of(1970, 1, 1, 0, 0))
          val boundedLimit = limit.max(1).min(1000)
          val batchSize = boundedLimit.max(100).min(1000)

          case class ChangeSourceRow(name: String, revision: Long, dateTime: LocalDateTime, comment: String, isMinorEdit: Boolean, viaApi: Boolean, userApiKeyName: Option[String])

          // Ordered the same way as Api.change, for the same key -- see the note there.
          def selectRows(offset: Int): List[ChangeSourceRow] =
            SQL"""
              SELECT P.name, P.revision, P.dateTime, P.comment, P.isMinorEdit, P.viaApi, AK.name AS userApiKeyName
              FROM Page P
              LEFT JOIN UserApiKey AK ON AK.seq = P.userApiKey
              WHERE P.site = ${site.seq}
                AND ($nameTrimmed = '' OR P.name = $nameTrimmed)
                AND ($prefixTrimmed = '' OR P.name LIKE $prefixLike)
                AND (${sinceOpt.isEmpty} OR P.dateTime >= $sinceValue)
                AND ($afterRevision <= 0 OR P.revision > $afterRevision)
                AND (${includeMinorEdit == 1} OR P.isMinorEdit = false)
                AND (${includeViaApi == 1} OR P.viaApi = false)
              ORDER BY P.dateTime DESC, P.revision DESC, P.name DESC
              LIMIT $batchSize OFFSET $offset
            """.as((str("name") ~ long("revision") ~ localDateTime("dateTime") ~ str("comment") ~ bool("isMinorEdit") ~ bool("viaApi") ~ optionStr("userApiKeyName")).map {
              case name ~ revision ~ dateTime ~ comment ~ isMinorEdit ~ viaApi ~ userApiKeyName =>
                ChangeSourceRow(name, revision, dateTime, comment, isMinorEdit, viaApi, userApiKeyName)
            }.*)

          val rows = logics.wikis.ReadablePages.collect[ChangeSourceRow](selectRows, batchSize, boundedLimit, _.name, wikiPermission.isReadable).map { row =>
            Json.obj(
              "name" -> Json.fromString(row.name),
              "revision" -> Json.fromLong(row.revision),
              "dateTime" -> Json.fromString(row.dateTime.toString),
              "comment" -> Json.fromString(row.comment),
              "isMinorEdit" -> Json.fromBoolean(row.isMinorEdit),
              "viaApi" -> Json.fromBoolean(row.viaApi),
              "userApiKeyName" -> row.userApiKeyName.map(Json.fromString).getOrElse(Json.Null),
            )
          }

          Ok(Json.obj("changes" -> Json.fromValues(rows)))
        }
      }
    }
  }

  /**
   * A page's text and revision: the latest, or with `revision` the one of that number.
   *
   * An old revision could not be read through the API until 2027-01-02, only in the browser
   * (`?revision=`), which a key does not open. An agent that had taken rows out of a table could
   * not get them back, nor say when a value was written: `revisions` lists a page's, and this
   * reads one of them.
   *
   * Who may read an old revision is who may read the page now, as Wiki.view has it. Its answer says
   * `latestRevision` too: a save wants the latest, and one sent with an old revision's number is
   * refused as any save over a changed page is.
   */
  def getPage(nameEncoded: String, revision: Int): Action[AnyContent] = Action { implicit request =>
    withApiUser(request) { user =>
      val name = decodePageName(nameEncoded)
      database.withConnection { implicit connection =>
        implicit val site: Site = SiteLogic.get(request.host)
        implicit val requestWrapper: RequestWrapper = RequestWrapper.forUser(user)
        implicit val contextWikiPage: ContextWikiPage = new ContextWikiPage(Seq(name), RenderingMode.Normal).holding(connection)

        // A name the key's owner may not read is denied before whether it is a page is asked, here
        // and in delete and rename, as in Wiki.view. Until 2026-12-01 a missing name was 404 and a
        // closed page 403, and anyone with a Google account can make a key.
        if (!WikiPermission().isReadable(name)) JsonError(Forbidden, "Permission denied.")
        else if (revision < 0) JsonError(BadRequest, "revision must be a revision's number, or 0 for the latest.")
        else Page.selectLastRevision(name) match {
          case None =>
            JsonError(NotFound, "Page not found.")
          case Some(latest) =>
            val asked = if (revision == 0 || revision == latest.revision) Some(latest) else Page.selectSpecificRevision(name, revision)
            asked match {
              case None =>
                JsonError(NotFound, s"Revision not found. The latest is ${latest.revision}.")
              case Some(page) =>
                val userApiKeyName = page.userApiKey.flatMap(seq => UserApiKey.selectNamesBySeqs(Seq(seq)).get(seq))
                Ok(Json.obj(
                  "name" -> Json.fromString(page.name),
                  "revision" -> Json.fromLong(page.revision),
                  "content" -> Json.fromString(page.content),
                  "dateTime" -> Json.fromString(page.dateTime.toString),
                  "comment" -> Json.fromString(page.comment),
                  "isMinorEdit" -> Json.fromBoolean(page.isMinorEdit),
                  "viaApi" -> Json.fromBoolean(page.viaApi),
                  "userApiKeyName" -> userApiKeyName.map(Json.fromString).getOrElse(Json.Null),
                  "contentHash" -> Json.fromString("sha256:" + sha256Hex(page.content)),
                ).deepMerge(
                  // Only for a revision that was asked for: it is what tells its answer from the latest's.
                  if (revision == 0) Json.obj() else Json.obj("latestRevision" -> Json.fromLong(latest.revision))
                ))
            }
        }
      }
    }
  }

  /**
   * A page's revisions, newest first: the number of each, when it was saved, by whom, and the comment
   * it was saved with. What the page's History screen lists, without the addresses.
   *
   * `/api/v1/changes?name=` answered this already, and is not an address anyone would guess: it is
   * the site's recent changes with a filter. The owner said of the first day's addresses that they
   * were not RESTful, and this is what came of it, 2027-01-02. A page's name is the rest of the
   * path, since a name may hold a `/`, so nothing can stand after it; what is asked of a page is
   * named before it, as `backlinks/` is. One revision is the page itself at that number, and stays
   * `page/<name>?revision=N` (getPage), as the browser has it.
   *
   * `limit` at the most 1000, and `beforeRevision` for the ones before a number: the last one of an
   * answer, to go on from. The answer says `latestRevision` whichever part of the list it is.
   */
  def revisions(nameEncoded: String, beforeRevision: Long, limit: Int): Action[AnyContent] = Action { implicit request =>
    withApiUser(request) { user =>
      val name = decodePageName(nameEncoded)
      database.withConnection { implicit connection =>
        implicit val site: Site = SiteLogic.get(request.host)
        implicit val requestWrapper: RequestWrapper = RequestWrapper.forUser(user)
        implicit val contextWikiPage: ContextWikiPage = new ContextWikiPage(Seq(name), RenderingMode.Normal).holding(connection)

        if (!WikiPermission().isReadable(name)) JsonError(Forbidden, "Permission denied.")
        else if (beforeRevision < 0) JsonError(BadRequest, "beforeRevision must be a revision's number, or 0 for none.")
        else Page.selectHistory(name) match {
          case Nil =>
            JsonError(NotFound, "Page not found.")
          case history =>
            val listed = history.filter(row => beforeRevision == 0 || row.revision < beforeRevision).take(limit.max(1).min(1000))
            Ok(Json.obj(
              "name" -> Json.fromString(name),
              "latestRevision" -> Json.fromLong(history.head.revision),
              "revisions" -> Json.fromValues(listed.map(row => Json.obj(
                "revision" -> Json.fromLong(row.revision),
                "dateTime" -> Json.fromString(row.dateTime.toString),
                "nickname" -> row.nickname.map(Json.fromString).getOrElse(Json.Null),
                "comment" -> Json.fromString(row.comment),
                "isMinorEdit" -> Json.fromBoolean(row.isMinorEdit),
                "viaApi" -> Json.fromBoolean(row.viaApi),
                "userApiKeyName" -> row.userApiKeyName.map(Json.fromString).getOrElse(Json.Null),
              ))),
            ))
        }
      }
    }
  }

  /**
   * The pages that link to `name`, as far as the reader may read them: what `[[Backlinks]]` shows,
   * as JSON. A page that does not exist is still answered, because that is when the question
   * matters -- before deleting a page, or to find who still links to one that is gone.
   *
   * It reads CalculatedLink, which the page calculation writes after a save returns, so a link
   * saved a moment ago may not be there yet (wiki page Dev Page, «Calculation»).
   */
  def backlinks(nameEncoded: String): Action[AnyContent] = Action { implicit request =>
    withApiUser(request) { user =>
      val name = decodePageName(nameEncoded)
      database.withConnection { implicit connection =>
        implicit val site: Site = SiteLogic.get(request.host)
        implicit val requestWrapper: RequestWrapper = RequestWrapper.forUser(user)
        implicit val contextWikiPage: ContextWikiPage = new ContextWikiPage(Seq(name), RenderingMode.Normal).holding(connection)
        val wikiPermission = WikiPermission()

        if (!wikiPermission.isReadable(name)) {
          JsonError(Forbidden, "Permission denied.")
        } else {
          val sources = models.tables.CalculatedLink.selectDst(name)
            .map(_.src)
            .filter(src => src != name && wikiPermission.isReadable(src))
            .distinct
            .sorted
          Ok(Json.obj(
            "name" -> Json.fromString(name),
            "backlinks" -> Json.fromValues(sources.map(src => Json.obj("name" -> Json.fromString(src)))),
          ))
        }
      }
    }
  }

  def savePage(nameEncoded: String): Action[AnyContent] = Action { implicit request =>
    withApiUserAndKey(request) { (user, apiKey) =>
      request.body.asJson match {
        case None =>
          JsonError(BadRequest, "JSON body is required.")
        case Some(body) =>
          val name = decodePageName(nameEncoded)
          val revisionOpt = (body \ "revision").asOpt[Long]
          val textOpt = (body \ "text").asOpt[String].map(PageLogic.withoutControlCharacters)
          val comment = (body \ "comment").asOpt[String].getOrElse("")
          val isMinorEdit = (body \ "minorEdit").asOpt[Boolean].getOrElse(false)

          (revisionOpt, textOpt) match {
            case (None, _) =>
              JsonError(BadRequest, "revision is required.")
            case (_, None) =>
              JsonError(BadRequest, "text is required.")
            case (Some(revision), Some(text)) =>
              database.withConnection { implicit connection =>
                implicit val site: Site = SiteLogic.get(request.host)
                implicit val requestWrapper: RequestWrapper = RequestWrapper.forUser(user)
                implicit val contextWikiPage: ContextWikiPage = new ContextWikiPage(Seq(name), RenderingMode.Normal).holding(connection)

                val latestPage = Page.selectLastRevision(name)
                val (latestText, latestRevision) = latestPage.map(page => (page.content, page.revision)).getOrElse(("", 0L))
                // HTML the page did not have, from someone the site's permissions do not name (RawHtml).
                lazy val refusal = RawHtml.refusal(name, latestPage.map(_.content), text)
                if (!WikiPermission().isWritable(name, pageExists = latestPage.isDefined)) {
                  JsonError(Forbidden, "Permission denied.")
                } else if (revision != latestRevision) {
                  revisionConflict(latestRevision)
                } else if (text == latestText) {
                  JsonError(BadRequest, "text == latestText")
                } else if (refusal.isDefined) {
                  JsonError(Forbidden, refusal.mkString)
                } else {
                  val now = LocalDateTime.now()
                  val nextRevision = latestRevision + 1
                  PageLogic.insert(name, nextRevision, now, comment, isMinorEdit, text, viaApi = true, userApiKey = Some(apiKey.seq))
                  // A watcher has the page open in a browser and gets the refresh toast, exactly
                  // as for a web save. There is no saveSenderId to skip: the saver here is a
                  // script, not one of the browsers on the page.
                  crossInstanceBus.publishPageUpdated(site.seq, name, nextRevision, user.nickname, now, None)
                  name match {
                    case ".footer" => ahaWikiCache.Footer.invalidate()
                    case _ => // do nothing
                  }
                  implicit val tupleDatabaseSite: (Database, Site) = (database, site)
                  ahaWikiCache.PageMeta.SeqPageLatestSummary.invalidate()
                  Ok(Json.obj(
                    "name" -> Json.fromString(name),
                    "revision" -> Json.fromLong(nextRevision),
                    "dateTime" -> Json.fromString(now.toString),
                  ))
                }
              }
          }
      }
    }
  }

  def renamePage(): Action[AnyContent] = Action { implicit request =>
    withApiUserAndKey(request) { (user, apiKey) =>
      request.body.asJson match {
        case None =>
          JsonError(BadRequest, "JSON body is required.")
        case Some(body) =>
          val name = (body \ "name").asOpt[String].getOrElse("").trim
          val newName = (body \ "newName").asOpt[String].getOrElse("").trim
          val revisionOpt = (body \ "revision").asOpt[Long]
          val comment = (body \ "comment").asOpt[String].filter(_.trim.nonEmpty).getOrElse(s"rename to $newName")
          val rewriteLinks = (body \ "rewriteLinks").asOpt[Boolean].getOrElse(false)

          if (name.isEmpty || newName.isEmpty) {
            JsonError(BadRequest, "name and newName are required.")
          } else try {
            AfterCommit.withTransaction(database) { implicit after => implicit connection =>
              implicit val site: Site = SiteLogic.get(request.host)
              implicit val requestWrapper: RequestWrapper = RequestWrapper.forUser(user)
              implicit val contextWikiPage: ContextWikiPage = new ContextWikiPage(Seq(name), RenderingMode.Normal).holding(connection)

              val permission = WikiPermission()
              (Page.selectLastRevision(name), Page.selectLastRevision(newName), revisionOpt) match {
                case (_, _, None) =>
                  JsonError(BadRequest, "revision is required.")
                // Both names, before either is looked up (see getPage). «Target page already
                // exists» was the answer for a new name the caller may not read.
                case _ if !permission.isReadable(name) || !permission.isReadable(newName) =>
                  JsonError(Forbidden, "Permission denied.")
                case (None, _, _) =>
                  JsonError(NotFound, "Page not found.")
                case (Some(page), _, Some(revision)) if revision != page.revision =>
                  revisionConflict(page.revision)
                case (Some(_), Some(_), _) =>
                  JsonError(Conflict, "Target page already exists.")
                case (Some(page), None, Some(_)) if !permission.isRenamable(name) =>
                  JsonError(Forbidden, "Permission denied.")
                case (Some(_), None, Some(_)) if rewriteLinks && PageLogic.tooManyLinkTo(name) =>
                  JsonError(BadRequest, s"More than ${logics.wikis.LinkRename.MaxPages} pages link to this page: their links cannot be rewritten in one rename.")
                case (Some(_), None, Some(_)) =>
                  val renamed = PageLogic.rename(name, newName, comment, viaApi = true, userApiKey = Some(apiKey.seq), rewriteLinks = rewriteLinks)
                  Ok(Json.obj(
                    "name" -> Json.fromString(name),
                    "newName" -> Json.fromString(newName),
                    // The page's revision now: one more when its heading or its links to itself were rewritten.
                    "revision" -> Json.fromLong(renamed.revision),
                  ).deepMerge(
                    if (renamed.redirect) Json.obj("redirectRevision" -> Json.fromLong(1)) else Json.obj()
                  ).deepMerge(
                    // Who may read the page: the rules written for its own name came with it, and only
                    // when it left a rule for a shape of name is it anyone's to read where it was not.
                    if (renamed.rules > 0) Json.obj("permissionRules" -> Json.fromInt(renamed.rules)) else Json.obj()
                  ).deepMerge(
                    if (renamed.openedToAnyone) Json.obj("openedToAnyone" -> Json.fromBoolean(true)) else Json.obj()
                  ).deepMerge(
                    if (renamed.attachments > 0) Json.obj("attachments" -> Json.fromInt(renamed.attachments)) else Json.obj()
                  ).deepMerge(if (!rewriteLinks) Json.obj() else Json.obj(
                    "redirect" -> Json.fromBoolean(renamed.redirect),
                    "rewritten" -> Json.fromValues(renamed.rewritten.map(page => Json.obj(
                      "name" -> Json.fromString(page.name),
                      "revision" -> Json.fromLong(page.revision),
                      "links" -> Json.fromInt(page.links),
                      "values" -> Json.fromInt(page.values),
                      "rows" -> Json.fromInt(page.rows),
                    ))),
                    "left" -> Json.fromValues(renamed.left.map(Json.fromString)),
                    "leftUnnamed" -> Json.fromInt(renamed.leftUnnamed),
                  )))
              }
            }
          } catch {
            // Rolled back by then, and the copies made of its files deleted (AttachmentLogic.moveWithPage).
            case failed: logics.AttachmentLogic.MoveFailed => JsonError(statusOf(failed), failed.message)
          }
      }
    }
  }

  def deletePage(nameEncoded: String): Action[AnyContent] = Action { implicit request =>
    withApiUser(request) { user =>
      request.body.asJson match {
        case None =>
          JsonError(BadRequest, "JSON body is required.")
        case Some(body) =>
          val name = decodePageName(nameEncoded)
          val revisionOpt = (body \ "revision").asOpt[Long]
          val confirm = (body \ "confirm").asOpt[Boolean].getOrElse(false)

          if (!confirm) {
            JsonError(BadRequest, "confirm must be true.")
          } else {
            AfterCommit.withTransaction(database) { implicit after => implicit connection =>
              implicit val site: Site = SiteLogic.get(request.host)
              implicit val requestWrapper: RequestWrapper = RequestWrapper.forUser(user)
              implicit val contextWikiPage: ContextWikiPage = new ContextWikiPage(Seq(name), RenderingMode.Normal).holding(connection)

              (Page.selectLastRevision(name), revisionOpt) match {
                case (_, None) =>
                  JsonError(BadRequest, "revision is required.")
                // Before whether it is a page, and before its revision: see getPage. A wrong
                // revision answered with the right one, to a caller who may not read the page.
                case _ if !WikiPermission().isReadable(name) =>
                  JsonError(Forbidden, "Permission denied.")
                case (None, _) =>
                  JsonError(NotFound, "Page not found.")
                case (Some(page), Some(revision)) if revision != page.revision =>
                  revisionConflict(page.revision)
                case (Some(_), Some(_)) if !WikiPermission().isDeletable(name) =>
                  JsonError(Forbidden, "Permission denied.")
                case (Some(page), Some(_)) =>
                  after.always(ahaWikiCache.PageMeta.SeqPageLatestSummary.invalidate()((database, site)))
                  PageTrashLogic.trash(name, Some(user.seq), viaApi = true) match {
                    case Left(failure) =>
                      logger.error(s"API page delete failed: host=${request.host}, name=$name, $failure")
                      JsonError(InternalServerError, "Attachment delete failed.")
                    case Right(_) =>
                      after(wikiActors.pageCalculation ! Calculate(site, name))

                      Ok(Json.obj(
                        "ok" -> Json.fromBoolean(true),
                        "name" -> Json.fromString(name),
                        "deletedRevision" -> Json.fromLong(page.revision),
                      ))
                  }
              }
            }
          }
      }
    }
  }
}
