package controllers

import io.circe.Json
import logics.AfterCommit
import logics.TelegramLogic
import logics.UserNicknameChangeLogic
import models.tables.User
import models.tables.UserNicknameChangeRequest
import models.tables.UserNicknameHistory
import play.api.db.Database
import play.api.mvc._

import javax.inject._

/**
 * Nickname change requests, from both ends: a user asking, and an admin answering. The request and
 * the answer both go to the administrator's Telegram: until 2026-12-27 nothing said that somebody
 * had asked, and the first request waited six weeks to be seen.
 *
 * Nothing here reads the nickname out of the session. The session's copy is a display
 * snapshot signed into a cookie on some other device a week ago, and this is the one place
 * where being a week behind would change the outcome — so the current name always comes from
 * `User`. Identity still comes from the session, but as `seq`.
 */
class ApiUserNickname @Inject()(
  implicit val
  controllerComponents: ControllerComponents,
  database: Database,
  telegramLogic: TelegramLogic,
) extends BaseController with JsonResults with AdminAuth {

  private def requestJson(row: UserNicknameChangeRequest, user: Option[User] = None): Json = Json.obj(
    "seq" -> Json.fromLong(row.seq),
    "user" -> Json.fromLong(row.user),
    "userNickname" -> user.map(u => Json.fromString(u.nickname)).getOrElse(Json.Null),
    "requestedNickname" -> Json.fromString(row.requestedNickname),
    "status" -> Json.fromString(row.status),
    "rejectReason" -> row.rejectReason.map(Json.fromString).getOrElse(Json.Null),
    "dateInserted" -> Json.fromString(row.dateInserted.toString),
    "dateReviewed" -> row.dateReviewed.map(v => Json.fromString(v.toString)).getOrElse(Json.Null),
  )

  def accountNicknameRequests: Action[AnyContent] = Action { implicit request =>
    withLoginUser { sessionUser =>
      database.withConnection { implicit connection =>
        Ok(Json.obj(
          // The name as it is now, not as the cookie remembers it.
          "currentNickname" -> User.selectBySeq(sessionUser.seq).map(u => Json.fromString(u.nickname)).getOrElse(Json.Null),
          "pending" -> UserNicknameChangeRequest.selectPendingByUser(sessionUser.seq).map(requestJson(_)).getOrElse(Json.Null),
          "recent" -> Json.fromValues(
            UserNicknameChangeRequest.selectByUser(sessionUser.seq, UserNicknameChangeLogic.RecentRequestsPerUser).map(requestJson(_))
          ),
        ))
      }
    }
  }

  def accountRequestNickname: Action[AnyContent] = Action { implicit request =>
    withLoginUser { sessionUser =>
      AfterCommit.withTransaction(database) { after => implicit connection =>
        UserNicknameChangeLogic.request(sessionUser.seq, bodyField("nickname").getOrElse("")) match {
          case Left(error) => JsonError(BadRequest, error.message)
          case Right(row) =>
            val nickname = User.selectBySeq(row.user).fold("")(_.nickname)
            after(telegramLogic.notifyNicknameRequested(request.host, nickname, row.requestedNickname))
            Ok(requestJson(row))
        }
      }
    }
  }

  def accountCancelNicknameRequest(seq: Long): Action[AnyContent] = Action { implicit request =>
    withLoginUser { sessionUser =>
      database.withTransaction { implicit connection =>
        UserNicknameChangeLogic.cancel(seq, sessionUser.seq) match {
          case Left(UserNicknameChangeLogic.ReviewError.NotFound) => JsonError(NotFound, "Request not found.")
          case Left(error) => JsonError(BadRequest, error.message)
          case Right(row) => Ok(requestJson(row))
        }
      }
    }
  }

  def adminNicknameRequests(status: String): Action[AnyContent] = Action { implicit request =>
    if (!isAdmin) {
      AccessDenied
    } else {
      database.withConnection { implicit connection =>
        val rows = UserNicknameChangeRequest.Status.values.find(_.toString.equalsIgnoreCase(status)) match {
          case Some(value) => UserNicknameChangeRequest.selectByStatus(value)
          case None => UserNicknameChangeRequest.selectAll(UserNicknameChangeLogic.RecentRequestsPerUser * 40)
        }
        Ok(Json.fromValues(rows.map(row => requestJson(row, User.selectBySeq(row.user)))))
      }
    }
  }

  def adminApproveNicknameRequest(seq: Long): Action[AnyContent] = Action { implicit request =>
    answered((adminSeq, _) => implicit connection => UserNicknameChangeLogic.approve(seq, adminSeq))
  }

  def adminRejectNicknameRequest(seq: Long): Action[AnyContent] = Action { implicit request =>
    answered((adminSeq, reason) => implicit connection => UserNicknameChangeLogic.reject(seq, adminSeq, reason))
  }

  /**
   * Approve and reject differ by one call and answer identically, including which failures
   * are 404 and which are 400. Writing that twice is how the two drift into disagreeing about
   * what a missing request is.
   */
  private def answered(
    answer: (Long, Option[String]) => java.sql.Connection => Either[UserNicknameChangeLogic.ReviewError, UserNicknameChangeRequest]
  )(implicit request: Request[AnyContent]): Result = withAdminReview { (adminSeq, reason) =>
    AfterCommit.withTransaction(database) { after => implicit connection =>
      answer(adminSeq, reason)(connection) match {
        case Left(UserNicknameChangeLogic.ReviewError.NotFound) => JsonError(NotFound, "Request not found.")
        case Left(error) => JsonError(BadRequest, error.message)
        case Right(row) =>
          val user = User.selectBySeq(row.user)
          // An approval has renamed them by now. What they were called is in the history it wrote.
          val nickname = if (row.isApproved) UserNicknameHistory.selectByUser(row.user).headOption.map(_.old) else user.map(_.nickname)
          after(telegramLogic.notifyNicknameReviewed(nickname.getOrElse(""), row.requestedNickname, row.isApproved, row.rejectReason))
          Ok(requestJson(row, user))
      }
    }
  }
}
