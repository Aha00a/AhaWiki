package controllers

import io.circe.Json
import logics.SessionLogic
import models.tables.User
import play.api.mvc._

/**
 * Response helpers shared by the controllers that speak JSON.
 *
 * There is exactly one error envelope, `{"error": "<message>"}`, and it is built here.
 * Rewriting it per controller is how the notation drifts apart — two idioms for the same
 * envelope, `Json.obj` and `Map(...).asJson`, were already in use side by side.
 */
trait JsonResults extends BaseController {
  def Ok(json: Json): Result = Ok(json.toString()).as(JSON)

  def JsonResult(status: Status, json: Json): Result = status(json.toString()).as(JSON)

  def JsonError(status: Status, message: String): Result =
    JsonResult(status, Json.obj("error" -> Json.fromString(message)))

  /** What a rename answers when the page's attachments could not go with it: 409 where their place is taken, 500 where S3 failed. */
  def statusOf(failed: logics.AttachmentLogic.MoveFailed): Status = if (failed.taken) Conflict else InternalServerError

  /** A field of a JSON or form body: the admin screens post JSON and the account page a form. */
  def bodyField(name: String)(implicit request: Request[AnyContent]): Option[String] =
    request.body.asJson.flatMap(json => (json \ name).asOpt[String])
      .orElse(request.body.asFormUrlEncoded.flatMap(_.get(name).flatMap(_.headOption)))
      .map(_.trim)

  /**
   * Run the block as the logged-in user, or answer 401 with the JSON error envelope.
   *
   * `ApiApiKey` and `ApiUserNickname` carried a byte-identical private copy of this.
   */
  def withLoginUser(block: User.SessionUser => Result)(implicit request: RequestHeader): Result =
    SessionLogic.getUser(request).fold(JsonError(Unauthorized, "Login required."))(block)

  /**
   * The envelope every paged admin list answers with.
   *
   * Four endpoints built this by hand and had already drifted: three sent `page` and
   * `pageSize`, one sent only `array` and `count`. The admin UI tolerated both, so nothing
   * pointed the difference out — a client that started paging from the fourth endpoint would
   * have found the fields it needed missing.
   */
  def pagedJson(array: Json, page: Int, pageSize: Int, count: Long): Json = Json.obj(
    "array" -> array,
    "page" -> Json.fromInt(page),
    "pageSize" -> Json.fromInt(pageSize),
    "count" -> Json.fromLong(count),
  )
}
