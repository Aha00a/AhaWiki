package controllers

import org.apache.pekko.actor.ActorSystem
import logics.AhaWikiCache
import logics.ApplicationConf
import logics.SessionLogic
import logics.SiteLogic
import models.ContextSite
import models.WikiActors
import models.tables.Site
import models.tables.User
import models.tables.UserEmail
import models.tables.UserMerge
import play.api.db.Database
import play.api.libs.ws.WSClient
import play.api.mvc._

import java.sql.Connection
import javax.inject.Inject
import scala.concurrent.ExecutionContext

class Account @Inject()(
  implicit val
  controllerComponents: ControllerComponents,
  actorSystem: ActorSystem,
  database: Database,
  wikiActors: WikiActors,
  applicationConf: ApplicationConf,
  ahaWikiCache: AhaWikiCache,
  wsClient: WSClient,
  executionContext: ExecutionContext,
) extends BaseController {
  def settings(): Action[AnyContent] = Action { implicit request =>
    SessionLogic.getUser(request) match {
      case None =>
        Redirect(routes.Auth.login).flashing("error" -> "Login required.")
      case Some(user) =>
        database.withConnection { implicit connection =>
          implicit val site: Site = SiteLogic.get(request.host)
          implicit val contextSite: ContextSite = ContextSite().holding(connection)
          Ok(views.html.Account.settings(user, UserEmail.selectByUser(user.seq)))
        }
    }
  }

  /** The two steps of joining another account to the reader's, by an e-mail of it: the page that asks, and the joining. */
  def mergeEmail(email: String): Action[AnyContent] = Action { implicit request =>
    withAccountToMerge(email) { (_, other) => implicit connection =>
      implicit val site: Site = SiteLogic.get(request.host)
      implicit val contextSite: ContextSite = ContextSite().holding(connection)
      Ok(views.html.Account.mergeEmail(email, User.selectBySeq(other)))
    }
  }

  def confirmMergeEmail(): Action[AnyContent] = Action { implicit request =>
    val email = request.body.asFormUrlEncoded
      .flatMap(_.get("email").flatMap(_.headOption))
      .map(_.trim)
      .getOrElse("")

    withAccountToMerge(email) { (reader, other) => implicit connection =>
      UserMerge.mergeInto(canonicalUser = reader, duplicateUser = other)
      mergeDone("Accounts were merged.")
    }
  }

  /**
   * Hands `merge` the reader's account and the other one that has this e-mail. It does not for an e-mail Google has not
   * just said is the reader's (Auth leaves it in the session): any account could be had by its address otherwise.
   */
  private def withAccountToMerge(email: String)(merge: (Long, Long) => Connection => Result)(implicit request: RequestHeader): Result = {
    def refused(why: String): Result = Redirect(routes.Account.settings()).flashing("error" -> why)

    SessionLogic.getUser(request) match {
      case None =>
        Redirect(routes.Auth.login).flashing("error" -> "Login required.")
      case Some(_) if email.isEmpty =>
        refused("Email is required.")
      case Some(_) if !request.session.get(SessionLogic.sessionKeyPendingMergeEmail).contains(email) =>
        refused("Google email verification is required before merge.")
      case Some(user) =>
        database.withConnection { implicit connection =>
          UserEmail.selectByEmail(email).map(_.user) match {
            case None => refused("Email is not connected to another account.")
            case Some(user.seq) => mergeDone("Email is already connected.")
            case Some(other) => merge(user.seq, other)(connection)
          }
        }
    }
  }

  private def mergeDone(what: String)(implicit request: RequestHeader): Result =
    Redirect(routes.Account.settings())
      .withSession(request.session - SessionLogic.sessionKeyPendingMergeEmail)
      .flashing("success" -> what)
}
