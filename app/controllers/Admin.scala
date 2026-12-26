package controllers

import org.apache.pekko.actor.ActorSystem
import logics.AhaWikiCache
import logics.ApplicationConf
import logics.SiteLogic
import models.ContextSite
import models.WikiActors
import models.tables.Site
import play.api.db.Database
import play.api.libs.ws.WSClient
import play.api.mvc._
import play.twirl.api.Html

import javax.inject.Inject
import scala.concurrent.ExecutionContext

/** The addresses of the admin UI. Its screens are one page here; the browser tells them apart (app/assets/js/admin). */
class Admin @Inject()(
  implicit val
  controllerComponents: ControllerComponents,
  actorSystem: ActorSystem,
  database: Database,
  wikiActors: WikiActors,
  ahaWikiCache: AhaWikiCache,
  wsClient: WSClient,
  applicationConf: ApplicationConf,
  executionContext: ExecutionContext
) extends BaseController with AdminAuth {

  private def currentSiteSeq(implicit request: RequestHeader): Long =
    SiteLogic.get(request.host).seq

  private def screen(allowed: Boolean)(page: => Html)(implicit request: Request[AnyContent]): Result =
    if (allowed) Ok(page) else denied

  /**
   * For whoever may not see an admin screen, the page the wiki has for what a reader may not see:
   * not logged in, they log in there and come back to the screen. The administrator's Telegram has
   * links to these addresses, opened on whatever is at hand. Until 2026-12-27 it was the envelope
   * the API answers with (AdminAuth), which leaves a person nowhere to go.
   */
  private def denied(implicit request: Request[AnyContent]): Result =
    database.withConnection { implicit connection =>
      implicit val site: Site = SiteLogic.get(request.host)
      implicit val contextSite: ContextSite = ContextSite().holding(connection)
      Forbidden(views.html.Wiki.error("Admin"))
    }

  def index(): Action[AnyContent] = Action { implicit request =>
    screen(isAdmin || isSiteAdmin(currentSiteSeq))(views.html.Admin.index())
  }

  def site(seq: Long): Action[AnyContent] = Action { implicit request =>
    screen(isAdmin || isSiteAdmin(seq))(views.html.Admin.index())
  }

  def siteSpa(seq: Long, path: String): Action[AnyContent] = Action { implicit request =>
    screen(isAdmin || isSiteAdmin(seq))(views.html.Admin.index())
  }

  def spa(path: String): Action[AnyContent] = Action { implicit request =>
    screen(isAdmin || isSiteAdmin(currentSiteSeq))(views.html.Admin.index())
  }

  def sites(): Action[AnyContent] = Action { implicit request =>
    screen(isAdmin)(database.withConnection { implicit connection => views.html.Admin.sites(Site.select()) })
  }
}
