package controllers

import org.apache.pekko.actor.ActorSystem
import com.aha00a.commons.Implicits._
import logics.wikis.PageNameUrl
import logics.AhaWikiCache
import logics.AhaWikiConfig
import logics.ApplicationConf
import logics.SiteLogic
import models.ContextSite
import models.WikiActors
import models.tables.Site
import play.api.Environment

import play.api.db.Database
import play.api.libs.ws.WSClient
import play.api.mvc._

import javax.inject._
import scala.concurrent.ExecutionContext

class Home @Inject() (
                       implicit val
                       controllerComponents: ControllerComponents,
                       actorSystem: ActorSystem,
                       database: Database,
                       environment: Environment,
                        wikiActors: WikiActors,
                       applicationConf: ApplicationConf,
                       ahaWikiCache: AhaWikiCache,
                       wsClient: WSClient,
                       executionContext: ExecutionContext
                      ) extends BaseController {
  // The sitemap protocol's limit for one file. This was 1000 until 2026-11-02, which on a wiki of
  // 3,800 pages dropped whatever had been edited least, since the list below is cut by revision.
  private val SitemapMaxUrls = 50000
  private val SitemapMinPageSize = 300
  private val DatePageNameRegex = """^\d{4}(?:[-/]\d{2}(?:[-/]\d{2})?)?$""".r
  private val SitemapExcludedPageNameRegex = """(?i)^(?:TODO|ToDo|Dev)(?:$|[-\s/].*)""".r

  private def isSitemapCandidatePageName(name: String): Boolean =
    !name.startsWith(".") &&
      DatePageNameRegex.findFirstIn(name).isEmpty &&
      SitemapExcludedPageNameRegex.findFirstIn(name).isEmpty

  def index: Action[AnyContent] = Action { implicit request =>
    Redirect(routes.Wiki.view("FrontPage", 0, ""), MOVED_PERMANENTLY).flashing(request.flash)
  }

  def random: Action[AnyContent] = Action { implicit request =>
    implicit val site: Site = SiteLogic.get(request.host)
    val contextSite: ContextSite = ContextSite()
    // Nothing this visitor may read means there is nothing to pick from, and picking from nothing
    // threw `bound must be positive` -- a 500 a reader could hit by pressing Random on a site whose
    // pages are private to them. The front page is where they land everywhere else.
    val pages = contextSite.seqPageByPermission
    val name = if (pages.isEmpty) "FrontPage" else pages.random().name
    Redirect(routes.Wiki.view(PageNameUrl.encode(name), 0, "")).flashing(request.flash)
  }

  // Browsers and crawlers ask every host for /favicon.ico whatever a page declares, and
  // MacroAhaWikiSiteList points each listed site's icon here. Until 2026-10-03 there was no such
  // route: about a hundred 404s a day in the proxy log, and a failed request for each site in every
  // site list drawn. It sends the request on to the site's own favicon (AhaWikiConfig), which can be
  // a presigned S3 URL -- hence a redirect rather than the bytes, cached for an hour, well inside
  // the day such a URL stays valid.
  def favicon: Action[AnyContent] = Action { implicit request =>
    implicit val site: Site = SiteLogic.get(request.host)
    implicit val contextSite: ContextSite = ContextSite()
    Redirect(AhaWikiConfig().site.favicon(), FOUND).withHeaders(CACHE_CONTROL -> "public, max-age=3600")
  }

  // `/*?action=` is the history, blame, raw, diff and edit screens of every page. They were already
  // noindex and linked nofollow; this is for a crawler that reads robots.txt before fetching. A `?`
  // inside a page name is %3F in its address, so no page is left out with them.
  def robotsTxt: Action[AnyContent] = Action { implicit request =>
    val robots =
      s"""User-agent: Linguee
         |Disallow: /
         |
         |User-agent: SemrushBot
         |Disallow: /
         |
         |User-agent: SemrushBot-SA
         |Disallow: /
         |
         |User-agent: *
         |Allow: /
         |Disallow: /Admin
         |Disallow: /api/
         |Disallow: /actions/
         |Disallow: /account
         |Disallow: /login
         |Disallow: /logout
         |Disallow: /ws/
         |Disallow: /dev/
         |Disallow: /preview
         |Disallow: /search
         |Disallow: /*?action=
         |
         |Sitemap: https://${request.host}/sitemap.xml
         |""".stripMargin

    Ok(robots).as("text/plain; charset=utf-8")
  }

  def sitemapXml: Action[AnyContent] = Action { implicit request =>
    implicit val site: Site = SiteLogic.get(request.host)
    val contextSite: ContextSite = ContextSite()
    val host = request.host.escapeXml()
    val urls = contextSite.seqPageByPermission
      .filter(page => isSitemapCandidatePageName(page.name))
      .filter(page => page.size >= SitemapMinPageSize)
      .sortWith { (a, b) =>
        a.revision > b.revision ||
          (a.revision == b.revision && a.dateTime.isAfter(b.dateTime)) ||
          (a.revision == b.revision && a.dateTime == b.dateTime && a.name < b.name)
      }
      .take(SitemapMaxUrls)
      .map { page =>
        val loc = s"https://$host/w/${PageNameUrl.encode(page.name)}".escapeXml()
        val lastmod = page.dateTime.toLocalDate.toString.escapeXml()
        s"""  <url>
           |    <loc>$loc</loc>
           |    <lastmod>$lastmod</lastmod>
           |  </url>""".stripMargin
      }.mkString("\n")

    val xml =
      s"""<?xml version="1.0" encoding="UTF-8"?>
         |<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">
         |$urls
         |</urlset>
         |""".stripMargin

    Ok(xml).as("application/xml; charset=utf-8")
  }

  // /ads.txt was answered here from AhaWiki.google.AdSense.adsTxtContent until 2026-12-19, when
  // the owner had it taken out: AdSense is not used, and its page tag had gone the same day
  // (_baseSkeleton.scala.html). The path now answers as any other unknown one does.
}
