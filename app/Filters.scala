import filters.FilterAccessLog
import filters.FilterBodyFields
import javax.inject.Inject
import play.api.http.HeaderNames.CONTENT_TYPE
import play.api.http.HttpFilters
import play.api.mvc.EssentialAction
import play.api.mvc.EssentialFilter
import play.api.mvc.RequestHeader
import play.filters.csrf.CSRFFilter

// CSRF runs everywhere except the Bearer-authenticated API. Play's protectHeaders default checks
// any request carrying Cookie or Authorization, so an API key attached to a path that is not
// exempt here turns a working anonymous call into 403 — without the key ever being read, and
// under Play's generic "Unauthorized" page, which reads as a rejected key. The wiki page Dev Api
// holds the measurement and how to call the older endpoints instead.
//
// An upload shows its token in a header (`Csrf-Token`), as every page here sends it. The filter is
// not given the body to look for one in: that is up to fifty megabytes of anybody's, and it is for the
// upload's own action to read, once the token is good. Until 2026-12-26 the editor sent the token as a
// field of the upload, and the filter read the upload for it.
class Filters @Inject() (csrfFilter: CSRFFilter, accessLog: FilterAccessLog, bodyFields: FilterBodyFields) extends HttpFilters {
  private def isApiV1Request(request: RequestHeader): Boolean =
    request.path.startsWith("/api/v1/")

  private def isUpload(request: RequestHeader): Boolean =
    request.contentType.exists(_.equalsIgnoreCase("multipart/form-data"))

  /** The filter over a request that does not say its body is a form; what is inside gets the request as it came. */
  private def csrfWithoutTheBody(next: EssentialAction): EssentialAction = EssentialAction { request =>
    val asCame = EssentialAction(checked => next(checked.withHeaders(request.headers)))
    csrfFilter(asCame)(request.withHeaders(request.headers.replace(CONTENT_TYPE -> "application/octet-stream")))
  }

  private val csrfExceptApiV1: EssentialFilter = new EssentialFilter {
    override def apply(next: EssentialAction): EssentialAction = {
      EssentialAction { request =>
        if (isApiV1Request(request)) next(request)
        else if (isUpload(request)) csrfWithoutTheBody(next)(request)
        else csrfFilter(next)(request)
      }
    }
  }

  def filters: Seq[EssentialFilter] = Seq(csrfExceptApiV1, accessLog, bodyFields)
}
