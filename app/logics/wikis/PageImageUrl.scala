package logics.wikis

import logics.wikis.RenderLimit.LimitedPattern
import logics.wikis.macros.S3AttachmentUrlLogic
import models.ContextSite

/** A page's image (`PageMeta.image`) as a full address. */
object PageImageUrl {
  private val SvgAddress = """(?i)\.svg(?:[?#].*)?$""".limited

  /** `value` is a full URL, a protocol-relative one, a path, or a name relative to the site root. */
  def absolute(value: String, scheme: String, host: String): String =
    if (value.startsWith("http://") || value.startsWith("https://")) value
    else if (value.startsWith("//")) s"$scheme:$value"
    else if (value.startsWith("/")) s"$scheme://$host$value"
    else s"$scheme://$host/$value"

  /** As an address the reader's browser can load, `""` when there is none: what a page preview and the
    * adjacent-pages graph hand out (Api) and `[[AroundThisDay]]` draws. The graph had a copy of its own
    * that knew only full URLs and `attachment:`, and glued anything else after `https://<host>/` --
    * `/public/x.png` became `https://<host>//public/x.png`. nginx merged the two slashes until
    * 2026-10-04, when proxy_pass stopped rewriting paths (wiki page Dev Deploying), and from then on
    * that address was a 404. */
  def forReader(raw: String)(implicit context: ContextSite): String = {
    val trimmed = Option(raw).map(_.trim).getOrElse("")
    if (trimmed.isEmpty) ""
    else if (logics.AttachmentLogic.isUri(trimmed))
      logics.AttachmentLogic.objectKeyFromUri(context.site.seq, trimmed)
        .flatMap(S3AttachmentUrlLogic.generatePresignedUrl(context.applicationConf, _).toOption)
        .getOrElse("")
    else absolute(trimmed, context.requestWrapper.scheme, context.requestWrapper.host)
  }

  /** What a page may name as its social preview. Not an `attachment:`: its address is presigned, so
    * it would expire and put a signature in the page's HTML. Not an SVG: most preview renderers skip
    * it, which is why the old `attachmentFallback.svg` was never seen. */
  def forSocialPreview(raw: String, host: String): Option[String] =
    Option(raw).map(_.trim)
      .filter(value => value.nonEmpty && !logics.AttachmentLogic.isUri(value))
      .filter(value => SvgAddress.findFirstIn(value).isEmpty)
      .map(value => absolute(value, "https", host))
}
