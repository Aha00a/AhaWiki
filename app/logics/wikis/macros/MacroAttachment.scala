package logics.wikis.macros

import com.aha00a.commons.Implicits._
import logics.AttachmentLogic
import logics.wikis.RenderLimit.LimitedPattern
import models.ContextWikiPage

import scala.util.matching.Regex

object MacroAttachment extends TraitMacro {
  private val attachmentRoot: String = AttachmentLogic.Root
  private val imageExtensions: Set[String] = Set(
    "png",
    "jpg",
    "jpeg",
    "gif",
    "webp",
    "svg",
    "bmp",
    "avif",
    "tiff",
    "tif",
    "ico",
  )

  private def normalizeObjectKey(rawObjectKey: String, siteSeq: Long, pageName: String): String = {
    val trimmed = rawObjectKey.trim.stripPrefix("/")
    if (trimmed.startsWith(s"$attachmentRoot/")) {
      trimmed
    } else {
      val segments = trimmed.split("/").toSeq.filter(_.nonEmpty)
      segments match {
        case Seq("clipboard", _*) =>
          val sanitizedPageName = AttachmentLogic.sanitizePathSegment(pageName)
          s"$attachmentRoot/$siteSeq/$sanitizedPageName/$trimmed"
        case Seq(pn, "clipboard", rest @ _*) =>
          val normalizedPagePath = (Seq(AttachmentLogic.sanitizePathSegment(pn), "clipboard") ++ rest).mkString("/")
          s"$attachmentRoot/$siteSeq/$normalizedPagePath"
        case Seq(fileName, rest @ _*) =>
          val sanitizedPageName = AttachmentLogic.sanitizePathSegment(pageName)
          val normalizedPagePath = (Seq(sanitizedPageName, AttachmentLogic.sanitizePathSegment(fileName)) ++ rest.map(AttachmentLogic.sanitizePathSegment)).mkString("/")
          s"$attachmentRoot/$siteSeq/$normalizedPagePath"
        case _ =>
          trimmed
      }
    }
  }

  /** The object key of what an Attachment macro on this page names. */
  def objectKeyOf(rawObjectKey: String)(implicit wikiContext: ContextWikiPage): String =
    normalizeObjectKey(rawObjectKey, wikiContext.site.seq, wikiContext.name)

  def toAttachmentUri(rawObjectKey: String, siteSeq: Long, pageName: String): String =
    AttachmentLogic.toUri(siteSeq, normalizeObjectKey(rawObjectKey, siteSeq, pageName))

  /** An Attachment macro anywhere in a page's text; its group is the whole argument, width and all. */
  val regexInText: Regex = """(?is)\[\[Attachment\((.*?)\)]]""".limited

  /**
   * Whether a page's text still names one of its attachments, in which case
   * WikiAttachment.deleteAttachment keeps the file unless asked not to: an Attachment macro whose
   * key resolves to it as the page draws it, or the file's stored name -- the key's last part,
   * which holds its upload time -- anywhere in the text.
   *
   * The stored name catches a macro in any spelling, relative or whole, and the ways to name a
   * file that are not a macro; what it costs is a file kept that could have gone. The macro catches
   * what the stored name cannot: one written by hand with a character the key holds as `_`, which
   * the page still draws as the file. The board looks for the stored name too
   * (`attachmentStoredName` in AhaWiki.Kanban.js).
   *
   * The whole text is read, code blocks included, so a file named where it is not drawn is kept as
   * well. Other pages are not read, though a page can draw another page's attachment by its whole key.
   */
  def isNamedIn(content: String, objectKey: String, siteSeq: Long, pageName: String): Boolean = {
    val storedName = objectKey.split('/').lastOption.getOrElse(objectKey)
    content.contains(storedName) ||
      regexInText.findAllMatchIn(content).exists(m => normalizeObjectKey(PictureTag.parseArgument(m.group(1))._1, siteSeq, pageName) == objectKey)
  }

  override def toHtmlString(argument: String)(implicit wikiContext: ContextWikiPage): String = {
    val (rawObjectKey, width) = PictureTag.parseArgument(argument)
    val objectKey = objectKeyOf(rawObjectKey)

    if (rawObjectKey.isEmpty) {
      return MacroError.toHtmlString("Attachment object key is empty.")
    }
    // A full key is signed only for its own site. Until 2026-09-15 any key in the bucket was, so a
    // page could hand its readers another wiki's attachment by writing out that key.
    if (!objectKey.startsWith(AttachmentLogic.sitePrefix(wikiContext.site.seq))) {
      return MacroError.toHtmlString(s"Attachment($rawObjectKey) - not an attachment of this site.")
    }

    // Deleted: kept for a site admin to restore, its object there and not handed out, or gone for good.
    if (wikiContext.pictures.isDeleted(objectKey)) {
      return MacroError.toHtmlString(s"Attachment($rawObjectKey) - deleted.")
    }

    S3AttachmentUrlLogic.generatePresignedUrl(objectKey) match {
      case Left(errorMessage) =>
        MacroError.toHtmlString(s"Attachment($objectKey) - $errorMessage")
      case Right(url) =>
        val fileName = objectKey.split("/").lastOption.getOrElse(objectKey)
        val extension = fileName.split('.').lastOption.map(_.toLowerCase).getOrElse("")
        if (imageExtensions.contains(extension)) PictureTag.html(url, fileName, width, wikiContext.pictures.sizeOf(objectKey))
        else s"""<a href="${url.escapeHtmlAttribute()}" target="_blank" rel="noopener">${fileName.escapeHtml()}</a>"""
    }
  }
}
