package logics.wikis.macros

import com.aha00a.commons.utils.UriUtil
import logics.PublicAsset
import logics.wikis.RenderLimit.LimitedPattern
import models.ContextWikiPage

import scala.util.matching.Regex

object MacroImage extends TraitMacro {
  /** An Image macro anywhere in a page's text; its group is the whole argument, width and all. */
  val regexInText: Regex = """(?is)\[\[Image\((.*?)\)]]""".limited

  // One of the wiki's own files, by either of its two routes; its group is the path under /public/.
  private val regexOwnFile: Regex = """/(?:public|assets)/([\w./-]++)(?:\?.*)?""".limited

  /**
   * What a picture goes by where its size is looked up (PagePictures): its address as a browser asks
   * for it, or the path of one of the wiki's own files. None for an address that is neither, such as
   * one relative to the page.
   */
  def nameOf(url: String): Option[String] = url match {
    case regexOwnFile(file) if !file.contains("..") => Some(PublicAsset.Root + file)
    case _ if url.startsWith("//") => Some(UriUtil.encodeNonAscii(s"https:$url"))
    case _ if url.startsWith("https://") || url.startsWith("http://") => Some(UriUtil.encodeNonAscii(url))
    case _ => None
  }

  override def toHtmlString(argument: String)(implicit wikiContext: ContextWikiPage): String = {
    val (url, width) = PictureTag.parseArgument(argument)
    val src = if (url.isEmpty) PictureTag.Fallback else url
    PictureTag.html(src, src, width, nameOf(src).flatMap(wikiContext.pictures.sizeOf(_)))
  }
}
