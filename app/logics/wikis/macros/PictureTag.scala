package logics.wikis.macros

import com.aha00a.commons.Implicits._
import logics.PictureFile
import logics.wikis.RenderLimit.LimitedPattern
import org.jsoup.nodes.Element

import scala.util.matching.Regex

/**
 * What `[[Image]]` and `[[Attachment]]` share: the width that may follow the picture, and the `<img>`
 * they draw. Each had a copy of its own until 2026-12-27, and one of the two had been wrong for four
 * months after the other was put right.
 */
object PictureTag {
  /** Drawn in place of a picture that does not come. */
  val Fallback: String = "/assets/img/attachmentFallback.svg"

  private val regexWidth: Regex = """(.+),\s*(\d+(px|%)?)$""".limited

  /**
   * The picture, and the CSS width if one was given; a bare number is pixels.
   *
   * The width group already holds its unit. Appended again, `200px` became `width: 200pxpx` and `50%`
   * became `50%%`, which the browser drops, and only a bare number ever set a width: so it was in
   * `[[Image]]` until 2026-05-20, and in `[[Attachment]]` until 2026-09-12.
   */
  def parseArgument(argument: String): (String, Option[String]) = argument match {
    case regexWidth(picture, width, null) => (picture.trim, Some(s"${width}px"))
    case regexWidth(picture, width, _) => (picture.trim, Some(width))
    case _ => (argument.trim, None)
  }

  /**
   * `size`, when it is known (PagePictures), keeps the picture's place until it comes. Until 2026-12-27
   * a picture had no place before that, and what is under the pictures of a page went down by the
   * height of them all as the reader looked on, 7,808px on one.
   *
   * Before a picture comes the browser takes it to have no size of its own, and lays it out so. Here
   * it is told the size (`contain`), and lays the picture out as it will: as wide as it is, as wide as
   * its author said, held to the page's width, in a cell that is as wide as its picture. And it says
   * nothing about a picture that has come. `contain` is taken off then, and `auto` gives way to the
   * proportions of the file, so it is drawn as it is, also one put in the place of another since it
   * was asked, and the fallback.
   *
   * Not by a `width` attribute, which was tried: a width in percent takes its place, and a column with
   * such a picture in it was as wide as its words until the picture came. Nor by a `height` one: by it
   * the stylesheet knows an `<img>` whose author gave it a height, which is not held to the page's
   * width (`img:not([height])` in wiki.less).
   */
  def html(src: String, alt: String, width: Option[String], size: Option[PictureFile.Size]): String = {
    val onload = size.fold("")(_ => s""" onload="$GiveUpPlace"""")
    val styles = width.map(w => s"width: $w") ++ size.map(placeOf)
    val style = if (styles.isEmpty) "" else s""" style="${styles.mkString("; ")}""""
    s"""<img src="${src.escapeHtmlAttribute()}" alt="${alt.escapeHtmlAttribute()}" onerror="this.onerror=null;this.src='$Fallback';"$onload$style/>"""
  }

  private def placeOf(size: PictureFile.Size): String =
    s"aspect-ratio: auto ${size.width} / ${size.height}; contain: size; contain-intrinsic-size: ${size.width}px ${size.height}px"
  private val GiveUpPlace = "this.style.contain=''"
  private val regexPlace: Regex = """(?:;\s*)?\baspect-ratio: auto \d+ / \d+; contain: size; contain-intrinsic-size: \d+px \d+px$""".limited

  /** Takes off an `<img>` what `html` keeps its place by, for a place that is there without it. */
  def withoutPlace(img: Element): Element = {
    if (img.attr("onload") == GiveUpPlace) img.removeAttr("onload")
    regexPlace.replaceFirstIn(img.attr("style"), "") match {
      case "" => img.removeAttr("style")
      case style => img.attr("style", style)
    }
  }
}
