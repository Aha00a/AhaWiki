package logics

import java.nio.charset.StandardCharsets
import scala.annotation.tailrec
import scala.util.Try
import scala.util.matching.Regex

/**
 * How large a picture is, read off the beginning of its file.
 *
 * In the pixels a browser draws it at when the page names no size, because that is what it is for:
 * the `width` and `height` of an `<img>`, by which the browser keeps the picture's place until it
 * comes (InterpreterSchema, PictureTag). Only the headers are read. The file is somebody else's, and nothing
 * here decodes it.
 */
object PictureFile {
  final case class Size(width: Int, height: Int)

  /** How much of a file is enough. A JPEG says its size after its metadata, which may hold a colour
    * profile and a small copy of the picture; every other kind says it in its first few bytes. */
  val HeadBytes: Int = 256 * 1024

  /** And how much of a JPEG that has more metadata than that (`goesOn`). Two of the 868 pictures there
    * were on 2026-12-27 had: a poster with 327KB of Photoshop's, and a book's cover with a printer's
    * colour profile of 557KB. */
  val LongHeadBytes: Int = 1024 * 1024

  /** How wide an SVG is taken to be that says its shape and no size, having a `viewBox` alone. It is
    * drawn as wide as its place, and in a `#!Schema` block that is the least a block draws a picture
    * at: `min-width` in wiki.less. The page-picture harness has one, and fails when the two part. */
  val WidthOfShape: Int = 230

  /** None for a kind it does not know, a file cut short, and an SVG that names no size and no shape. */
  def sizeOf(head: Array[Byte]): Option[Size] =
    Try(new Head(head).size).toOption.flatten.filter(size => size.width > 0 && size.height > 0)

  /** Whether the file ends its beginning without having come to its size: a read past the end, which
    * in that many bytes only a JPEG's can be. */
  def goesOn(head: Array[Byte]): Boolean = head.length >= HeadBytes && Try(new Head(head).size).isFailure

  // A read past the end throws, and sizeOf takes that as «it does not say».
  private class Head(bytes: Array[Byte]) {
    private def byte(at: Int): Int = bytes(at) & 0xff
    private def big16(at: Int): Int = byte(at) << 8 | byte(at + 1)
    private def big32(at: Int): Int = big16(at) << 16 | big16(at + 2)
    private def little16(at: Int): Int = byte(at + 1) << 8 | byte(at)
    private def little24(at: Int): Int = byte(at + 2) << 16 | little16(at)
    private def says(at: Int, text: String): Boolean =
      bytes.length >= at + text.length && text.indices.forall(i => byte(at + i) == text.charAt(i))

    def size: Option[Size] =
      if (says(0, "\u0089PNG\r\n\u001a\n")) Some(Size(big32(16), big32(20)))
      else if (says(0, "\u00ff\u00d8")) jpeg(2)
      else if (says(0, "GIF8")) Some(Size(little16(6), little16(8)))
      else if (says(0, "RIFF") && says(8, "WEBP")) webp
      else svg

    // Segments, each a marker and its length. The one that begins the frame has the size; C4, C8
    // and CC are among the frame markers' numbers and are not frames.
    @tailrec private def jpeg(at: Int): Option[Size] =
      if (byte(at) != 0xff) None
      else byte(at + 1) match {
        case 0xff => jpeg(at + 1)
        case marker if marker >= 0xc0 && marker <= 0xcf && marker != 0xc4 && marker != 0xc8 && marker != 0xcc =>
          Some(Size(big16(at + 7), big16(at + 5)))
        case _ => jpeg(at + 2 + big16(at + 2))
      }

    private def webp: Option[Size] =
      if (says(12, "VP8X")) Some(Size(little24(24) + 1, little24(27) + 1))
      else if (says(12, "VP8L")) Some(Size((little16(21) & 0x3fff) + 1, ((little24(22) >> 6) & 0x3fff) + 1))
      else if (says(12, "VP8 ")) Some(Size(little16(26) & 0x3fff, little16(28) & 0x3fff))
      else None

    // Its root's attributes say it. A side that is not said, or is a part of the picture's place,
    // goes by the other one and the shape of the viewBox, as a browser has it. The root is the
    // file's first element -- a page that is answered in place of a picture that is gone may well
    // draw an icon of its own.
    private def svg: Option[Size] = {
      val text = new String(bytes, StandardCharsets.UTF_8)
      val from = Iterator.iterate(text.indexOf('<'))(at => text.indexOf('<', at + 1))
        .dropWhile(at => text.startsWith("<?", at) || text.startsWith("<!", at)).next()
      val to = text.indexOf('>', from)
      if (!text.startsWith("<svg", from) || to < 0) None
      else {
        val root = text.substring(from, to)
        val lengths = regexSvgLength.findAllMatchIn(root).map(m => m.group(1) -> m).toMap
        // Some(None) for a side said in a unit that is no length by itself: what it comes to is not known.
        def side(name: String): Option[Option[Double]] = lengths.get(name).filter(_.group(3) != "%").map(pixels)
        val (width, height) = (side("width"), side("height"))
        for {
          heightOfWidth <- if (width.isDefined && height.isDefined) Some(1.0) else shape(root)
          w <- width.getOrElse(Some(height.flatten.fold(WidthOfShape.toDouble)(_ / heightOfWidth)))
          h <- height.getOrElse(Some(w * heightOfWidth))
        } yield Size(math.round(w).toInt, math.round(h).toInt)
      }
    }

    private def pixels(length: Regex.Match): Option[Double] =
      for {
        number <- length.group(2).toDoubleOption
        unit <- pixelsPerUnit.get(length.group(3))
      } yield number * unit

    // How high for its width.
    private def shape(root: String): Option[Double] =
      for {
        viewBox <- regexViewBox.findFirstMatchIn(root)
        width <- viewBox.group(1).toDoubleOption.filter(_ > 0)
        height <- viewBox.group(2).toDoubleOption.filter(_ > 0)
      } yield height / width
  }

  // Their repetitions give nothing back (`*+`): the file may be written to make them try.
  private val regexSvgLength = """\s(width|height)\s*+=\s*+["']\s*+([0-9.]++)\s*+([a-z%]*+)\s*+["']""".r
  private val regexViewBox = """\sviewBox\s*+=\s*+["']\s*+[-+0-9.eE]++[\s,]++[-+0-9.eE]++[\s,]++([0-9.eE]++)[\s,]++([0-9.eE]++)\s*+["']""".r
  // CSS's absolute units. A length in any other -- a percentage, em -- is of something outside the file.
  private val pixelsPerUnit: Map[String, Double] =
    Map("" -> 1.0, "px" -> 1.0, "pt" -> 96.0 / 72, "pc" -> 16.0, "in" -> 96.0, "cm" -> 96 / 2.54, "mm" -> 9.6 / 2.54)
}
