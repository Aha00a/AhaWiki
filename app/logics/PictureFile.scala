package logics

import java.nio.charset.StandardCharsets
import scala.annotation.tailrec
import scala.util.Try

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

  /** None for a kind it does not know, a file cut short, and an SVG that names no size. */
  def sizeOf(head: Array[Byte]): Option[Size] =
    Try(new Head(head).size).toOption.flatten.filter(size => size.width > 0 && size.height > 0)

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

    // Its root's attributes say it, or nothing does: one with a viewBox alone is drawn as wide as
    // the place it is given. The root is the file's first element -- a page that is answered in
    // place of a picture that is gone may well draw an icon of its own.
    private def svg: Option[Size] = {
      val text = new String(bytes, StandardCharsets.UTF_8)
      val from = Iterator.iterate(text.indexOf('<'))(at => text.indexOf('<', at + 1))
        .dropWhile(at => text.startsWith("<?", at) || text.startsWith("<!", at)).next()
      val to = text.indexOf('>', from)
      if (!text.startsWith("<svg", from) || to < 0) None
      else {
        val lengths = regexSvgLength.findAllMatchIn(text.substring(from, to)).map(m => m.group(1) -> m).toMap
        for {
          width <- lengths.get("width").flatMap(pixels)
          height <- lengths.get("height").flatMap(pixels)
        } yield Size(width, height)
      }
    }

    private def pixels(length: scala.util.matching.Regex.Match): Option[Int] =
      for {
        number <- length.group(2).toDoubleOption
        unit <- pixelsPerUnit.get(length.group(3))
      } yield math.round(number * unit).toInt
  }

  // Its repetitions give nothing back (`*+`): the file may be written to make them try.
  private val regexSvgLength = """\s(width|height)\s*+=\s*+["']\s*+([0-9.]++)\s*+([a-z%]*+)\s*+["']""".r
  // CSS's absolute units. A length in any other -- a percentage, em -- is of something outside the file.
  private val pixelsPerUnit: Map[String, Double] =
    Map("" -> 1.0, "px" -> 1.0, "pt" -> 96.0 / 72, "pc" -> 16.0, "in" -> 96.0, "cm" -> 96 / 2.54, "mm" -> 9.6 / 2.54)
}
