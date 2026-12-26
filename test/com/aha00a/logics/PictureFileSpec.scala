package com.aha00a.logics

import com.aha00a.tests.CpuTime
import logics.PictureFile
import logics.PictureFile.Size
import org.scalatest.freespec.AnyFreeSpec

import java.awt.image.BufferedImage
import java.io.ByteArrayInputStream
import java.io.ByteArrayOutputStream
import java.nio.charset.StandardCharsets
import java.nio.file.Files
import java.nio.file.Paths
import javax.imageio.IIOImage
import javax.imageio.ImageIO
import javax.imageio.ImageWriteParam
import scala.concurrent.duration._

/** The size of a picture by the beginning of its file. What Java can write is written by Java here,
  * and read back by our reader; a WebP and an SVG, which it cannot, are spelled out. */
class PictureFileSpec extends AnyFreeSpec {
  private def written(format: String, width: Int, height: Int, progressive: Boolean = false): Array[Byte] = {
    val out = new ByteArrayOutputStream()
    val writer = ImageIO.getImageWritersByFormatName(format).next()
    val stream = ImageIO.createImageOutputStream(out)
    writer.setOutput(stream)
    val how = writer.getDefaultWriteParam
    if (progressive) how.setProgressiveMode(ImageWriteParam.MODE_DEFAULT)
    writer.write(null, new IIOImage(new BufferedImage(width, height, BufferedImage.TYPE_INT_RGB), null, null), how)
    stream.close()
    writer.dispose()
    out.toByteArray
  }
  private def bytes(values: Int*): Array[Byte] = values.map(_.toByte).toArray
  private def text(s: String): Array[Byte] = s.getBytes(StandardCharsets.UTF_8)

  private val jpeg = written("jpg", 220, 326)
  // The kinds of WebP: a file with more than a picture in it, a lossless one, a lossy one.
  private val webps = Seq(
    text("RIFF....WEBPVP8X....") ++ bytes(0x10, 0, 0, 0, 0xdb, 0, 0, 0x45, 0x01, 0),
    text("RIFF....WEBPVP8L....") ++ bytes(0x2f, 0xdb, 0x40, 0x51, 0x10),
    text("RIFF....WEBPVP8 ....") ++ bytes(0x50, 0x2d, 0, 0x9d, 0x01, 0x2a, 0xdc, 0x00, 0x46, 0x01),
  )

  "sizeOf" - {
    "reads a PNG, a GIF and a JPEG, one that comes line by line and one that comes clear by and by" in {
      assert(PictureFile.sizeOf(written("png", 317, 211)) === Some(Size(317, 211)))
      assert(PictureFile.sizeOf(written("gif", 317, 211)) === Some(Size(317, 211)))
      assert(PictureFile.sizeOf(jpeg) === Some(Size(220, 326)))
      assert(PictureFile.sizeOf(written("jpg", 1200, 1777, progressive = true)) === Some(Size(1200, 1777)))
    }

    "reads the pictures this repository has as Java does" in {
      Seq("board.png", "graph.png", "project.png").foreach { name =>
        val file = Files.readAllBytes(Paths.get("public/img/screenshots", name))
        val whole = ImageIO.read(new ByteArrayInputStream(file))
        assert(PictureFile.sizeOf(file.take(64)) === Some(Size(whole.getWidth, whole.getHeight)), name)
      }
    }

    // A photograph carries a small copy of itself, a JPEG with a size of its own.
    "reads a JPEG's own size, not that of the small copy in its metadata" in {
      val thumbnail = written("jpg", 16, 12)
      val metadata = text("Exif") ++ bytes(0, 0) ++ thumbnail
      val photograph = jpeg.take(2) ++ bytes(0xff, 0xe1, (metadata.length + 2) >> 8, (metadata.length + 2) & 0xff) ++ metadata ++ jpeg.drop(2)
      assert(PictureFile.sizeOf(photograph) === Some(Size(220, 326)))
    }

    "reads the three kinds of WebP" in {
      webps.foreach(webp => assert(PictureFile.sizeOf(webp) === Some(Size(220, 326))))
    }

    "reads an SVG's width and height, in any unit that is a length by itself" in {
      Seq(
        """<svg xmlns="http://www.w3.org/2000/svg" width="220" height="326">""" -> Some(Size(220, 326)),
        "<?xml version='1.0'?>\n<!-- Generator: something -->\n<!DOCTYPE svg PUBLIC \"-//W3C//DTD SVG 1.1//EN\" \"svg11.dtd\" [<!ENTITY ns \"x\">]>\n<svg\n\theight = '326px'\n\twidth = ' 220.4 px '\n\tviewBox='0 0 1 1'>" -> Some(Size(220, 326)),
        """<svg width="165pt" height="244.5pt">""" -> Some(Size(220, 326)),
        """<svg width="2in" height="1in">""" -> Some(Size(192, 96)),
        """<svg width="25.4mm" height="5.08cm">""" -> Some(Size(96, 192)),
        // Drawn as wide as its place. The width of a line is not the picture's.
        """<svg viewBox="0 0 220 326" stroke-width="3" height="326">""" -> None,
        """<svg width="100%" height="100%" viewBox="0 0 220 326">""" -> None,
        """<svg width="20em" height="10em">""" -> None,
        """<svg width="0" height="0">""" -> None,
        """<svg width="1.2.3" height="10">""" -> None,
      ).foreach { case (svg, size) => assert(PictureFile.sizeOf(text(svg + "<path/></svg>")) === size, svg) }
    }

    "says nothing of a file that is no picture" in {
      assert(PictureFile.sizeOf(Array.emptyByteArray) === None)
      assert(PictureFile.sizeOf(text("not found")) === None)
      // What a site answers in place of a picture that is gone, with an icon of its own in it.
      assert(PictureFile.sizeOf(text("""<!DOCTYPE html><html><body><svg width="24" height="24"></svg></body></html>""")) === None)
    }

    "takes a file cut short anywhere as one that does not say" in {
      (Seq(written("png", 220, 326), written("gif", 220, 326), jpeg, text("""<svg width="220" height="326">""")) ++ webps).foreach { file =>
        val answers = (0 to file.length).map(length => PictureFile.sizeOf(file.take(length)))
        assert(answers.head === None)
        assert(answers.last === Some(Size(220, 326)))
        assert(answers.toSet === Set(None, Some(Size(220, 326))))
      }
    }

    "is not kept long by a file written to keep it" in {
      val long = PictureFile.HeadBytes
      val (_, took) = CpuTime.of {
        Seq(
          "<svg" + " width" * (long / 6),
          "<svg width" + " " * long,
          "<svg" + (" width" + " " * 500) * (long / 506),
          "<svg width='" + "1" * long + "'>",
          "<svg" + " width='1" * (long / 9) + ">",
          "<!" * (long / 2),
        ).foreach(svg => assert(PictureFile.sizeOf(text(svg)) === None))
        // A JPEG of nothing but empty segments.
        assert(PictureFile.sizeOf(bytes(0xff, 0xd8) ++ Array.fill(long / 4)(bytes(0xff, 0xe0, 0, 0)).flatten) === None)
      }
      assert(took < 5.seconds)
    }
  }
}
