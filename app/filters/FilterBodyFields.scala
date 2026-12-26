package filters

import org.apache.pekko.stream.scaladsl.Flow
import org.apache.pekko.util.ByteString
import play.api.mvc.EssentialAction
import play.api.mvc.EssentialFilter
import play.api.mvc.RequestHeader
import play.api.mvc.Results

import java.nio.charset.StandardCharsets.UTF_8
import javax.inject.Inject
import scala.concurrent.ExecutionContext
import scala.util.control.NoStackTrace

/**
 * Refuses a form of more than a thousand fields, written either way a browser writes one.
 *
 * The longest form here has about a dozen fields. How many a request has is up to whoever sends it, and
 * Play reads them all before the action is asked whether it wants the request at all. So they are
 * counted as the body comes in, and one with too many is given up before anything is made of it.
 *
 * It is the innermost filter, so its refusal is written in the access log like any other answer.
 */
class FilterBodyFields @Inject()(implicit executionContext: ExecutionContext) extends EssentialFilter {
  import FilterBodyFields._

  override def apply(next: EssentialAction): EssentialAction = EssentialAction { request =>
    endOfField(request).fold(next(request)) { isEnd =>
      var fields = 0
      val counted = Flow[ByteString].map { bytes =>
        val buffer = bytes.asByteBuffer
        while (buffer.hasRemaining) if (isEnd.at(buffer.get())) fields += 1
        if (fields > Most) throw TooMany
        bytes
      }
      next(request).through(counted).recover { case TooMany => Results.BadRequest(Refusal) }
    }
  }
}

object FilterBodyFields {
  val Most: Int = 1000
  val Refusal: String = s"A form of more than $Most fields.\n"

  private object TooMany extends RuntimeException with NoStackTrace

  /** Asked of each byte of one body in turn: whether a field ends with it. */
  private trait EndOfField {
    def at(byte: Byte): Boolean
  }

  /** None for a body that is no form. */
  private def endOfField(request: RequestHeader): Option[EndOfField] = request.contentType.map(_.toLowerCase) match {
    // Both part two fields for Play. A browser escapes the ones that are in a value.
    case Some("application/x-www-form-urlencoded") => Some(byte => byte == '&' || byte == ';')
    case Some("multipart/form-data") =>
      for {
        mediaType <- request.mediaType
        (_, value) <- mediaType.parameters.find(_._1.equalsIgnoreCase("boundary"))
        boundary <- value
      } yield new EndOfLine(s"\n--$boundary".getBytes(UTF_8))
    case _ => None
  }

  /** The last byte of each `line`, which begins with a line break, however the body is cut into pieces. */
  private final class EndOfLine(line: Array[Byte]) extends EndOfField {
    private var next = 0

    override def at(byte: Byte): Boolean = {
      // The line break is only at its beginning, so what does not go on may still begin again, there alone.
      next = if (byte == line(next)) next + 1 else if (byte == line(0)) 1 else 0
      val isWhole = next == line.length
      if (isWhole) next = 0
      isWhole
    }
  }
}
