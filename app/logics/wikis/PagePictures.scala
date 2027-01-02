package logics.wikis

import logics.PictureFile
import logics.PublicAsset
import logics.wikis.macros.MacroAttachment
import logics.wikis.macros.MacroImage
import logics.wikis.macros.PictureTag
import models.ContextWikiPage
import models.tables.Attachment
import models.tables.PictureSize

import scala.collection.mutable

/**
 * The pictures a page has in its text (`[[Image]]`, `[[Attachment]]`), and how large each is, by which
 * the page keeps its place until it comes (PictureTag).
 *
 * All the drawings of one page have the same one of these (ContextWikiPage.pictures), because each
 * block and each cell of a table is a drawing of its own. The sizes are read at the first picture, in
 * one query for all that the page's text names: a page of aha00a.com has fifty-one, each in a cell.
 *
 * A picture goes by what does not change: its address on another server, the path of one of the
 * wiki's own files, an attachment's object key. The address an attachment is drawn with is signed
 * anew for each reader.
 */
class PagePictures {
  private var text: Option[String] = None
  private var sizes: Option[Map[String, PictureFile.Size]] = None
  // Of the attachments the text names, which were deleted: the keys asked about, each with its answer.
  private var deleted: Option[Map[String, Boolean]] = None
  private val drawnHere = mutable.LinkedHashSet[String]()

  /** `f`, which draws `text`. Only the outermost says what the page's text is: one inside it draws a part. */
  def whileDrawing[A](text: String)(f: => A): A =
    if (this.text.isDefined) f
    else {
      this.text = Some(text)
      try f
      finally {
        this.text = None
        this.sizes = None
        this.deleted = None
      }
    }

  /** How large the picture that goes by `name` is, when that is known. */
  def sizeOf(name: String)(implicit wikiContext: ContextWikiPage): Option[PictureFile.Size] = text.flatMap { text =>
    drawnHere += name
    if (sizes.isEmpty) sizes = Some(read(namesIn(text).distinct.take(PictureSize.MaxAtATime).toSeq))
    sizes.flatMap(_.get(name))
  }

  /**
   * Whether the attachment of this key was deleted. A kept one (AttachmentLogic.trashAlone, and a
   * deleted page's) still has its object in S3, and a text that names it is not to hand it out;
   * one deleted for good has none, and an address signed for it is a picture that does not come.
   * Either way the text draws a note in its place.
   *
   * One query for all the attachments the page's text names, as the sizes. One for the key alone
   * when the text does not name it -- it is drawn from another page's text -- or when no page is
   * being drawn.
   */
  def isDeleted(objectKey: String)(implicit wikiContext: ContextWikiPage): Boolean = {
    for (text <- text if deleted.isEmpty) {
      val named = attachmentsIn(text).toSeq.distinct
      val among = readDeleted(named)
      deleted = Some(named.map(key => key -> among.contains(key)).toMap)
    }
    deleted.flatMap(_.get(objectKey)).getOrElse(readDeleted(Seq(objectKey)).nonEmpty)
  }

  private def readDeleted(objectKeys: Seq[String])(implicit wikiContext: ContextWikiPage): Set[String] =
    if (objectKeys.isEmpty) Set.empty
    else wikiContext.withConnection { implicit connection => Attachment.selectDeletedObjectKeysAmong(wikiContext.site.seq, objectKeys) }.toSet

  /** The pictures drawn so far that somebody has to be asked about, which is all but the wiki's own files. */
  def drawn: Seq[String] = drawnHere.toSeq.filterNot(isOwnFile)

  private def isOwnFile(name: String): Boolean = name.startsWith(PublicAsset.Root)

  // Every macro the text has, also one that a code block only shows. It is looked for here and not
  // asked for anywhere: what is asked for is what was drawn.
  private def namesIn(text: String)(implicit wikiContext: ContextWikiPage): Iterator[String] =
    MacroImage.regexInText.findAllMatchIn(text).flatMap(m => MacroImage.nameOf(PictureTag.parseArgument(m.group(1))._1)) ++ attachmentsIn(text)

  private def attachmentsIn(text: String)(implicit wikiContext: ContextWikiPage): Iterator[String] =
    MacroAttachment.regexInText.findAllMatchIn(text).map(m => MacroAttachment.objectKeyOf(PictureTag.parseArgument(m.group(1))._1))

  private def read(names: Seq[String])(implicit wikiContext: ContextWikiPage): Map[String, PictureFile.Size] = {
    val (own, others) = names.partition(isOwnFile)
    val asked: Map[String, PictureFile.Size] = if (others.isEmpty) Map.empty else wikiContext.withConnection { implicit connection => PictureSize.select(others) }
    asked ++ own.flatMap(name => PublicAsset.pictureSizeOf(name.stripPrefix(PublicAsset.Root)).map(name -> _))
  }
}
