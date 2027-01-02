package logics

import models.tables.Attachment
import models.tables.PictureSize
import play.api.Logging
import software.amazon.awssdk.services.s3.model.ListObjectsV2Request

import java.sql.Connection
import java.time.LocalDateTime
import java.time.format.DateTimeFormatter
import scala.collection.mutable.ListBuffer
import scala.jdk.CollectionConverters._
import scala.util.Failure
import scala.util.Success
import scala.util.Try
import scala.util.control.NonFatal

/**
 * Where attachments live in S3, and the operations that walk that layout.
 *
 * The key layout is `Attachment/<siteSeq>/<pageName>/...`, with every segment sanitized the
 * same way. That layout is one fact: a reader that builds the prefix differently from the
 * writer finds nothing, and the mismatch does not show up until an attachment goes missing.
 * The writer's full key ([[objectKey]]) is built here for that reason, from the same page
 * prefix the listing reads; until 2026-10-04 it was a private method of `WikiAttachment`.
 *
 * The list and delete operations lived in both `Wiki` and `ApiV1` and had already drifted —
 * only the `ApiV1` copy checked whether S3 was configured. The guarded behaviour is the one
 * kept here, so an unconfigured S3 now yields "no attachments" instead of throwing on a
 * client with an empty region.
 */
object AttachmentLogic extends Logging {
  val Root: String = "Attachment"

  /**
   * The largest request body the two upload routes accept: the whole multipart body, so the file
   * itself has to be a few hundred bytes smaller. A larger body is answered with 413 before the
   * action runs.
   *
   * Without it the routes took Play's `play.http.parser.maxDiskBuffer`, 10MB, and a 15MB PDF got
   * 413. That setting is not raised instead because it is every route's limit for a body parsed
   * to disk; only these two have a reason to take a large one.
   *
   * The clipboard route shares it rather than keeping 10MB: the same users, under the same
   * permission, can already put any file of this size in the same bucket through the other
   * route, so a lower limit there would protect nothing and only refuse a large screenshot.
   *
   * The reverse proxy in front has a body limit of its own and must allow at least this much.
   * Where it is set is the operations side's fact; the wiki page Dev Attachment points to it.
   */
  val MaxUploadRequestBytes: Long = 50L * 1024 * 1024

  private val pathSegmentSanitizerRegex: String =
    "[^\\p{IsHangul}\\p{IsHan}\\p{IsHiragana}\\p{IsKatakana}a-zA-Z0-9._-]"

  private val listMaxKeys: Int = 200

  private val timestampFormatter: DateTimeFormatter = DateTimeFormatter.ofPattern("yyyy-MM-dd'T'HH-mm-ss")

  def sanitizePathSegment(v: String): String = {
    val sanitized = v.replaceAll(pathSegmentSanitizerRegex, "_")
    if (sanitized.nonEmpty) sanitized else "_"
  }

  def sitePrefix(siteSeq: Long): String = s"$Root/$siteSeq/"

  /** Whether `name` is an object key rather than an address, where a picture goes by either (PagePictures). */
  def isObjectKey(name: String): Boolean = name.startsWith(s"$Root/")

  /**
   * How a page names one of its site's attachments as its image (`PageMeta.image`): `attachment:`
   * and the object key without the site prefix. The address is signed when it is handed out, so
   * the stored name never expires.
   *
   * Both directions are here because until 2026-11-21 each was written out where it was used --
   * the writing side in MacroAttachment and PageLogic, the reading side in Api -- each spelling the
   * site prefix itself, one as `Root` and one as the literal `"Attachment/"`.
   */
  val UriScheme: String = "attachment:"

  def isUri(value: String): Boolean = value.startsWith(UriScheme)

  def toUri(siteSeq: Long, objectKey: String): String =
    s"$UriScheme${objectKey.stripPrefix(sitePrefix(siteSeq))}"

  def objectKeyFromUri(siteSeq: Long, uri: String): Option[String] =
    Option(uri).filter(isUri).map(value => s"${sitePrefix(siteSeq)}${value.stripPrefix(UriScheme)}")

  def pagePrefix(siteSeq: Long, pageName: String): String =
    s"${sitePrefix(siteSeq)}${sanitizePathSegment(pageName)}/"

  /**
   * The key an upload is stored under: the page prefix, the file's name, then the name again with
   * the upload time before the extension. The time is what keeps a second upload of the same file
   * from replacing the first.
   */
  def objectKey(siteSeq: Long, pageName: String, originalFileName: String, extension: String, now: LocalDateTime = LocalDateTime.now()): String = {
    val sanitizedOriginalFileName = sanitizePathSegment(originalFileName)
    val sanitizedExtension = sanitizePathSegment(extension).toLowerCase
    val sanitizedOriginalFileNameWithoutExtension = {
      val stripped = sanitizedOriginalFileName.stripSuffix(s".$sanitizedExtension")
      if (stripped.nonEmpty) stripped else sanitizedOriginalFileName
    }
    s"${pagePrefix(siteSeq, pageName)}$sanitizedOriginalFileName/$sanitizedOriginalFileNameWithoutExtension.${now.format(timestampFormatter)}.$sanitizedExtension"
  }

  /** One page's S3 listing: the prefix it covers, the keys found, and whether S3 stopped short of the end. */
  case class PageListing(prefix: String, keys: Seq[String], truncated: Boolean)

  /** None when S3 is not configured. */
  def listPageObjects(siteSeq: Long, pageName: String)(implicit applicationConf: ApplicationConf): Option[PageListing] = {
    if (!S3Logic.isConfigured(applicationConf)) {
      None
    } else {
      val prefix = pagePrefix(siteSeq, pageName)
      val request = ListObjectsV2Request.builder()
        .bucket(S3Logic.bucket(applicationConf))
        .prefix(prefix)
        .maxKeys(listMaxKeys)
        .build()
      val response = S3Logic.client(applicationConf).listObjectsV2(request)
      val keys = response.contents().asScala.toSeq
        .map(_.key)
        .filter(key => key != null && key.nonEmpty && !key.endsWith("/"))
      // isTruncated is a java.lang.Boolean, and the SDK leaves it null when S3 sent no IsTruncated.
      Some(PageListing(prefix, keys, truncated = Option(response.isTruncated).exists(_.booleanValue)))
    }
  }

  def listPageObjectKeys(siteSeq: Long, pageName: String)(implicit applicationConf: ApplicationConf): Seq[String] =
    listPageObjects(siteSeq, pageName).map(_.keys).getOrElse(Seq.empty)

  /**
   * What the attachment list says about a row's object: `OK`, or `DB_ONLY` when there is reason to
   * think S3 does not have it.
   *
   * Signing a URL is local and says nothing about the object, so the page's listing decides — the
   * response reads it anyway, for `S3_ONLY`. A key is judged only by a listing that covers it: one
   * that S3 cut short may have stopped before it, and one for another prefix never looked. Either
   * way the row stays `OK`, as every row was before 2026-10-05.
   */
  def integrityStatus(objectKey: String, presigned: Boolean, listing: Option[PageListing]): String =
    if (!presigned) "DB_ONLY"
    else listing match {
      case Some(l) if !l.truncated && objectKey.startsWith(l.prefix) && !l.keys.contains(objectKey) => "DB_ONLY"
      case _ => "OK"
    }

  /**
   * A page is being deleted and kept as `deletedPage`: its attachments are kept with it.
   *
   * Rows are marked Trashed and their objects stay in S3, so a restore only flips the rows back
   * ([[models.tables.Attachment.restoreTrashed]]). An object under the page's prefix that no row
   * holds cannot be restored -- nothing would name it -- so it is deleted now, as every object was
   * before pages were kept (2026-11-16).
   *
   * Rows are marked only once those deletes have succeeded. Marking first would leave a row
   * pointing at an object a failed delete had half dealt with.
   */
  def trashPageAttachments(siteSeq: Long, pageName: String, deletedPage: Long)
                          (implicit connection: Connection, applicationConf: ApplicationConf): Either[String, Int] = {
    val objectKeysFromDb = Attachment.selectObjectKeysByPage(siteSeq, pageName).map(_.trim).filter(_.nonEmpty).toSet
    val objectKeysFromS3 = listPageObjectKeys(siteSeq, pageName).map(_.trim).filter(_.nonEmpty).distinct
    val rowless = objectKeysFromS3.filterNot(objectKeysFromDb.contains)
    val objectKeysToDelete = rowless.filterNot(heldElsewhere(siteSeq, pageName, rowless).contains)

    deleteObjects(pageName, objectKeysToDelete).map { _ =>
      Attachment.markTrashed(siteSeq, pageName, deletedPage)
    }
  }

  /** Where a file of the page `name` is once the page is `newName`: as far under the new page's prefix as it was under the old. */
  def keyAfterRename(siteSeq: Long, name: String, newName: String, objectKey: String): String = {
    val from = pagePrefix(siteSeq, name)
    if (objectKey.startsWith(from)) s"${pagePrefix(siteSeq, newName)}${objectKey.stripPrefix(from)}" else objectKey
  }

  /**
   * A page's attachments could not go with it, and the page is not renamed. The message is for
   * whoever asked; `taken` is for a place that already holds a file, and otherwise S3 failed.
   */
  final case class MoveFailed(message: String, taken: Boolean) extends RuntimeException(message)

  /** What a move asks of S3, so that a spec can stand in for it. */
  private[logics] final case class Store(copy: (String, String) => Unit, delete: Seq[String] => Unit)

  private def store(pageName: String)(implicit applicationConf: ApplicationConf): Store =
    if (!S3Logic.isConfigured(applicationConf)) Store((_, _) => (), _ => ())
    else Store(S3Logic.copyObject(applicationConf, _, _), objectKeys => { deleteObjects(pageName, objectKeys); () })

  /**
   * A page is renamed and its attachments go with it: each file to the same place under the new
   * name's prefix, its row after it. Answers how many.
   *
   * They have to, because the page's text names a file by what comes after the page's prefix
   * (`[[Attachment(a.png/a.….png)]]`, which is what an upload hands the editor) and the page that
   * draws it puts its own name in front. Until 2027-01-02 a rename moved neither file nor row: the
   * pictures of a renamed page were gone from it, the editor's list was empty, and deleting the
   * page kept nothing of them. Wiki page Dev Attachment, «이름을 바꾸면 첨부도 갑니다», has what was
   * counted that day.
   *
   * Call it before the transaction has written anything, as PageLogic.rename does: a copy is a
   * request to S3 for every file, one after another, and the rows written before them would be
   * locked for as long.
   *
   * S3 has no transaction, so the order is what makes it one. The files are copied first; if a
   * copy fails nothing is written, the copies made are deleted and [[MoveFailed]] goes up. If the
   * transaction is rolled back later, by anything, they are deleted then (`after.whenRolledBack`).
   * The files under the old name are deleted only once the rows are committed, and a delete that
   * fails there is logged and leaves a file no row names -- under a name that keeps the page's
   * rules of who may read it (PageLogic.rename).
   *
   * A file of the page that was deleted by itself and is kept (trashAlone) goes too, so that
   * restoring it puts it on the page, whatever the page is called by then.
   *
   * What does not move: an upload still under way, which finishes under the old name as every
   * upload did, and a file under the prefix that no row names, of which
   * no site had one when this was written. Nor is a text rewritten that names a file by its whole
   * key; none did.
   *
   * Two names of one prefix (`A B` and `A_B`) move the rows alone. A place that is taken -- the
   * same file name, uploaded the same second, under the other name -- refuses the rename: the key
   * is unique in the table, and a copy would replace the file that is there.
   */
  def moveWithPage(siteSeq: Long, name: String, newName: String)
                  (implicit connection: Connection, applicationConf: ApplicationConf, after: AfterCommit): Int =
    moveWithPage(siteSeq, name, newName, store(name))

  private[logics] def moveWithPage(siteSeq: Long, name: String, newName: String, store: Store)
                                  (implicit connection: Connection, after: AfterCommit): Int = {
    val moves = Attachment.selectToMoveWithPage(siteSeq, name).map(row => row -> keyAfterRename(siteSeq, name, newName, row.objectKey))
    val elsewhere = moves.filter { case (row, to) => to != row.objectKey }
    val taken = Attachment.selectObjectKeysAmong(elsewhere.map(_._2))
    if (taken.nonEmpty) {
      val names = elsewhere.collect { case (row, to) if taken.contains(to) => row.originalFilename }
      throw MoveFailed(s"The page was not renamed: a file is already stored where its attachment ${names.mkString(", ")} would go.", taken = true)
    }
    // Registered before the first copy, and a key is added before its copy is asked for: a copy
    // that fails may have been made all the same, and deleting what is not there does nothing.
    val copied = ListBuffer[String]()
    after.whenRolledBack(if (copied.nonEmpty) store.delete(copied.toSeq))
    for ((row, to) <- elsewhere) {
      copied += to
      try store.copy(row.objectKey, to)
      catch {
        case NonFatal(e) =>
          logger.error(s"Attachment copy failed, page not renamed. pageName=$name newName=$newName objectKey=${row.objectKey}", e)
          throw MoveFailed(s"The page was not renamed: its attachment ${row.originalFilename} could not be moved.", taken = false)
      }
    }
    for ((row, to) <- moves) {
      Attachment.moveToPage(row.seq, newName, to)
      if (to != row.objectKey) PictureSize.moved(row.objectKey, to)
    }
    if (elsewhere.nonEmpty) after(store.delete(elsewhere.map(_._1.objectKey)))
    // The page's attachments, as its list has them. A file deleted and kept went too, unsaid.
    moves.count(_._1.status != TrashedStatus)
  }

  /**
   * The keys of `objectKeys` that belong to something else and must be left alone: a live row of
   * another page, or a kept (deleted, restorable) page.
   *
   * listPageObjectKeys lists S3 by the sanitized page prefix, and sanitizing collapses distinct
   * names onto one prefix -- `A B` and `A_B` both become `A_B/` -- so the listing for one page
   * catches the other's objects. And a kept page's objects stay under its prefix, so a new page of
   * the same name lists them too.
   */
  def heldElsewhere(siteSeq: Long, pageName: String, objectKeys: Seq[String])(implicit connection: Connection): Set[String] =
    (Attachment.selectObjectKeysHeldByOtherPages(siteSeq, pageName, objectKeys) ++
      Attachment.selectTrashedObjectKeysAmong(siteSeq, objectKeys)).toSet

  private val TrashedStatus = "Trashed"

  sealed trait Failure
  case object NotFound extends Failure
  /** The page the file was of is not there: restored, it would be a file of no page. */
  case object PageGone extends Failure
  final case class S3Failure(message: String) extends Failure

  /**
   * One attachment is deleted, and kept: its row Trashed, its object where it was. A site admin
   * restores it or deletes it for good, as with a deleted page (PageTrashLogic) -- since
   * 2027-01-02, by the owner's word that a file should come back the way a page does. Until then
   * the object was deleted at once and nothing brought it back; the bucket keeps no old versions.
   *
   * What is kept is not handed out: the page's list leaves it out, and a text that still names it
   * draws a note in its place (MacroAttachment), as it does once the file is deleted for good.
   */
  def trashAlone(objectKey: String, deletedBy: Option[Long])(implicit connection: Connection): Int = Attachment.markTrashedAlone(objectKey, deletedBy)

  /** Puts a kept file back on its page, which has to be there. Answers what was kept: the caller has the page calculated again. */
  def restoreAlone(siteSeq: Long, seq: Long)(implicit connection: Connection, site: models.tables.Site): Either[Failure, models.tables.DeletedAttachment] =
    Attachment.selectTrashedAlone(siteSeq, seq) match {
      case None => Left(NotFound)
      case Some(kept) if models.tables.Page.selectLastRevisionNumber(kept.pageName).isEmpty => Left(PageGone)
      case Some(kept) =>
        Attachment.restoreTrashedAlone(siteSeq, seq)
        Right(kept)
    }

  /**
   * Deletes a kept file for good: the object from S3, then its row marked Deleted. If S3 fails the
   * file stays kept, to be tried again.
   */
  def purgeAlone(siteSeq: Long, seq: Long)(implicit connection: Connection, applicationConf: ApplicationConf): Either[Failure, String] =
    Attachment.selectTrashedAlone(siteSeq, seq) match {
      case None => Left(NotFound)
      case Some(kept) =>
        deleteObjects(kept.pageName, Seq(kept.objectKey)) match {
          case Left(message) => Left(S3Failure(message))
          case Right(_) =>
            Attachment.markDeleted(kept.objectKey)
            Right(kept.originalFilename)
        }
    }

  /** Deletes a kept page's attachment objects for good, then marks their rows Deleted. */
  def purgeTrashedAttachments(deletedPage: Long, pageName: String)
                             (implicit connection: Connection, applicationConf: ApplicationConf): Either[String, Int] = {
    val objectKeys = Attachment.selectTrashedObjectKeys(deletedPage)
    deleteObjects(pageName, objectKeys).map(_ => objectKeys.map(Attachment.markDeleted).sum)
  }

  private def deleteObjects(pageName: String, objectKeys: Seq[String])(implicit applicationConf: ApplicationConf): Either[String, Unit] = {
    val failedObjectKeys =
      if (!S3Logic.isConfigured(applicationConf)) {
        Seq.empty
      } else {
        objectKeys.flatMap { objectKey =>
          Try(S3Logic.deleteObject(applicationConf, objectKey)) match {
            case Success(_) => None
            case Failure(error) =>
              logger.error(s"Attachment object delete failed. pageName=$pageName objectKey=$objectKey", error)
              Some(objectKey)
          }
        }
      }
    if (failedObjectKeys.nonEmpty) Left(s"Attachment delete failed. pageName=$pageName failedObjectKeys=${failedObjectKeys.mkString(",")}")
    else Right(())
  }
}
