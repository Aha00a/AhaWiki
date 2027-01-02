package logics

import anorm.SQL
import anorm.SqlParser.str
import anorm.~
import com.aha00a.tests.TestApplication
import com.aha00a.tests.TestSchema
import logics.AttachmentLogic.MoveFailed
import logics.AttachmentLogic.Store
import models.tables.PictureSize
import org.scalatest.freespec.AnyFreeSpec
import play.api.db.Database
import play.api.db.Databases

import java.io.IOException
import java.sql.Connection
import scala.collection.mutable.ListBuffer

/**
 * A page is renamed and its attachments go with it (AttachmentLogic.moveWithPage). S3 has no
 * transaction, so what these specs hold is the order: copy, then the rows, then -- committed --
 * the files under the old name; and whatever fails, no row names a file that is not there and no
 * copy is left where nothing names it. S3 is stood in for by a list of what was asked of it; what
 * the real one answers a copy with is S3LogicSpec's, and the canary's.
 */
class AttachmentMoveSpec extends AnyFreeSpec {
  private val a = "Attachment/1/Old/a.png/a.2026-01-01T00-00-00.png"
  private val pasted = "Attachment/1/Old/clipboard/clipboard.2026-01-02T00-00-00.png"
  private val aMoved = "Attachment/1/New/a.png/a.2026-01-01T00-00-00.png"
  private val pastedMoved = "Attachment/1/New/clipboard/clipboard.2026-01-02T00-00-00.png"

  "moveWithPage" - {
    "copies each file under the new name, writes the rows after them, and deletes the old files once that is committed" in withDatabase { database =>
      insert(database, "Old", a)
      insert(database, "Old", pasted)
      database.withConnection { implicit connection => PictureSize.want(Seq(a), java.time.LocalDateTime.now()); PictureSize.answered(a, Some(PictureFile.Size(640, 480)), java.time.LocalDateTime.now()) }
      val s3 = new FakeS3
      var inside = Seq.empty[String]

      val moved = AfterCommit.withTransaction(database) { implicit after => implicit connection =>
        val count = AttachmentLogic.moveWithPage(1, "Old", "New", s3.store)
        inside = s3.asked.toSeq
        count
      }

      assert(moved === 2)
      // Nothing is deleted while the rows can still be rolled back.
      assert(inside.sorted === Seq(s"copy $a $aMoved", s"copy $pasted $pastedMoved").sorted)
      assert(s3.asked.last === s"delete ${Seq(a, pasted).sorted.mkString(" ")}")
      assert(rows(database) === Seq(s"New $aMoved Uploaded", s"New $pastedMoved Uploaded"))
      // What was known of the picture is known of it where it is now: the page has its place at once.
      database.withConnection { implicit connection =>
        assert(PictureSize.select(Seq(a, aMoved)) === Map(aMoved -> PictureFile.Size(640, 480)))
      }
    }

    "leaves alone another page's files, a deleted file and an upload still under way" in withDatabase { database =>
      insert(database, "Old", a)
      insert(database, "Other", "Attachment/1/Other/b.png/b.2026-01-01T00-00-00.png")
      insert(database, "Old", "Attachment/1/Old/gone.png/gone.2026-01-01T00-00-00.png", status = "Deleted", deleted = true)
      insert(database, "Old", "Attachment/1/Old/coming.png/coming.2026-01-03T00-00-00.png", status = "Initiated")
      val s3 = new FakeS3

      val moved = AfterCommit.withTransaction(database) { implicit after => implicit connection => AttachmentLogic.moveWithPage(1, "Old", "New", s3.store) }

      assert(moved === 1)
      assert(s3.asked.toSeq === Seq(s"copy $a $aMoved", s"delete $a"))
      assert(rows(database) === Seq(
        s"New $aMoved Uploaded",
        "Old Attachment/1/Old/coming.png/coming.2026-01-03T00-00-00.png Initiated",
        "Old Attachment/1/Old/gone.png/gone.2026-01-01T00-00-00.png Deleted",
        "Other Attachment/1/Other/b.png/b.2026-01-01T00-00-00.png Uploaded",
      ))
    }

    // Restoring it puts it on the page, whatever the page is called by then (AttachmentLogic.trashAlone).
    "takes along a file that was deleted by itself and is kept, and does not count it among the page's" in withDatabase { database =>
      insert(database, "Old", a)
      insert(database, "Old", pasted)
      database.withConnection { implicit connection => AttachmentLogic.trashAlone(pasted, None) }
      // A deleted page's file, under the name the page had: that page's, and left where it is.
      insert(database, "Old", "Attachment/1/Old/earlier.png/earlier.2025-01-01T00-00-00.png")
      database.withConnection { implicit connection =>
        SQL("INSERT INTO DeletedPage (seq, site, name, dateDeleted, viaApi, lastRevision, revisionCount) VALUES (7, 1, 'Old', NOW(), FALSE, 1, 1)").execute()
        SQL("UPDATE Attachment SET status = 'Trashed', deletedPage = 7, dateDeleted = NOW() WHERE objectKey LIKE '%earlier%'").execute()
      }
      val s3 = new FakeS3

      val moved = AfterCommit.withTransaction(database) { implicit after => implicit connection => AttachmentLogic.moveWithPage(1, "Old", "New", s3.store) }

      assert(moved === 1)
      assert(rows(database) === Seq(
        s"New $aMoved Uploaded",
        s"New $pastedMoved Trashed",
        "Old Attachment/1/Old/earlier.png/earlier.2025-01-01T00-00-00.png Trashed",
      ))
      assert(s3.asked.toSeq.filter(_.startsWith("copy")).sorted === Seq(s"copy $a $aMoved", s"copy $pasted $pastedMoved").sorted)
    }

    "asks S3 for nothing when the two names have one prefix, and moves the rows" in withDatabase { database =>
      insert(database, "A B", "Attachment/1/A_B/a.png/a.2026-01-01T00-00-00.png")
      val s3 = new FakeS3

      val moved = AfterCommit.withTransaction(database) { implicit after => implicit connection => AttachmentLogic.moveWithPage(1, "A B", "A_B", s3.store) }

      assert(moved === 1)
      assert(s3.asked.isEmpty)
      assert(rows(database) === Seq("A_B Attachment/1/A_B/a.png/a.2026-01-01T00-00-00.png Uploaded"))
    }

    "does nothing for a page without attachments" in withDatabase { database =>
      val s3 = new FakeS3
      val moved = AfterCommit.withTransaction(database) { implicit after => implicit connection => AttachmentLogic.moveWithPage(1, "Old", "New", s3.store) }
      assert(moved === 0)
      assert(s3.asked.isEmpty)
    }

    "writes no row when a copy fails, and deletes the copies it made" in withDatabase { database =>
      insert(database, "Old", a)
      insert(database, "Old", pasted)
      val s3 = new FakeS3(failCopyOf = Some(pasted))

      val failed = intercept[MoveFailed](AfterCommit.withTransaction(database) { implicit after => implicit connection =>
        AttachmentLogic.moveWithPage(1, "Old", "New", s3.store)
      })

      assert(failed.message === "The page was not renamed: its attachment clipboard.png could not be moved.")
      assert(!failed.taken)
      assert(rows(database) === Seq(s"Old $a Uploaded", s"Old $pasted Uploaded"))
      // The one that failed is deleted too: a copy that answers with an error may have been made.
      // And nothing under the old name, whichever of the two was copied first.
      val deletes = s3.asked.toSeq.filter(_.startsWith("delete"))
      assert(deletes.size === 1 && deletes.head.contains(pastedMoved))
      assert(!deletes.head.contains("/Old/"))
    }

    "deletes the copies when the transaction is rolled back by something after it, and not the files" in withDatabase { database =>
      insert(database, "Old", a)
      val s3 = new FakeS3

      assertThrows[IllegalStateException](AfterCommit.withTransaction(database) { implicit after => implicit connection =>
        AttachmentLogic.moveWithPage(1, "Old", "New", s3.store)
        throw new IllegalStateException("the rename failed further on")
      })

      assert(s3.asked.toSeq === Seq(s"copy $a $aMoved", s"delete $aMoved"))
      assert(rows(database) === Seq(s"Old $a Uploaded"))
    }

    // The key is unique in the table, whatever became of its file, and a copy replaces what is there.
    "refuses before it asks S3 for anything when a place is taken, by a deleted file's row too" in withDatabase { database =>
      insert(database, "Old", a)
      insert(database, "New", aMoved, status = "Deleted", deleted = true)
      val s3 = new FakeS3

      val failed = intercept[MoveFailed](AfterCommit.withTransaction(database) { implicit after => implicit connection =>
        AttachmentLogic.moveWithPage(1, "Old", "New", s3.store)
      })

      assert(failed.taken)
      assert(failed.message === "The page was not renamed: a file is already stored where its attachment a.png would go.")
      assert(s3.asked.isEmpty)
      assert(rows(database) === Seq(s"New $aMoved Deleted", s"Old $a Uploaded"))
    }
  }

  /** S3, as a list of what it was asked. */
  private class FakeS3(failCopyOf: Option[String] = None) {
    val asked: ListBuffer[String] = ListBuffer()
    val store: Store = Store(
      copy = (from, to) => {
        asked += s"copy $from $to"
        if (failCopyOf.contains(from)) throw new IOException("S3 did not answer")
      },
      delete = objectKeys => { asked += s"delete ${objectKeys.sorted.mkString(" ")}"; () },
    )
  }

  private def insert(database: Database, pageName: String, objectKey: String, status: String = "Uploaded", deleted: Boolean = false): Unit =
    database.withConnection { implicit connection =>
      val originalFilename = objectKey.split('/')(3)
      SQL(
        s"""INSERT INTO Attachment
           |  (site, pageName, originalFilename, storedFilename, bucket, objectKey, contentType, fileSize, status, dateDeleted)
           |VALUES
           |  (1, '$pageName', '${if (originalFilename == "clipboard") "clipboard.png" else originalFilename}', 'x.png', 'b', '$objectKey', 'image/png', 1, '$status', ${if (deleted) "NOW()" else "NULL"})""".stripMargin
      ).execute()
      ()
    }

  private def rows(database: Database): Seq[String] = database.withConnection { implicit connection: Connection =>
    SQL("SELECT pageName, objectKey, status FROM Attachment ORDER BY pageName, objectKey")
      .as((str("pageName") ~ str("objectKey") ~ str("status")).map { case pageName ~ objectKey ~ status => s"$pageName $objectKey $status" }.*)
  }

  private def withDatabase(f: Database => Unit): Unit = {
    val database = Databases("org.h2.Driver", TestApplication.h2Url(TestApplication.randomDbName("attachment_move")))
    try {
      database.withConnection { implicit connection =>
        TestSchema.createAll()
        SQL("INSERT INTO Site (seq, name, abbr) VALUES (1, 'SiteA', 'SiteA')").execute()
      }
      f(database)
    } finally database.shutdown()
  }
}
