package com.aha00a.logics

import com.aha00a.tests.DeadlockVictim.deadlock
import com.aha00a.tests.TestApplication
import logics.AfterCommit
import org.scalatest.freespec.AnyFreeSpec
import play.api.db.Database
import play.api.db.Databases

import java.sql.SQLTransactionRollbackException
import scala.collection.mutable.ListBuffer

/**
 * A request that renames or deletes a page takes out the page's derived rows in its transaction,
 * and the calculation of a page like it may be writing the same rows just then. The database rolls
 * one of the two back, and of the two the request is the lighter. Until 2026-12-30 that was its
 * answer, a 500; since then its block is run again. These specs stand in for the database with a
 * block that fails the way a victim does (DeadlockVictim has what that is).
 */
class AfterCommitSpec extends AnyFreeSpec {
  "withTransaction" - {
    "runs the block again when its transaction was the deadlock victim, and answers with the second run" in withDatabase { database =>
      val done = ListBuffer[String]()
      var runs = 0
      val answer = AfterCommit.withTransaction(database) { after => connection =>
        runs += 1
        val run = runs
        connection.createStatement().execute(s"INSERT INTO T VALUES ($run)")
        after { done += s"committed $run"; () }
        after.always { done += s"ended $run"; () }
        after.whenRolledBack { done += s"rolled back $run"; () }
        if (run == 1) throw deadlock
        s"answer $run"
      }
      assert(answer === "answer 2")
      // What the first run wrote went with its transaction, and so did what it meant to do once
      // committed. What it meant to do either way -- empty a cache it may have filled -- was done,
      // and so was what it meant to take back if it failed: a file it had copied outside the database.
      assert(rows(database) === Seq(2))
      assert(done.toSeq === Seq("rolled back 1", "ended 1", "ended 2", "committed 2"))
    }

    "gives up after three runs and lets the deadlock through, with nothing written" in withDatabase { database =>
      val done = ListBuffer[String]()
      var runs = 0
      assertThrows[SQLTransactionRollbackException](AfterCommit.withTransaction(database) { after => connection =>
        runs += 1
        connection.createStatement().execute(s"INSERT INTO T VALUES ($runs)")
        after { done += "committed"; () }
        after.always { done += "ended"; () }
        throw deadlock
      })
      assert(runs === 3)
      assert(rows(database) === Seq.empty)
      assert(done.toSeq === Seq("ended", "ended", "ended"))
    }

    "does not run the block again for any other failure" in withDatabase { database =>
      var runs = 0
      assertThrows[IllegalStateException](AfterCommit.withTransaction(database) { _ => _ =>
        runs += 1
        throw new IllegalStateException("something else")
      })
      assert(runs === 1)
    }

    "runs what was to be taken back only when the block fails, before what runs either way" in withDatabase { database =>
      val done = ListBuffer[String]()
      AfterCommit.withTransaction(database) { after => _ =>
        after.whenRolledBack { done += "rolled back"; () }
        after.always { done += "ended"; () }
      }
      assert(done.toSeq === Seq("ended"))

      done.clear()
      assertThrows[IllegalStateException](AfterCommit.withTransaction(database) { after => _ =>
        after.whenRolledBack { done += "rolled back"; () }
        after.always { done += "ended"; () }
        throw new IllegalStateException("something else")
      })
      assert(done.toSeq === Seq("rolled back", "ended"))
    }
  }

  private def rows(database: Database): Seq[Int] = database.withConnection { connection =>
    val result = connection.createStatement().executeQuery("SELECT v FROM T ORDER BY v")
    Iterator.continually(result).takeWhile(_.next()).map(_.getInt(1)).toList
  }

  private def withDatabase(f: Database => Unit): Unit = {
    val database = Databases("org.h2.Driver", TestApplication.h2Url(TestApplication.randomDbName("after_commit")))
    try {
      database.withConnection(_.createStatement().execute("CREATE TABLE T (v INT)"))
      f(database)
    } finally database.shutdown()
  }
}
