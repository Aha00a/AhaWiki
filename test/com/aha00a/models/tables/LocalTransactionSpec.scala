package com.aha00a.models.tables

import com.aha00a.tests.DeadlockVictim
import com.aha00a.tests.DeadlockVictim.deadlock
import com.aha00a.tests.TestApplication
import models.tables.LocalTransaction
import org.scalatest.freespec.AnyFreeSpec

import java.sql.Connection
import java.sql.DriverManager
import java.sql.SQLException
import java.sql.SQLSyntaxErrorException
import java.sql.SQLTransactionRollbackException

/** Two instances recalculate overlapping derived rows, and since each recalculation became one
  * transaction (2026-10-03) the database sometimes picks one of them as a deadlock victim. It says
  * what to do about that in the message -- "try restarting transaction" -- and for derived data
  * running the block again is always right. These specs stand in for the database with a block
  * that fails the way a victim does.
  */
class LocalTransactionSpec extends AnyFreeSpec {
  "retryingDeadlock" - {
    "runs the block again when it was the deadlock victim, and returns the second result" in {
      withConnection { implicit connection =>
        var runs = 0
        val result = LocalTransaction.retryingDeadlock {
          runs += 1
          if (runs == 1) throw deadlock
          "written"
        }
        assert(result === "written")
        assert(runs === 2)
        assert(connection.getAutoCommit)
      }
    }

    "gives up after three runs and lets the deadlock through" in {
      withConnection { implicit connection =>
        var runs = 0
        assertThrows[SQLTransactionRollbackException](LocalTransaction.retryingDeadlock { runs += 1; throw deadlock })
        assert(runs === 3)
        assert(connection.getAutoCommit)
      }
    }

    "does not run the block again for any other failure" in {
      withConnection { implicit connection =>
        var runs = 0
        assertThrows[SQLException](LocalTransaction.retryingDeadlock { runs += 1; throw new SQLException("something else") })
        assert(runs === 1)
      }
    }

    // A deadlock rolls back the whole transaction, not the savepoint, so the caller's earlier
    // writes are gone too: running only this block again would commit half of the caller's work.
    "does not run the block again inside a transaction the caller opened" in {
      withConnection { implicit connection =>
        connection.setAutoCommit(false)
        var runs = 0
        assertThrows[SQLTransactionRollbackException](LocalTransaction.retryingDeadlock { runs += 1; throw deadlock })
        assert(runs === 1)
      }
    }
  }

  // The 500 of 2026-12-30: a rename inside a request's transaction was the victim, and what the
  // log had was «SAVEPOINT ... does not exist», thrown by the way back to a savepoint the
  // database had already taken away.
  "inside a transaction the caller opened" - {
    "lets a deadlock through as a deadlock, though the savepoint to go back to went with it" in {
      withConnection { h2 =>
        h2.setAutoCommit(false)
        implicit val connection: Connection = DeadlockVictim.connection(h2)(_.startsWith("DELETE"))
        val thrown = intercept[SQLTransactionRollbackException](LocalTransaction {
          connection.prepareStatement("DELETE FROM Anything").executeUpdate()
        })
        assert(thrown.getErrorCode === 1213)
        assert(thrown.getSuppressed.map(_.getClass).toSeq === Seq(classOf[SQLSyntaxErrorException]))
      }
    }

    "goes back to the savepoint for any other failure, and keeps what the caller wrote before" in {
      withConnection { implicit connection =>
        connection.createStatement().execute("CREATE TABLE T (v INT)")
        connection.setAutoCommit(false)
        connection.createStatement().execute("INSERT INTO T VALUES (1)")
        assertThrows[IllegalStateException](LocalTransaction {
          connection.createStatement().execute("INSERT INTO T VALUES (2)")
          throw new IllegalStateException("something else")
        })
        connection.commit()
        val rows = connection.createStatement().executeQuery("SELECT v FROM T")
        assert(Iterator.continually(rows).takeWhile(_.next()).map(_.getInt(1)).toSeq === Seq(1))
      }
    }
  }

  private def withConnection(f: Connection => Unit): Unit = {
    Class.forName("org.h2.Driver")
    val connection = DriverManager.getConnection(TestApplication.h2Url(TestApplication.randomDbName("local_transaction")))
    try f(connection) finally connection.close()
  }
}
