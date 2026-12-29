package com.aha00a.tests

import play.api.db.Database
import play.api.db.TransactionIsolationLevel

import java.lang.reflect.InvocationHandler
import java.lang.reflect.InvocationTargetException
import java.lang.reflect.Method
import java.lang.reflect.Proxy
import java.sql.Connection
import java.sql.SQLSyntaxErrorException
import java.sql.SQLTransactionRollbackException
import java.sql.Savepoint
import javax.sql.DataSource
import scala.collection.mutable

/**
 * A stand-in for what the database does to the transaction it picks as a deadlock victim. H2 is
 * what the specs run on, and it is one connection (TestApplication.baseConfiguration), so no
 * spec can bring two transactions to wait for each other.
 *
 * What it does is what production's did on 2026-12-30, read off the log and the database's own
 * record of that deadlock: the statement fails with error 1213, every write of the transaction is
 * undone, and its savepoints are gone -- going back to one answers error 1305, «SAVEPOINT ... does
 * not exist». The connection stays open, and the next statement on it begins a new transaction.
 */
object DeadlockVictim {
  def deadlock: SQLTransactionRollbackException =
    new SQLTransactionRollbackException("Deadlock found when trying to get lock; try restarting transaction", "40001", 1213)

  /** `underlying`, made the victim at each statement `victimAt` says so for. */
  def connection(underlying: Connection)(victimAt: String => Boolean): Connection = {
    val savepoints = mutable.Set[Savepoint]()
    proxy(underlying) {
      case (method, Array(sql: String, _*)) if method.getName == "prepareStatement" && victimAt(sql) =>
        underlying.rollback()
        savepoints.clear()
        throw deadlock
      case (method, null) if method.getName == "setSavepoint" =>
        val savepoint = underlying.setSavepoint()
        savepoints += savepoint
        savepoint
      case (method, Array(savepoint: Savepoint)) if method.getName == "rollback" && !savepoints.contains(savepoint) =>
        throw new SQLSyntaxErrorException(s"SAVEPOINT ${savepoint.getSavepointId} does not exist", "42000", 1305)
    }
  }

  /**
   * `underlying`, with the connection of every `withTransaction` made the victim at such a
   * statement. Written out, where the connection is a proxy: a proxy may throw only what the
   * method it stands for declares, and a Scala method declares nothing.
   */
  def database(underlying: Database)(victimAt: String => Boolean): Database = new Database {
    override def name: String = underlying.name
    override def dataSource: DataSource = underlying.dataSource
    override def url: String = underlying.url
    override def getConnection(): Connection = underlying.getConnection()
    override def getConnection(autocommit: Boolean): Connection = underlying.getConnection(autocommit)
    override def withConnection[A](block: Connection => A): A = underlying.withConnection(block)
    override def withConnection[A](autocommit: Boolean)(block: Connection => A): A = underlying.withConnection(autocommit)(block)
    override def withTransaction[A](block: Connection => A): A =
      underlying.withTransaction(c => block(connection(c)(victimAt)))
    override def withTransaction[A](isolationLevel: TransactionIsolationLevel)(block: Connection => A): A =
      underlying.withTransaction(isolationLevel)(c => block(connection(c)(victimAt)))
    override def shutdown(): Unit = underlying.shutdown()
  }

  /** Everything `intercept` does not answer goes to `underlying` as it came. */
  private def proxy(underlying: Connection)(intercept: PartialFunction[(Method, Array[AnyRef]), AnyRef]): Connection = {
    val handler: InvocationHandler = (_, method, args) =>
      intercept.applyOrElse[(Method, Array[AnyRef]), AnyRef]((method, args), _ =>
        try method.invoke(underlying, (if (args == null) Array.empty[AnyRef] else args): _*)
        catch { case e: InvocationTargetException => throw e.getCause })
    Proxy.newProxyInstance(getClass.getClassLoader, Array(classOf[Connection]), handler).asInstanceOf[Connection]
  }
}
