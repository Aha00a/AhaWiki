package com.aha00a.tests

import play.api.cache.SyncCacheApi

import scala.collection.concurrent.TrieMap
import scala.concurrent.duration.Duration
import scala.reflect.ClassTag

/**
 * The pieces every spec that boots a Play application needs.
 *
 * Four specs carried a byte-identical `TestSyncCacheApi` and near-identical Guice
 * configuration. What differed between them was worth keeping — `ApiV1FilterSpec` runs the
 * real filter chain on purpose — so the shared part is a starting map a spec adds to,
 * rather than a fixed configuration it has to accept whole.
 */
object TestApplication {

  /** In-memory stand-in: the real cache module is Redis, which tests do not run. */
  class TestSyncCacheApi extends SyncCacheApi {
    private val values = TrieMap.empty[String, Any]

    /** The keys something is kept under, for a spec that pins what a key is made of. */
    def keys: Set[String] = values.keySet.toSet

    /**
     * Forgets everything, for a spec that puts a page straight into the tables after something has
     * been drawn: the list of pages a reader may see is kept here, and would not have it.
     */
    def clear(): Unit = values.clear()

    override def set(key: String, value: Any, expiration: Duration): Unit =
      values.put(key, value)

    override def remove(key: String): Unit =
      values.remove(key)

    override def getOrElseUpdate[A](key: String, expiration: Duration)(orElse: => A)(implicit evidence$1: ClassTag[A]): A =
      values.getOrElseUpdate(key, orElse).asInstanceOf[A]

    override def get[T](key: String)(implicit evidence$2: ClassTag[T]): Option[T] =
      values.get(key).map(_.asInstanceOf[T])
  }

  /**
   * A database name no other spec will collide with.
   *
   * Specs run in the same JVM and `DB_CLOSE_DELAY=-1` keeps an in-memory database alive for
   * its whole life, so two specs sharing a name would share tables.
   */
  def randomDbName(prefix: String): String =
    s"${prefix}_${java.util.UUID.randomUUID().toString.replace("-", "")}"

  /**
   * `NON_KEYWORDS` lists words H2 reserves that are names here: `USER` is a table, and `VALUE`
   * is a column of `CalculatedSchemaOrg`. Until 2026-09-15 only `USER` was listed, and a spec
   * that rendered a page view failed on a query of that column before the page was drawn.
   * Harmless for specs that never touch either, so every spec gets both.
   */
  def h2Url(dbName: String): String =
    s"jdbc:h2:mem:$dbName;MODE=MySQL;NON_KEYWORDS=USER,VALUE;DB_CLOSE_DELAY=-1"

  /**
   * Configuration shared by every spec: H2 instead of MySQL, no evolutions, the module that
   * reaches for Redis disabled, and no scheduled jobs. Add to it or override a key to say how one
   * spec differs.
   *
   * The jobs took the one connection below from whatever a spec was asking for just then, and ask
   * other people's servers about pictures. Until 2026-12-27 ApplicationLifecycleHook stood in
   * `play.modules.disabled`, which does nothing: it is no module but a binding of Module.scala,
   * and the controllers want it. A job failed three tests of RenderLimitSpec that day.
   *
   * And a pool of one connection. A request that opens a second connection while it holds one
   * waits for itself and fails here, where a pool of ten in production waits only when ten
   * requests do it at once -- the deadlock of 2026-10-03. With this, every spec that serves a
   * request checks for it, not only SingleConnectionRenderSpec. Turning it on first, on
   * 2026-11-18, failed 36 tests in 11 specs; what they found is in the wiki page Dev Database.
   *
   * It gives up after five seconds: a request may have to wait for another thread's short use of
   * the connection -- the calculation of a page just saved or viewed, or the check whether it
   * needs one -- and that has to succeed, where waiting for oneself never does. It was one second
   * until 2026-12-27, when the first calculation of a JVM took two on a busy computer and the
   * request after it failed. Less than the twenty the test helpers wait for an answer, so that
   * what fails says it was the connection.
   */
  def baseConfiguration(dbName: String): Map[String, Any] = Map(
    "db.default.driver" -> "org.h2.Driver",
    "db.default.url" -> h2Url(dbName),
    "db.default.username" -> "sa",
    "db.default.password" -> "",
    "play.evolutions.db.default.enabled" -> false,
    "play.modules.disabled" -> Seq("play.api.cache.redis.RedisCacheModule"),
    "AhaWiki.schedule.enabled" -> false,
    "play.http.filters" -> "play.api.http.NoHttpFilters",
    "play.http.secret.key" -> "test-secret-key-for-testing-only",
    "AhaWiki.accessLog.sampleRate" -> 0,
    "db.default.hikaricp.maximumPoolSize" -> 1,
    "db.default.hikaricp.minimumIdle" -> 1,
    "db.default.hikaricp.connectionTimeout" -> 5000,
  )
  /**
   * The JVM-wide memory singletons survive across suites in one test JVM. A suite that
   * boots an application and serves a request leaves its own sites and permissions in
   * them, and the next suite silently reads that instead of its own database — sites the
   * spec inserted answer 404, pages that should be private come back readable. Call this
   * from `beforeAll` in every suite that boots an application.
   */
  def resetMemoryCaches(): Unit = {
    logics.AhaWikiCacheMemoryDomainSite.invalidate()
    logics.AhaWikiCacheMemoryPermission.clear()
    logics.AhaWikiCacheMemorySiteAdmin.clear()
  }
}
