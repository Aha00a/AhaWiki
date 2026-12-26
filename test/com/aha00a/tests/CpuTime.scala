package com.aha00a.tests

import java.lang.management.ManagementFactory
import scala.concurrent.duration._

/**
 * How long something takes by the processor's clock. The clock on the wall is no measure of a limit
 * in a spec: the computer may be busy with something else. On 2026-12-27 a check that two long
 * lines take less than ten seconds failed so, beside another build.
 */
object CpuTime {
  private val threads = ManagementFactory.getThreadMXBean

  /** What `f` gives, and how long this thread worked on it. What `f` leaves to other threads is not counted. */
  def of[A](f: => A): (A, FiniteDuration) = {
    val start = threads.getCurrentThreadCpuTime
    val result = f
    (result, (threads.getCurrentThreadCpuTime - start).nanos)
  }
}
