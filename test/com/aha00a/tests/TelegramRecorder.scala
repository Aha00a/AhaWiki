package com.aha00a.tests

import logics.TelegramLogic

import scala.collection.mutable
import scala.concurrent.ExecutionContext

/**
 * A TelegramLogic that keeps what it would have sent, for a spec to read. Nothing leaves the JVM:
 * it has neither settings nor a client to send with.
 *
 *     .overrides(bind[TelegramLogic].toInstance(telegram))
 */
class TelegramRecorder extends TelegramLogic(null, null, null)(ExecutionContext.parasitic) {

  /** One notice: its text as Telegram gets it, and the site's own chat, None for the global one alone. */
  case class Notice(text: String, siteChatId: Option[String])

  private val notices = mutable.Buffer.empty[Notice]

  /** Run as each notice goes out, for a spec that asks what was already true by then. */
  @volatile var onSend: () => Unit = () => ()

  override protected def send(message: String, siteChatId: Option[String]): Unit = {
    onSend()
    synchronized(notices += Notice(message, siteChatId))
  }

  /** What was sent since this was last asked, oldest first. */
  def take(): Seq[Notice] = synchronized {
    val taken = notices.toList
    notices.clear()
    taken
  }
}
