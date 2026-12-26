package com.aha00a.controllers

import anorm.SQL
import anorm.SqlParser.long
import com.aha00a.tests.TestApplication
import com.aha00a.tests.TestSchema
import logics.SessionLogic
import org.scalatest.BeforeAndAfterAll
import org.scalatestplus.play.PlaySpec
import org.scalatestplus.play.guice.GuiceOneAppPerSuite
import play.api.Application
import play.api.cache.SyncCacheApi
import play.api.db.Database
import play.api.inject.bind
import play.api.inject.guice.GuiceApplicationBuilder
import play.api.mvc.Result
import play.api.test.CSRFTokenHelper._
import play.api.test.FakeRequest
import play.api.test.Helpers._

import java.net.URLEncoder
import java.nio.charset.StandardCharsets
import scala.concurrent.Future

/**
 * Joining another account to the one that is logged in, by an e-mail of it: a page that asks, and then
 * the joining. Neither does anything unless Google has just said that the e-mail is the reader's, which
 * the session holds (`sessionKeyPendingMergeEmail`): an account could be had by its address otherwise.
 */
class AccountMergeEmailSpec extends PlaySpec with GuiceOneAppPerSuite with BeforeAndAfterAll {

  override def fakeApplication(): Application =
    GuiceApplicationBuilder()
      .configure(TestApplication.baseConfiguration(TestApplication.randomDbName("account_merge")))
      .overrides(bind[SyncCacheApi].toInstance(new TestApplication.TestSyncCacheApi))
      .build()

  private def db: Database = app.injector.instanceOf[Database]

  override def beforeAll(): Unit = {
    super.beforeAll()
    db.withConnection { implicit connection =>
      TestSchema.createAll()
      Seq(
        "INSERT INTO Site (seq, name, abbr) VALUES (1, 'SiteA', 'SiteA')",
        "INSERT INTO `User` (seq, nickname) VALUES (10, 'alice'), (11, 'bob')",
        "INSERT INTO UserEmail (`user`, email, isPrimary) VALUES (10, 'alice@example.com', 1), (11, 'bob@example.com', 1)",
      ).foreach(sql => SQL(sql).execute())
    }
    TestApplication.resetMemoryCaches()
  }

  private val alice = Seq(SessionLogic.sessionKeySeq -> "10", SessionLogic.sessionKeyNickname -> "alice")
  private def shownToBeHers(email: String) = SessionLogic.sessionKeyPendingMergeEmail -> email

  private def ask(email: String, session: Seq[(String, String)]): Future[Result] =
    route(app, FakeRequest(GET, "/account/email/merge?email=" + URLEncoder.encode(email, StandardCharsets.UTF_8)).withSession(session: _*).withCSRFToken).get
  private def join(email: String, session: Seq[(String, String)]): Future[Result] =
    route(app, FakeRequest(POST, "/account/email/merge").withFormUrlEncodedBody("email" -> email).withSession(session: _*)).get

  private def said(answer: Future[Result]): (Option[String], Option[String], Option[String]) =
    (redirectLocation(answer), flash(answer).get("error"), flash(answer).get("success"))

  private def users: Seq[Long] = db.withConnection { implicit connection =>
    SQL("SELECT seq FROM `User` ORDER BY seq").as(long("seq").*)
  }

  // The page that asks, and the joining. What refuses one refuses the other.
  for ((step, take) <- Seq[(String, (String, Seq[(String, String)]) => Future[Result])]("Asking" -> ask _, "Joining" -> join _)) {
    step should {
      "send whoever is not logged in to the login" in {
        said(take("bob@example.com", Seq(shownToBeHers("bob@example.com")))) mustBe ((Some("/login"), Some("Login required."), None))
      }

      "be refused for an e-mail Google has not just said is the reader's" in {
        for (session <- Seq(alice, alice :+ shownToBeHers("carol@example.com")))
          said(take("bob@example.com", session)) mustBe ((Some("/account"), Some("Google email verification is required before merge."), None))
      }

      "have nothing to do for an e-mail that is the reader's already, and forget that it was shown" in {
        val answer = take("alice@example.com", alice :+ shownToBeHers("alice@example.com"))
        said(answer) mustBe ((Some("/account"), None, Some("Email is already connected.")))
        await(answer).newSession.map(_.data) mustBe Some(alice.toMap)
      }

      "have nothing to join for an e-mail no account has" in {
        said(take("nobody@example.com", alice :+ shownToBeHers("nobody@example.com"))) mustBe
          ((Some("/account"), Some("Email is not connected to another account."), None))
      }

      "be refused without an e-mail" in {
        said(take("", alice)) mustBe ((Some("/account"), Some("Email is required."), None))
      }
    }
  }

  "The two, one after the other" should {
    "name the other account, and then make it the reader's" in {
      val session = alice :+ shownToBeHers("bob@example.com")
      val page = ask("bob@example.com", session)
      status(page) mustBe OK
      contentAsString(page) must (include ("bob@example.com") and include ("<strong>bob</strong>"))
      users mustBe Seq(10L, 11L)

      val joined = join("bob@example.com", session)
      said(joined) mustBe ((Some("/account"), None, Some("Accounts were merged.")))
      await(joined).newSession.map(_.data) mustBe Some(alice.toMap)
      users mustBe Seq(10L)
    }
  }
}
