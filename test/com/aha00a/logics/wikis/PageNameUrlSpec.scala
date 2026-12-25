package com.aha00a.logics.wikis

import com.aha00a.commons.utils.UriUtil
import logics.wikis.PageNameUrl
import org.scalatest.freespec.AnyFreeSpec
import play.api.libs.json.JsObject
import play.api.libs.json.Json

import java.nio.file.Files
import java.nio.file.Paths

/**
 * A page's address as the server spells it, held to the list the scripts are held to:
 * test/page-name-url.fixture.json, which test/page-name-url.test.mjs reads for
 * `AhaWiki.PageNameUrl.encode`. The rule runs in two places, so it is written twice, and the one
 * list is what keeps the two from coming apart (PageNameUrl has the history).
 */
class PageNameUrlSpec extends AnyFreeSpec {
  private case class Example(name: String, encoded: String)

  private val examples: Seq[Example] =
    Json.parse(Files.readAllBytes(Paths.get("test", "page-name-url.fixture.json"))).as[Seq[JsObject]]
      .map(o => Example((o \ "name").as[String], (o \ "encoded").as[String]))

  "the list is read" in {
    assert(examples.size > 20)
    assert(examples.exists(_.name == "schema:Movie"))
  }

  "a name is spelt as the list has it" in {
    examples.foreach(e => assert(PageNameUrl.encode(e.name) === e.encoded, e.name))
  }

  "a colon and a comma are written as they are, and no other mark that encodeURIComponent escapes" in {
    (0x20 until 0x7f).map(_.toChar.toString).foreach { mark =>
      val expected = if (mark == ":" || mark == ",") mark else UriUtil.encodeURIComponent(mark)
      assert(PageNameUrl.encode(mark) === expected, mark)
    }
  }

  "an address comes back as its name" in {
    examples.foreach(e => assert(PageNameUrl.decode(e.encoded) === e.name, e.encoded))
  }

  // An address written before 2026-12-25 -- a bookmark, a link on another site, what a search engine
  // holds -- has the colon and the comma escaped. It opens the same page.
  "the spelling of before 2026-12-25 comes back as the name too" in {
    examples.foreach(e => assert(PageNameUrl.decode(UriUtil.encodeURIComponent(e.name)) === e.name, e.name))
  }

  // What a link in a page's text wrote until that day: the name as typed, a browser escaping its
  // Korean and its spaces. Those addresses are still asked for.
  "a colon, a comma, a plus and a slash that were never escaped come back as themselves" in {
    assert(PageNameUrl.decode("schema:Movie:about:%EB%A1%A0%EC%8A%A4%ED%83%80%20%EA%B2%8C%EC%9D%B4%ED%8A%B8") === "schema:Movie:about:론스타 게이트")
    assert(PageNameUrl.decode("%EB%8B%AC%EB%A7%88%EC%95%BC,%20%EC%84%9C%EC%9A%B8%20%EA%B0%80%EC%9E%90") === "달마야, 서울 가자")
    assert(PageNameUrl.decode("C++") === "C++")
    assert(PageNameUrl.decode("AC/DC") === "AC/DC")
  }
}
