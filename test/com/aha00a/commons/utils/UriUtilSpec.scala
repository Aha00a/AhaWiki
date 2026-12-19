package com.aha00a.commons.utils

import org.scalatest.freespec.AnyFreeSpec

class UriUtilSpec extends AnyFreeSpec {
  "encodeURIComponent" in  {
    import com.aha00a.commons.utils.UriUtil.encodeURIComponent

    assert(encodeURIComponent("") === "")
    assert(encodeURIComponent("a") === "a")
    assert(encodeURIComponent("1+1") === "1%2B1")
    assert(encodeURIComponent("1 1") === "1%201")
    assert(encodeURIComponent("!") === "!")
    assert(encodeURIComponent("'") === "'")
    assert(encodeURIComponent("(") === "(")
    assert(encodeURIComponent(")") === ")")
    assert(encodeURIComponent("~") === "~")
  }

  "decodeNonAscii and encodeNonAscii" in {
    import com.aha00a.commons.utils.UriUtil.{decodeNonAscii, encodeNonAscii}

    assert(decodeNonAscii("/wiki/%ED%99%94%EC%9D%B4%ED%8A%B8_(%EB%93%9C%EB%9D%BC%EB%A7%88)") === "/wiki/화이트_(드라마)")
    assert(decodeNonAscii("/wiki/%E9%80%B2%E6%92%83%E3%81%AE%E5%B7%A8%E4%BA%BA") === "/wiki/進撃の巨人")
    // Escapes that are no letter stay: a ? would start a query, and a space is no letter.
    assert(decodeNonAscii("What_If...%3F%20x") === "What_If...%3F%20x")
    // Nor do bytes that are not a whole letter, or an invisible mark (U+202E, which turns text around).
    assert(decodeNonAscii("%ED%99") === "%ED%99")
    assert(decodeNonAscii("%E2%80%AEx") === "%E2%80%AEx")
    assert(decodeNonAscii("%ed%99%94") === "화")

    assert(encodeNonAscii("/wiki/화이트_(드라마)") === "/wiki/%ED%99%94%EC%9D%B4%ED%8A%B8_(%EB%93%9C%EB%9D%BC%EB%A7%88)")
    assert(encodeNonAscii("What_If...%3F") === "What_If...%3F")
    assert(encodeNonAscii("😀") === "%F0%9F%98%80")
    assert(encodeNonAscii(decodeNonAscii("%ED%99%94%3F")) === "%ED%99%94%3F")
  }
}
