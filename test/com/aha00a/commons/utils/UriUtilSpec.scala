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

  // What a browser makes of an address written with a page's name, and nothing more.
  "encodeNonAsciiAndSpaces" in {
    import com.aha00a.commons.utils.UriUtil.encodeNonAsciiAndSpaces

    assert(encodeNonAsciiAndSpaces("/w/화려한 휴가") === "/w/%ED%99%94%EB%A0%A4%ED%95%9C%20%ED%9C%B4%EA%B0%80")
    assert(encodeNonAsciiAndSpaces("/w/schema:Movie:about:청주") === "/w/schema:Movie:about:%EC%B2%AD%EC%A3%BC")
    // Every other character is as written: an escape is not escaped again, and a query and an anchor stay one.
    assert(encodeNonAsciiAndSpaces("/w/What If...%3F?revision=3#a b") === "/w/What%20If...%3F?revision=3#a%20b")
    assert(encodeNonAsciiAndSpaces("/w/C++ & \"quotes\" (1)") === "/w/C++%20&%20\"quotes\"%20(1)")
    assert(encodeNonAsciiAndSpaces("/w/FrontPage") === "/w/FrontPage")
  }
}
