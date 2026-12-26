package com.aha00a.logics.wikis

import logics.wikis.KoreanAddress
import logics.wikis.KoreanAddress.Parts
import org.scalatest.freespec.AnyFreeSpec

/** Which province, district and neighbourhood an address says, for a map's list and its buttons (KoreanAddress). */
class KoreanAddressSpec extends AnyFreeSpec {
  "an address by its lot says its neighbourhood after the district" in {
    assert(KoreanAddress.read("서울 마포구 합정동 396-14") === Some(Parts("서울", Seq("마포구"), Some("합정동"))))
    assert(KoreanAddress.read("서울특별시 중구 을지로3가 95-1") === Some(Parts("서울", Seq("중구"), Some("을지로3가"))))
    assert(KoreanAddress.read("경기도 수원시 장안구 연무동 1") === Some(Parts("경기", Seq("수원시", "장안구"), Some("연무동"))))
    assert(KoreanAddress.read("제주특별자치도 제주시 애월읍 애월리 2532") === Some(Parts("제주", Seq("제주시"), Some("애월읍"))))
  }

  "an address by its street says it in parentheses, or not at all" in {
    assert(KoreanAddress.neighbourhood("서울특별시 마포구 양화로 45 (서교동)") === Some("서교동"))
    assert(KoreanAddress.neighbourhood("서울특별시 마포구 양화로 45, 2층 (서교동, 메세나폴리스)") === Some("서교동"))
    assert(KoreanAddress.neighbourhood("서울특별시 마포구 양화로 45") === Some("마포구"))
    assert(KoreanAddress.neighbourhood("경기도 수원시 장안구 정조로 1") === Some("수원시 장안구"))
    assert(KoreanAddress.neighbourhood("세종특별자치시 한누리대로 2130") === Some("세종"))
  }

  "a building's name is no neighbourhood" in {
    assert(KoreanAddress.neighbourhood("서울 마포구 월드컵로 1 가동 101동") === Some("마포구"))
    assert(KoreanAddress.neighbourhood("서울 마포구 월드컵로 1 (101동)") === Some("마포구"))
    assert(KoreanAddress.neighbourhood("서울 종로구 낙원상가 4층") === Some("종로구"))
  }

  "each province has the name people use, whichever way it is spelt" in {
    assert(Seq("서울", "서울시", "서울특별시", "대한민국 서울특별시").map(p => KoreanAddress.read(s"$p 중구").map(_.province)).toSet === Set(Some("서울")))
    assert(KoreanAddress.read("전북특별자치도 전주시").map(_.province) === Some("전북"))
    assert(KoreanAddress.read("전라북도 전주시").map(_.province) === Some("전북"))
  }

  "an address that names no province first is not read" in {
    for (address <- Seq("", " ", "마포구 합정동 1", "1 Ferry Building, San Francisco", "東京都 渋谷区", "대한민국", "서울역 앞"))
      assert(KoreanAddress.read(address) === None, address)
  }

  "the parts of the country" - {
    "are the provinces, the one with the most places first, and at a tie as they come" in {
      val areas = KoreanAddress.areas(Seq("부산 중구", "서울 중구", "제주 제주시", "서울 종로구", "somewhere"))
      assert(areas.map(a => a.name -> a.places) === Seq("서울" -> Seq(1, 3), "부산" -> Seq(0), "제주" -> Seq(2)))
    }

    "are the districts of a province with more than half of them" in {
      val areas = KoreanAddress.areas(Seq("서울 마포구", "서울 중구", "서울 마포구", "부산 중구", "서울 강남구"))
      assert(areas.map(a => a.name -> a.places) === Seq("마포" -> Seq(0, 2), "중구" -> Seq(1), "부산" -> Seq(3), "강남" -> Seq(4)))
    }

    "are none when no address is read" in {
      assert(KoreanAddress.areas(Seq("", "somewhere")) === Seq.empty)
      assert(KoreanAddress.areas(Seq.empty) === Seq.empty)
    }
  }
}
