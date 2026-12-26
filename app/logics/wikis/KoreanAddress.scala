package logics.wikis

import logics.wikis.RenderLimit.LimitedPattern

/**
 * Where in Korea an address is, as its own words say it: `서울특별시 마포구 양화로 45 (서교동)` is in 서울, in
 * 마포구, in 서교동. A map's list says the neighbourhood of a place, and its buttons go to the parts of the
 * country its places are in (InterpreterMap).
 *
 * Read from the words alone, with no list of what lies in what: an address that does not begin with a
 * province -- a foreign one, or one that leaves it out -- is not read, and is shown as it is written.
 */
object KoreanAddress {
  /** Each of the seventeen by the name people use for it, with the ways addresses spell it. */
  private val Provinces: Map[String, String] = Seq(
    "서울" -> Seq("서울특별시", "서울시"),
    "부산" -> Seq("부산광역시", "부산시"),
    "대구" -> Seq("대구광역시", "대구시"),
    "인천" -> Seq("인천광역시", "인천시"),
    "광주" -> Seq("광주광역시", "광주시"),
    "대전" -> Seq("대전광역시", "대전시"),
    "울산" -> Seq("울산광역시", "울산시"),
    "세종" -> Seq("세종특별자치시", "세종시"),
    "경기" -> Seq("경기도"),
    "강원" -> Seq("강원특별자치도", "강원도"),
    "충북" -> Seq("충청북도"),
    "충남" -> Seq("충청남도"),
    "전북" -> Seq("전북특별자치도", "전라북도"),
    "전남" -> Seq("전라남도"),
    "경북" -> Seq("경상북도"),
    "경남" -> Seq("경상남도"),
    "제주" -> Seq("제주특별자치도", "제주도"),
  ).flatMap { case (short, long) => (short +: long).map(_ -> short) }.toMap

  private val Country = "대한민국"
  private val District = "[가-힣]+[시군구]".limited
  // 합정동, 성산1동, 을지로3가. Not 101동, a building; and 상가 is a shopping arcade, so a 가 has its number.
  private val Dong = """[가-힣]+\d*동|[가-힣]+\d+가""".limited
  private val EupMyeon = "[가-힣]+[읍면]".limited
  private val InParentheses = """\(([^()]*)\)""".limited

  /** 서울, and 마포구 in it, or 수원시 and 장안구; and 합정동, when the address says which. */
  case class Parts(province: String, districts: Seq[String], neighbourhood: Option[String])

  private def words(text: String): Seq[String] = text.split("[\\s,()]+").toSeq.filter(_.nonEmpty)

  def read(address: String): Option[Parts] = {
    val all = words(address) match {
      case Country +: rest => rest
      case written => written
    }
    all.headOption.flatMap(Provinces.get).map { province =>
      val (districts, rest) = all.tail.span(District.matches)
      // Right after the district when the address is by its lot (`합정동 396-14`). By its street it is in
      // parentheses at the end, and there may be the names of buildings before that: `가동`, `별관동`.
      val neighbourhood = rest.headOption.filter(w => Dong.matches(w) || EupMyeon.matches(w))
        .orElse(InParentheses.findAllMatchIn(address).flatMap(m => words(m.group(1))).find(Dong.matches))
      Parts(province, districts, neighbourhood)
    }
  }

  /** What a list says of where a place is: `합정동`, else `마포구` or `수원시 장안구`. None when the address is not read. */
  def neighbourhood(address: String): Option[String] =
    read(address).map(p => p.neighbourhood.getOrElse(if (p.districts.isEmpty) p.province else p.districts.mkString(" ")))

  /** A part of the country, and which of the addresses are in it. */
  case class Area(name: String, places: Seq[Int])

  /**
   * The parts of the country these addresses are in, the one with the most of them first. They are the
   * provinces, but a province that holds more than half of them is taken apart into its cities or
   * districts: of the restaurants of someone who lives in 서울, 서울 says nothing.
   */
  def areas(addresses: Seq[String]): Seq[Area] = {
    val placed = addresses.zipWithIndex.flatMap { case (address, i) => read(address).map(_ -> i) }
    val main = placed.groupBy(_._1.province).collectFirst { case (province, in) if in.size * 2 > addresses.size => province }
    placed
      .groupMap { case (parts, _) => (parts.province, if (main.contains(parts.province)) parts.districts.headOption else None) }(_._2)
      .map { case ((province, district), in) => Area(district.map(short).getOrElse(province), in) }
      .toSeq
      .sortBy(area => (-area.places.size, area.places.head))
  }

  /** `마포구` is 마포 to people, and `수원시` 수원. `중구` is 중구: 중 alone would be nothing. */
  private def short(district: String): String = if (district.length > 2) district.dropRight(1) else district
}
