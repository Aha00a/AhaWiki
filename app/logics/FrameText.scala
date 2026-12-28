package logics

import logics.ScreenLanguage.{Language, Text, TextTable}

/**
 * The words every page wears, in both languages (ScreenLanguage): the navigation bar and the
 * account menu (`_base.scala.html`), the page's created/modified line (`Wiki/action.scala.html`),
 * the sections a page view adds under the content (`Wiki.getAhaMarkAdditionalInfo`), a map with its
 * list and buttons (`Wiki/map.scala.html`; the `map.js.` keys are for its script, which gets them with
 * the map's data), and the buttons `js.js` puts on each section -- those it reads from
 * `window.AhaWikiFrameText`, the `js.` keys, which the frame writes into every page.
 *
 * The edit screen's own words are EditScreen's. What stays as it is: the wiki's name AhaWiki, key
 * names in the hints, and the section ids (`#See-Also-Generated` and the like), which links point
 * at whatever the title says.
 */
object FrameText extends TextTable("FrameText", Map(
  // Navigation bar.
  "skipToContent" -> Text("본문으로 건너뛰기", "Skip to content"),
  "menu" -> Text("메뉴", "Menu"),
  "menu.open" -> Text("메뉴 열기", "Open main menu"),
  "navigate" -> Text("이동", "Navigate"),
  "navigate.open" -> Text("이동 메뉴 열기", "Open navigation menu"),
  "search" -> Text("찾기", "Search"),
  "random" -> Text("랜덤", "Random"),
  "log" -> Text("기록", "Log"),
  "page" -> Text("문서", "Page"),
  "page.open" -> Text("문서 메뉴 열기", "Open page menu"),
  "raw" -> Text("원문", "Raw"),
  "history" -> Text("이력", "History"),
  "blame" -> Text("줄별 작성자", "Blame"),
  "edit" -> Text("편집", "Edit"),
  "theme" -> Text("테마", "Theme"),
  "theme.group" -> Text("테마", "Theme"),
  "theme.toggle" -> Text("밝게·어둡게", "Toggle theme"),
  "wide" -> Text("넓게", "Wide"),
  "wide.toggle" -> Text("본문 폭 제한", "Limit content width"),
  "account.open" -> Text("계정 메뉴 열기", "Open account menu"),
  "color" -> Text("색", "Color"),
  "color.hue" -> Text("테마 색조", "Theme color hue"),
  "color.reset" -> Text("사이트 기본값으로 되돌리기", "Reset hue to site default"),
  "profile" -> Text("프로필", "Profile"),
  "account" -> Text("계정", "Account"),
  "admin" -> Text("관리", "Admin"),
  "logout" -> Text("로그아웃", "Logout"),
  "login" -> Text("로그인", "Login"),
  // The one-key hints beside the menu items.
  "hotkey.S" -> Text("찾기 열기", "Open search"),
  "hotkey.R" -> Text("랜덤 문서 열기", "Open random page"),
  "hotkey.W" -> Text("기록 쓰기 열기", "Open write log"),
  "hotkey.H" -> Text("이 문서의 이력", "Open page history"),
  "hotkey.B" -> Text("이 문서의 줄별 작성자", "Open page blame"),
  "hotkey.E" -> Text("이 문서 편집", "Open page edit"),

  // The created/modified line beside the title.
  // Short: the line sits at the top right beside the title. They were 처음 쓴 사람 / 마지막으로 고친
  // 사람 and were cut when the title's Edit button lay over them on 예시 모음 (2026-11-15); the real
  // cause was js.js putting the h1's button outside the title, fixed the same day.
  "createdBy" -> Text("만든 사람", "created by"),
  "lastModifiedBy" -> Text("마지막 수정", "last modified by"),
  "at" -> Text("·", "at"),
  "revision" -> Text("리비전:", "revision:"),
  "signedUrl" -> Text("서명된 주소 만들기", "Generate signed URL"),

  // The sections a page view adds under the content.
  // In English their headings are in title case, as See Also is: an article and a preposition of two
  // or three letters small, every other word with a capital, and the first word whatever it is (so
  // «The Day Before Yesterday» and «In 3 Days», MacroAroundThisDay). Two were not until 2026-12-29,
  // «Nearby on the map» and «12-27 in other years», beside Similar Pages and Adjacent Pages in one
  // list of contents.
  // Not 함께 보기: twelve of ahawiki.net's own pages end in a section of that name, and the table
  // of contents showed two of them side by side (2026-11-15). Nothing there is called 이어진 문서.
  "seeAlso" -> Text("이어진 문서", "See Also"),
  // A day page's: the same day in other years (MacroAroundThisDay). {day} is filled in with `12-27`.
  "otherYears" -> Text("다른 해의 {day}", "{day} in Other Years"),
  // A page of a place: the small map of it and of the places near it (MacroNearbyPlaces).
  "nearbyPlaces" -> Text("주변 지도", "Nearby on the Map"),
  "backlinks" -> Text("이 문서를 가리키는 문서", "Backlinks"),
  "twinPages" -> Text("다른 위키의 같은 이름", "Twin Pages"),
  "similarPages" -> Text("비슷한 문서", "Similar Pages"),
  "similarPages.note" -> Text(
    "낱말 빈도의 코사인 유사도로 고른 문서입니다. 이름 뒤의 낱말은 그 문서에 자주 나오는 말입니다.",
    "Similar pages by cosine similarity. Words after page name are term frequency."),
  "adjacentPages" -> Text("가까운 문서", "Adjacent Pages"),

  // A page that does not exist (WikiSnippet.notFound). These go into wiki markup, so none may
  // hold `[`, `]` or `)`; {link} and {engine} are filled in.
  "notFound.body" -> Text("이 문서는 아직 없습니다.", "This page does not exist."),
  "notFound.actions" -> Text("할 수 있는 것", "Possible actions"),
  "notFound.create" -> Text("이 문서 만들기", "create page"),
  "notFound.fromTemplate" -> Text("틀로 만들기:", "create from template:"),
  "notFound.search" -> Text("{link} — {engine} 에서 찾기", "Search {link} on {engine}"),
  "notFound.searchWiki" -> Text("{link} — 이 위키에서 찾기", "Search {link} in this wiki"),
  "notFound.similar" -> Text("혹시 이 문서인가요", "Did you mean"),

  // A page the reader may not see (Wiki/error.scala.html).
  "denied" -> Text("권한이 없습니다.", "Permission denied."),
  "denied.noPermission" -> Text(
    "이 계정에는 여기에 대한 권한이 없습니다. 이 위키의 관리자에게 접근을 요청하거나, ",
    "Your account has no permission for this here. Ask this wiki's administrator for access, or "),
  "denied.requestWiki" -> Text("내 위키를 신청하세요", "request a wiki of your own"),
  "denied.end" -> Text(".", "."),

  // The notice on a page with read restrictions (Wiki/view.scala.html).
  "restriction.title" -> Text("이 문서에는 권한 제한이 걸려 있습니다.", "This page has permission restrictions applied."),
  "restriction.currentUser" -> Text("지금 사용자", "Current User"),
  "restriction.read" -> Text("읽기", "Read"),
  "restriction.write" -> Text("쓰기", "Write"),
  "restriction.anonymousRead" -> Text("로그인 안 한 사람의 읽기", "Anonymous Read"),
  "restriction.allowed" -> Text("허용", "Allowed"),
  "restriction.denied" -> Text("막힘", "Denied"),

  // An old revision's notice (Wiki/view.scala.html). {revision}, {time}, {author} and {latest}
  // are filled in; the word order differs, so each language is one sentence.
  "oldRevision.notice" -> Text(
    "리비전 {revision} 입니다. {author} 이(가) {time} 에 저장했습니다. 가장 최근은 리비전 {latest} 입니다.",
    "This is revision {revision}, saved {time} by {author}. The latest is revision {latest}."),
  "oldRevision.latest" -> Text("최신 보기", "View the latest"),
  "oldRevision.changesSince" -> Text("그 뒤의 변경", "Changes since"),

  // A map, its list and the buttons over them (Wiki/map.scala.html).
  "map.find" -> Text("이 지도에서 찾기", "Find on this map"),
  "map.all" -> Text("모두", "All"),
  "map.been" -> Text("가 본 곳", "Been there"),
  "map.wish" -> Text("가 볼 곳", "Yet to visit"),
  "map.defunct" -> Text("폐업한 곳", "Out of business"),
  "map.isDefunct" -> Text("폐업", "Out of business"),
  "map.home" -> Text("첫 화면의 기준", "Where the map opens"),
  "map.thisPlace" -> Text("이 페이지의 장소", "This page's place"),
  "map.year" -> Text("간 해", "Year visited"),
  "map.least" -> Text("{n}점 이상", "{n} or more"),
  "map.open" -> Text("지금 여는 곳", "Open now"),
  "map.any" -> Text("하나 고르기", "Pick one"),
  "map.any.title" -> Text("지금 목록에 있는 곳 가운데 아무 데나 한 곳을 엽니다", "Opens any one of the places in the list"),
  "map.asMap" -> Text("지도", "Map"),
  "map.asTable" -> Text("표", "Table"),
  "map.count" -> Text("{n}곳", "{n} places"),
  "map.sort" -> Text("차례", "Order"),
  "map.sort.written" -> Text("표에 적힌 순", "As in the table"),
  "map.sort.score" -> Text("평점 높은 순", "Best first"),
  "map.sort.near" -> Text("가까운 순", "Nearest first"),
  "map.sort.often" -> Text("자주 간 순", "Most visited first"),
  "map.sort.lately" -> Text("최근에 간 순", "Last visited first"),
  "map.times" -> Text("{n}번", "{n}×"),
  "map.show" -> Text("지도에서 보기", "Show on the map"),
  "map.none" -> Text("이 화면에는 없습니다. 지도를 옮기거나 고른 것을 풀어 보세요.", "None in sight. Move the map, or take off what is asked for."),
  "map.near" -> Text("내 주변", "Near me"),
  "map.whole" -> Text("전체", "All"),
  "map.preview" -> Text("미리 보기에는 지도를 그리지 않습니다.", "The preview does not draw the map."),
  "map.shops" -> Text("구글이 아는 가게 보이기·숨기기", "Show or hide the shops Google knows"),
  "map.sheet" -> Text("원본 시트", "Data Source"),
  "map.sync" -> Text("시트를 다시 읽기", "Read the sheet again"),
  "map.sync.confirm" -> Text("시트를 다시 읽어 이 문서에 저장할까요?", "Read the sheet again and save it on this page?"),
  "map.sync.unchanged" -> Text("시트에 바뀐 것이 없습니다.", "Nothing in the sheet has changed."),
  "map.sync.failed" -> Text("시트를 읽어 저장하지 못했습니다.", "The sheet could not be read and saved."),
  // For public/js/AhaWiki.Map.js.
  "map.js.count" -> Text("{n}곳", "{n} places"),
  "map.js.inSight" -> Text("이 화면에 {places}", "{places} in sight"),
  "map.js.outside" -> Text("화면 밖 {n}곳", "{n} out of sight"),
  "map.js.openUntil" -> Text("영업 중 ~{time}", "Open until {time}"),
  "map.js.close" -> Text("닫기", "Close"),
  "map.js.address" -> Text("주소", "Address"),
  "map.js.today" -> Text("오늘", "Today"),
  "map.js.closedToday" -> Text("쉬는 날", "Closed"),
  "map.js.visits" -> Text("방문", "Visits"),
  "map.js.visited" -> Text("{n}번, 마지막 {day}", "{n}, the last on {day}"),
  "map.js.times" -> Text("{n}번", "{n}×"),
  "map.js.wish" -> Text("아직 안 가 봄", "Not yet"),
  "map.js.here" -> Text("지금 계신 곳", "You are here"),
  "map.js.notHere" -> Text("지금 계신 곳을 브라우저가 알려 주지 않았습니다.", "Your browser did not say where you are."),
  "map.js.noMap" -> Text("지도를 불러오지 못했습니다.", "The map did not load."),
  "map.js.kakao" -> Text("카카오맵", "KakaoMap"),
  "map.js.naver" -> Text("네이버 지도", "Naver Map"),
  "map.js.google" -> Text("Google 지도", "Google Maps"),

  // js.js and AhaWiki.PageView.js, through window.AhaWikiFrameText.
  "js.edit" -> Text("편집", "Edit"),
  "js.copy" -> Text("복사", "Copy"),
  "js.fold" -> Text("이 절 접기", "Fold this section"),
  "js.unfold" -> Text("이 절 펼치기", "Unfold this section"),
  // The contents button a phone shows above the title, beside the line of who changed the page.
  "js.contents" -> Text("목차", "Contents"),
)) {

  /** The `js.` keys, for the scripts. */
  def scriptTexts(language: Language): Map[String, String] = scriptTexts(language, _.startsWith("js."))
}
