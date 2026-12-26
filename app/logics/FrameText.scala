package logics

import logics.ScreenLanguage.{Language, Text, TextTable}

/**
 * The words every page wears, in both languages (ScreenLanguage): the navigation bar and the
 * account menu (`_base.scala.html`), the page's created/modified line (`Wiki/action.scala.html`),
 * the sections a page view adds under the content (`Wiki.getAhaMarkAdditionalInfo`), the buttons
 * over a map drawn from a sheet (`Wiki/map.scala.html`), and the buttons `js.js` puts on each section -- those it reads from `window.AhaWikiFrameText`, the
 * `js.` keys, which the frame writes into every page.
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
  // Not 함께 보기: twelve of ahawiki.net's own pages end in a section of that name, and the table
  // of contents showed two of them side by side (2026-11-15). Nothing there is called 이어진 문서.
  "seeAlso" -> Text("이어진 문서", "See Also"),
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

  // The buttons over a map drawn from a Google Spreadsheet (Wiki/map.scala.html).
  "map.shops" -> Text("구글이 아는 가게 보이기·숨기기", "Show or hide the shops Google knows"),
  "map.sheet" -> Text("원본 시트", "Data Source"),
  "map.sync" -> Text("시트를 다시 읽기", "Read the sheet again"),
  "map.sync.confirm" -> Text("시트를 다시 읽어 이 문서에 저장할까요?", "Read the sheet again and save it on this page?"),
  "map.sync.unchanged" -> Text("시트에 바뀐 것이 없습니다.", "Nothing in the sheet has changed."),
  "map.sync.failed" -> Text("시트를 읽어 저장하지 못했습니다.", "The sheet could not be read and saved."),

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
