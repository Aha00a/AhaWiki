package logics

import logics.ScreenLanguage.{Language, Text, TextTable}

/**
 * The words of the edit screen, in both languages (ScreenLanguage): what edit.scala.html prints
 * and what edit.page.js and edit.draft.js say in their buttons and alerts. The formatting help's
 * own words are in EditHelp.
 *
 * One table for the template and the script. The script gets the chosen language's half as
 * `AhaWikiEditConfig.text` and reads it with `editText(key)`; a key the script asks for and this table
 * lacks fails test/ahawiki.screen-text.test.mjs by name, and one the template asks for fails
 * the edit screen's render spec, because `apply` throws rather than printing nothing.
 *
 * What stays English on purpose: the names of the wiki's own things (AhaMark, InfoBox's
 * Wikipedia), key names in the hints (Alt, Ctrl, Tab), and the permission summary's values, which
 * are the permission rules as written (`All(*)`, `Exact(...)`).
 */
object EditScreen extends TextTable("EditScreen", Map(
    // The Alt-key hints beside the buttons.
    "hotkey.W" -> Text("줄 바꿈 켜고 끄기", "Toggle word wrap"),
    "hotkey.I" -> Text("위키백과에서 정보 상자 가져오기", "Fetch infobox from Wikipedia"),
    "hotkey.A" -> Text("첨부 파일 올리기", "Open attachment upload"),
    "hotkey.C" -> Text("편집 요약 칸으로", "Focus revision comment input"),
    "hotkey.M" -> Text("사소한 편집 켜고 끄기", "Toggle minor edit"),
    "hotkey.S" -> Text("저장", "Save page"),
    "hotkey.R" -> Text("이름 바꾸기", "Rename page"),
    "hotkey.T" -> Text("삭제", "Delete page"),

    "title" -> Text("편집", "Edit"),
    "dropToUpload" -> Text("파일을 여기에 놓아 올리기", "Drop files here to upload"),
    "partialEdit" -> Text("부분 편집", "Partial edit mode"),
    "switchToTable" -> Text("표 편집기로", "Switch to Table Editor"),
    "switchToRaw" -> Text("글로 편집", "Switch to Raw Editor"),
    "switchToGantt" -> Text("간트 편집기로", "Switch to Gantt Editor"),

    "wordWrap" -> Text("줄 바꿈", "Word Wrap"),
    "format.bold" -> Text("굵게 ('''...''')", "Bold ('''...''')"),
    "format.italic" -> Text("기울임 (''...'')", "Italic (''...'')"),
    "format.underline" -> Text("밑줄 (__...__)", "Underline (__...__)"),
    "format.strike" -> Text("취소선 (~~...~~)", "Strikethrough (~~...~~)"),
    "format.code" -> Text("코드 (`...`)", "Inline code (`...`)"),
    "format.heading" -> Text("제목 (== )", "Heading (== )"),
    "format.ul" -> Text("목록 ( * )", "Bullet list ( * )"),
    "format.link" -> Text("링크 ([...])", "Link ([...])"),
    "infoBox" -> Text("정보 상자", "InfoBox"),
    "attach" -> Text("첨부", "Attach"),

    "permission.show" -> Text("페이지 권한 자세히 보기", "Show page permission details"),
    "permission.hide" -> Text("페이지 권한 접기", "Hide page permission details"),
    "permission.label" -> Text("페이지 권한:", "Page Permission:"),
    "permission.keep" -> Text("지금 그대로", "Keep Current"),
    "permission.general" -> Text("사이트 설정대로", "General"),
    "permission.privateRead" -> Text("나만 읽기", "Only me can read"),
    "permission.privateWrite" -> Text("나만 고치기", "Only me can edit"),
    // The summary's labels, as Wiki.pagePermissionSummary names them.
    "permission.summary.Current User" -> Text("지금 사용자", "Current User"),
    "permission.summary.Anonymous User" -> Text("로그인 안 한 사람", "Anonymous User"),
    "permission.summary.Page Matching" -> Text("이 페이지에 맞는 규칙", "Page Matching"),

    "table" -> Text("표", "Table"),
    "table.addRow" -> Text("+ 행", "+ Row"),
    "table.deleteRow" -> Text("- 행", "- Row"),
    "table.addCol" -> Text("+ 열", "+ Col"),
    "table.deleteCol" -> Text("- 열", "- Col"),

    "gantt" -> Text("간트", "Gantt"),
    "gantt.addRow" -> Text("행 추가 (Enter)", "Add row (Enter)"),
    "gantt.deleteRow" -> Text("고른 행 삭제 (Shift+Del)", "Delete target row(s) (Shift+Del)"),
    "gantt.moveUp" -> Text("고른 행 위로 (Alt+↑)", "Move target row(s) up (Alt+↑)"),
    "gantt.moveDown" -> Text("고른 행 아래로 (Alt+↓)", "Move target row(s) down (Alt+↓)"),
    "gantt.indent" -> Text("들여쓰기 (Tab)", "Indent target row(s) (Tab)"),
    "gantt.outdent" -> Text("내어쓰기 (Shift+Tab)", "Outdent target row(s) (Shift+Tab)"),
    "gantt.today" -> Text("시작 칸에 오늘 날짜 넣기", "Insert today's date into Start field"),
    "gantt.undo" -> Text("되돌리기 (Ctrl+Z)", "Undo (Ctrl+Z)"),
    "gantt.redo" -> Text("다시 하기 (Ctrl+Y / Ctrl+Shift+Z)", "Redo (Ctrl+Y / Ctrl+Shift+Z)"),
    "gantt.toggleRaw" -> Text("글로 편집", "Switch to raw editor"),
    "gantt.task" -> Text("작업", "Task"),
    "gantt.start" -> Text("시작 / 앞선 일", "Start / Ref"),
    "gantt.est" -> Text("기간", "Est"),

    "comment" -> Text("편집 요약", "Comment"),
    "minorEdit" -> Text("사소한 편집", "Minor edit"),
    "save" -> Text("저장", "Save"),
    "rename" -> Text("이름 바꾸기", "Rename"),
    "delete" -> Text("삭제", "Delete"),

    // edit.page.js
    "partialNotTable" -> Text("부분 편집한 글이 #!table 블록이 아닙니다.", "The partial text is not a #!table block."),
    "attachment.deleteConfirm" -> Text("첨부 파일을 삭제할까요?", "Delete this attachment?"),
    "attachment.deleteFailed" -> Text("첨부 파일을 삭제하지 못했습니다.", "Attachment delete failed."),
    "attachment.listFailed" -> Text("첨부 파일 목록을 읽지 못했습니다.", "Attachment list load failed."),
    "upload.fileFailed" -> Text("파일을 올리지 못했습니다.", "File upload failed."),
    "upload.imageFailed" -> Text("그림을 올리지 못했습니다.", "Image upload failed."),
    "upload.tooLarge" -> Text("한 번에 올릴 수 있는 크기는 {max} 까지입니다.", "An upload can be at most {max}."),
    "save.noRecaptcha" -> Text(
      "reCAPTCHA 토큰을 받지 못해 저장하지 않았습니다. 무언가 reCAPTCHA 를 막고 있을 수 있습니다.",
      "Could not get a reCAPTCHA token, so the page was not saved. Something may be blocking reCAPTCHA."),
    "save.notSaved" -> Text("저장하지 못했습니다", "Not saved"),
    "save.retryToken" -> Text("다시 저장하면 새 토큰을 받습니다.", "Saving again asks for a new token."),
    "save.permissionDenied" -> Text("권한이 없습니다", "Permission denied"),
    "save.conflict" -> Text(
      "편집 화면을 연 뒤로 이 페이지가 바뀌어 저장하지 않았습니다. 새로고침하면 치던 글을 되살려 이어서 고칠 수 있습니다.",
      "The page has changed since you opened it, so nothing was saved. Reload, and the text you typed is offered back."),
    "save.sameContent" -> Text("바뀐 내용이 없습니다.", "You are trying to save the same content"),
    "infoBox.notFound" -> Text("정보 상자를 찾지 못했습니다.", "No infobox found"),

    // edit.draft.js
    "draft.found" -> Text("{time}까지 치고 저장하지 않은 글이 있습니다.", "Text you typed until {time} was not saved."),
    "draft.changed" -> Text("그 뒤로 여기 글이 바뀌었습니다. 되살려서 저장하면 지금 글을 덮어씁니다.", "The text here has changed since. Saving what you put back would overwrite it."),
    "draft.changes" -> Text("바뀐 곳 보기", "See what changed"),
    "draft.restore" -> Text("되살리기", "Put it back"),
    "draft.discard" -> Text("버리기", "Discard it"),
  )) {

  /** A permission summary label in the reader's language, or as it is when it has no entry. */
  def summaryLabel(label: String, language: Language): String =
    texts.get(s"permission.summary.$label").map(_(language)).getOrElse(label)

  /** The chosen language's half, for edit.page.js: everything but the Alt hints. */
  def scriptTexts(language: Language): Map[String, String] =
    scriptTexts(language, key => !key.startsWith("hotkey."))
}
