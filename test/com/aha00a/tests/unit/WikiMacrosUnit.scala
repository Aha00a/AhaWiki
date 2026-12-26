package com.aha00a.tests.unit

import com.aha00a.tests.TestUtil
import logics.wikis.macros.{MacroAttachment, MacroBr, MacroCalendar, MacroColorCode, MacroCopyable, MacroImage, MacroKbd, MacroMonthName, MacroPercentLinkTitle, MacroSecret, MacroUptime, MacroWeekdayName}
import models.ContextWikiPage

object WikiMacrosUnit {
  def run(testUtil: TestUtil)(implicit contextWikiPage: ContextWikiPage): Unit = {
    import testUtil.assertEquals

    val empty = ""
    val dummy = "dummy"
    assertEquals(MacroBr.toHtmlString(empty), "<br/>")
    assertEquals(MacroBr.toHtmlString(dummy), "<br/>")
    assertEquals(MacroBr.toSeqLink(empty), Seq())
    assertEquals(MacroBr.toSeqLink(dummy), Seq())
    assertEquals(MacroCalendar.name, "Calendar")
    assertEquals(MacroWeekdayName.name, "WeekdayName")
    assertEquals(MacroColorCode.toHtmlString(empty), "")
    assertEquals(MacroColorCode.toHtmlString("#fff"), """<span class="MacroColorCode"><span class="MacroColorCodeSwatch"><span style="background: #fff"></span></span><span class="MacroCopyable"><input class="auto resizeInputToContent" value="#fff" readonly="readonly"/><button type="button" aria-label="Copy" onclick="window.AhaWiki.Clipboard.copy(this.previousElementSibling.value);$(this).next().fadeIn();setTimeout(() =&gt; $(this).next().fadeOut(), 1000);"><i class="far fa-copy" aria-hidden="true"></i></button><span class="tooltip" onclick="$(this).fadeOut();">Copied!!</span></span></span>""")
    assertEquals(MacroColorCode.toHtmlString("#zzz"), """<div class="error">Argument Error - [[ColorCode(#zzz)]]</div>""")
    assertEquals(MacroKbd.name, "Kbd")
    assertEquals(MacroKbd.toHtmlString("Alt W"), """<kbd class="MacroKbd"><kbd>Alt</kbd><kbd>W</kbd></kbd>""")
    assertEquals(MacroKbd.toHtmlString(","), """<kbd class="MacroKbd"><kbd>,</kbd></kbd>""")
    assertEquals(MacroKbd.toHtmlString("<script>"), """<kbd class="MacroKbd"><kbd>&lt;script&gt;</kbd></kbd>""")
    assertEquals(MacroImage.toHtmlString(empty), """<img src="/assets/img/attachmentFallback.svg" alt="/assets/img/attachmentFallback.svg" onerror="this.onerror=null;this.src='/assets/img/attachmentFallback.svg';"/>""")
    assertEquals(MacroImage.toHtmlString("https://example.com/a.png"), """<img src="https://example.com/a.png" alt="https://example.com/a.png" onerror="this.onerror=null;this.src='/assets/img/attachmentFallback.svg';"/>""")
    assertEquals(MacroImage.toHtmlString("https://example.com/a.png, 120"), """<img src="https://example.com/a.png" alt="https://example.com/a.png" onerror="this.onerror=null;this.src='/assets/img/attachmentFallback.svg';" style="width: 120px"/>""")
    assertEquals(MacroImage.toHtmlString("https://example.com/a.png, 50%"), """<img src="https://example.com/a.png" alt="https://example.com/a.png" onerror="this.onerror=null;this.src='/assets/img/attachmentFallback.svg';" style="width: 50%"/>""")
    // The eight-digit form: with `#` it used to be rejected, without it the swatch had no `#`.
    val swatch = (color: String) => s"""<span class="MacroColorCodeSwatch"><span style="background: $color"></span></span>"""
    assertEquals(MacroColorCode.toHtmlString("#000000ff").contains(swatch("#000000ff")), true)
    assertEquals(MacroColorCode.toHtmlString("000000ff").contains(swatch("#000000ff")), true)
    // CSS's colour functions, both syntaxes, lower-cased name and one space between values.
    assertEquals(MacroColorCode.toHtmlString("rgb(255 119 0)").contains(swatch("rgb(255 119 0)")), true)
    assertEquals(MacroColorCode.toHtmlString("RGBA(255, 119,  0, 0.5)").contains(swatch("rgba(255, 119, 0, 0.5)")), true)
    assertEquals(MacroColorCode.toHtmlString("hsl(28deg 100% 50% / 50%)").contains(swatch("hsl(28deg 100% 50% / 50%)")), true)
    assertEquals(MacroColorCode.toHtmlString("oklch(71.9% 0.192 49.4)").contains(swatch("oklch(71.9% 0.192 49.4)")), true)
    assertEquals(MacroColorCode.toHtmlString("oklch(0.5 none -1.5e1)").contains(swatch("oklch(0.5 none -1.5e1)")), true)
    // The value is written into a style attribute: anything but numbers and separators is refused.
    Seq("rgb(1 2 3); background: url(x)", "rgb(var(--x))", "rgb(1 2 3", "rgb(\"1\" 2 3)", "color(srgb 1 0 0)", "rgb()", "red")
      .foreach(bad => assertEquals(MacroColorCode.toHtmlString(bad).startsWith("""<div class="error">"""), true))
    // Attachment's width: the unit was appended twice until 2026-09-12 (`200pxpx`).
    assertEquals(MacroAttachment.parseArgument("a.png, 200px"), ("a.png", Some("200px")))
    assertEquals(MacroAttachment.parseArgument("a.png, 50%"), ("a.png", Some("50%")))
    assertEquals(MacroAttachment.parseArgument("a.png, 200"), ("a.png", Some("200px")))
    assertEquals(MacroAttachment.parseArgument("a.png"), ("a.png", None))
    // A full key names its site, and a page signs only its own site's. Until 2026-09-15 any key in
    // the bucket was signed, so a page could show its readers another wiki's attachment.
    assertEquals(MacroAttachment.toHtmlString("Attachment/987654/Page/a.png").contains("not an attachment of this site"), true)
    // An argument these two cannot read is an error box, not an exception that fails the page.
    assertEquals(MacroMonthName.toHtmlString("Tuesday"), """<div class="error">Argument Error - [[MonthName(Tuesday)]]</div>""")
    // Date-shaped is not the same as a date. WeekdayName matched the shape and then LocalDate.parse
    // threw, so [[WeekdayName(2026-13-45)]] answered 500 for the whole page until 2026-09-25.
    assertEquals(MacroWeekdayName.toHtmlString("2026-13-45"), """<div class="error">Argument Error - [[WeekdayName(2026-13-45)]]</div>""")
    assertEquals(MacroWeekdayName.toHtmlString("2026-09-25").nonEmpty, true)
    assertEquals(MacroPercentLinkTitle.toHtmlString("no commas here"), """<div class="error">Argument Error - [[PercentLinkTitle(no commas here)]]</div>""")
    // A macro written without parentheses means the same as one written with them empty. The
    // extractor's argument group is optional, so `[[Kbd]]` used to hand the macro a null and the
    // NullPointerException took the whole page to 500 -- for Image, Attachment, Copyable, Embed
    // and Kbd, the five that read their argument straight away. Rendering goes through the
    // extractor here, which is where the null was.
    val macroExtractor = new logics.wikis.ExtractConvertInjectMacro()
    def renderMacroCall(call: String): String = macroExtractor.convert(call)
    Seq("Image", "Attachment", "Copyable", "Embed", "Kbd", "Sparkline", "Secret").foreach { name =>
      assertEquals(renderMacroCall(s"[[$name]]"), renderMacroCall(s"[[$name()]]"))
    }
    assertEquals(renderMacroCall("[[Kbd]]").contains("""<kbd class="MacroKbd">"""), true)

    // Secret: Copyable's field and copy button, the field masked, a reveal button after the note.
    // The value is an attribute, so the text taken from a page (its description) never holds it.
    {
      val html = MacroSecret.toHtmlString("p\"w&<x")
      assertEquals(html.startsWith("""<span class="MacroCopyable MacroSecret"><input class="auto resizeInputToContent" type="password" autocomplete="off" value="p&quot;w&amp;&lt;x" readonly="readonly"/><button type="button" aria-label="Copy" """), true)
      assertEquals(html.contains("""aria-label="Show" aria-pressed="false""""), true)
      assertEquals(org.jsoup.Jsoup.parse(html).text().contains("p\"w"), false)
      assertEquals(MacroSecret.toHtmlString(""), """<div class="error">Argument Error - [[Secret()]]</div>""")
      // The argument runs to the first `)]]`, so a value may hold `)` and `,`.
      assertEquals(renderMacroCall("[[Secret(a)b,c)]]").contains("""value="a)b,c""""), true)
    }
    // Copyable draws the same field and button Secret borrows; this is its whole output, unchanged.
    assertEquals(MacroCopyable.doToHtmlString("a\"b"), """<span class="MacroCopyable"><input class="auto resizeInputToContent" value="a&quot;b" readonly="readonly"/><button type="button" aria-label="Copy" onclick="window.AhaWiki.Clipboard.copy(this.previousElementSibling.value);$(this).next().fadeIn();setTimeout(() =&gt; $(this).next().fadeOut(), 1000);"><i class="far fa-copy" aria-hidden="true"></i></button><span class="tooltip" onclick="$(this).fadeOut();">Copied!!</span></span>""")

    // redact: both forms lose their value, nothing else moves -- a line number in a search result
    // is a line number in the page.
    {
      val source = "a [[Secret(p1)]] b\nc s``p2`` ``plain`` ``hosts`` items``kept``\nd"
      val redacted = MacroSecret.redact(source)
      assertEquals(redacted, "a [[Secret(******)]] b\nc s``******`` ``plain`` ``hosts`` items``kept``\nd")
      assertEquals(redacted.linesIterator.size, source.linesIterator.size)
    }

    // redact reads a page the way rendering does (2026-12-01). Each source below renders `value` as a
    // Secret -- asserted first, so a change to rendering that stops drawing one fails here rather than
    // leaving a test that no longer tests anything -- and redact must not quote it.
    {
      def drawnAsSecret(source: String, value: String): Boolean =
        logics.wikis.interpreters.Interpreters.toHtmlString(source).contains(s"""type="password" autocomplete="off" value="$value"""")
      def check(source: String, value: String, expected: String): Unit = {
        assertEquals(drawnAsSecret(source, value), true)
        val redacted = MacroSecret.redact(source)
        assertEquals(redacted, expected)
        assertEquals(redacted.split("\n", -1).length, source.split("\n", -1).length)
      }
      // A value given through a variable: the #!var line holds it, at the head of the page or of a block.
      check("#!var pw fake-1\n= t\n[[Secret({{pw}})]]", "fake-1", "#!var pw ******\n= t\n[[Secret(******)]]")
      check("[[[#!var pw fake-2\n[[Secret({{pw}})]]\n]]]", "fake-2", "[[[#!var pw ******\n[[Secret(******)]]\n]]]")
      check("#!var pw fake-3\r\n= t\r\n[[Secret({{pw}})]]\r\n", "fake-3", "#!var pw ******\r\n= t\r\n[[Secret(******)]]\r\n")
      // A one-line literal block does not lend its backtick to the short form after it.
      check("[[[#!Text ``]]] s``fake-4``", "fake-4", "[[[#!Text ``]]] s``******``")
      // Backticks are paired before macros: the macro's two go to a span that ends past it.
      check("[[Secret(a``b)]] c``s``fake-5``", "fake-5", "[[Secret(******)]] c``s``******``")
      // A [[[ in a directive line opens nothing: rendering never sees that line.
      check("#!var note [[[\n= t\ns``fake]]]6``", "fake]]]6", "#!var note [[[\n= t\ns``******``")
      // A variable no Secret names keeps its value, and so does a short form that names one: its
      // backticks are pulled before variables are applied, so it draws the braces.
      assertEquals(MacroSecret.redact("#!var title Hello\n#!var pw kept\n[[Secret(x)]] {{title}} s``{{pw}}``"),
        "#!var title Hello\n#!var pw kept\n[[Secret(******)]] {{title}} s``******``")
    }

    // A macro that throws while rendering shows an error box where it stands, so the next macro
    // with a hole like the ones above does not take the page down. Its argument and the exception
    // are text in the box, not markup.
    val failingMacro = new logics.wikis.macros.TraitMacro {
      override val name: String = "Failing"
      override def toHtmlString(argument: String)(implicit wikiContext: ContextWikiPage): String =
        throw new IllegalStateException("<boom>")
    }
    val failed = logics.wikis.ExtractConvertInjectMacro.render(failingMacro, "<arg>")
    assertEquals(failed, "<div class=\"error\">[[Failing(&lt;arg&gt;)]] failed - java.lang.IllegalStateException: &lt;boom&gt;</div>")
    assertEquals(logics.wikis.ExtractConvertInjectMacro.render(MacroBr, ""), "<br/>")

    val uptime = MacroUptime.toHtmlString("")
    assertEquals(MacroUptime.name, "Uptime")
    assertEquals(uptime.matches("""\d{4}-\d{2}-\d{2}T\d{2}:\d{2}:\d{2}(?:\.\d+)?Z"""), true)
  }
}
