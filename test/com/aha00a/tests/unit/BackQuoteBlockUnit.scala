package com.aha00a.tests.unit

import com.aha00a.tests.TestUtil
import logics.wikis.ExtractConvertInjectBackQuote
import logics.wikis.interpreters.Interpreters
import models.ContextWikiPage
import play.api.mvc.{AnyContent, Request}

// Backticks are pulled out of the document before [[[blocks]]] are, so a backtick may protect a
// [[[ or {{var}} written inside it. Before 2026-09-15 that reach went into every block, so a
// backtick inside a #!Text / #!Vim / WikiSyntaxPreview-Raw block came out as a code span instead of
// the literal backtick the block should show, and a Vim block's cache key (md5 of its body) changed
// every render because the body held a fresh placeholder. The fix leaves a LITERAL block's interior
// alone (Text, Vim, WikiSyntaxPreview, and a bare [[[...]]] which defaults to Text). Wiki-like blocks
// (#!Quote, #!Table, ...) re-render their body and turn a backtick into a code span either way, so
// they are left exactly as before -- pulling the backtick here, not in the nested render, keeps their
// <p> wrapping and line breaks unchanged. A [[[ written inside a backtick is still protected.
object BackQuoteBlockUnit {
  def run(testUtil: TestUtil)(implicit request: Request[AnyContent], contextWikiPage: ContextWikiPage): Unit = {
    import testUtil.assertEquals

    def values(e: ExtractConvertInjectBackQuote): List[String] = e.arrayBuffer.map(_._2).toList

    // A backtick outside any block is pulled out and stored as its rendered HTML.
    {
      val e = new ExtractConvertInjectBackQuote()
      val out = e.extract("`code`")
      assertEquals(out.contains("`"), false)
      assertEquals(values(e), List("<code>code</code>"))
    }
    {
      val e = new ExtractConvertInjectBackQuote()
      val out = e.extract("a `b` c")
      assertEquals(out.contains("`"), false)
      assertEquals(out.startsWith("a "), true)
      assertEquals(out.endsWith(" c"), true)
      assertEquals(values(e), List("<code>b</code>"))
    }

    // A [[[ written inside a backtick is protected: the backtick wins, the [[[ opens no block.
    {
      val e = new ExtractConvertInjectBackQuote()
      val out = e.extract("`[[[`")
      assertEquals(out.contains("`"), false)
      assertEquals(out.contains("[[["), false)
      assertEquals(values(e), List("<code>[[[</code>"))
    }

    // The fix: a backtick INSIDE a literal block is left exactly as written.
    {
      val e = new ExtractConvertInjectBackQuote()
      val input = "[[[#!Text\n`code`\n]]]"
      assertEquals(e.extract(input), input)
      assertEquals(e.arrayBuffer.isEmpty, true)
    }
    {
      val e = new ExtractConvertInjectBackQuote()
      val input = "[[[#!Vim\nprintln(`x`)\n]]]"
      assertEquals(e.extract(input), input)
      assertEquals(e.arrayBuffer.isEmpty, true)
    }
    {
      val e = new ExtractConvertInjectBackQuote()
      val input = "[[[#!WikiSyntaxPreview\n`code`\n]]]"
      assertEquals(e.extract(input), input)
      assertEquals(e.arrayBuffer.isEmpty, true)
    }
    // A bare [[[...]]] defaults to Text, so its interior is literal too.
    {
      val e = new ExtractConvertInjectBackQuote()
      val input = "[[[\n`code`\n]]]"
      assertEquals(e.extract(input), input)
      assertEquals(e.arrayBuffer.isEmpty, true)
    }
    // 2026-09-25: the same has to hold for a block that hands its body on as source rather than
    // showing it. Kanban is the one that was losing text: the board reads its source out of the
    // rendered <pre> with textContent, which drops the <code> tags a pulled backtick left behind,
    // so the next board save wrote the page back with the backticks gone.
    {
      val e = new ExtractConvertInjectBackQuote()
      val input = "[[[#!Kanban\n=== ToDo\n==== card ==== #c1\n===== Description\nuse `Delete(32)`\n]]]"
      assertEquals(e.extract(input), input)
      assertEquals(e.arrayBuffer.isEmpty, true)
    }
    {
      val e = new ExtractConvertInjectBackQuote()
      val input = "[[[#!Mermaid\ngraph TD;\n  A[`tick`]-->B;\n]]]"
      assertEquals(e.extract(input), input)
      assertEquals(e.arrayBuffer.isEmpty, true)
    }
    {
      val e = new ExtractConvertInjectBackQuote()
      val input = "[[[#!Math\na = `b`\n]]]"
      assertEquals(e.extract(input), input)
      assertEquals(e.arrayBuffer.isEmpty, true)
    }
    {
      val e = new ExtractConvertInjectBackQuote()
      val input = "[[[#!Gantt\ntitle\tstart\tend\n`task`\t2026-01-01\t2026-01-02\n]]]"
      assertEquals(e.extract(input), input)
      assertEquals(e.arrayBuffer.isEmpty, true)
    }
    {
      val e = new ExtractConvertInjectBackQuote()
      val input = "[[[#!Html\n<p>a `b` c</p>\n]]]"
      assertEquals(e.extract(input), input)
      assertEquals(e.arrayBuffer.isEmpty, true)
    }

    // A #!read directive before the interpreter is skipped; #!Vim still reads as literal.
    {
      val e = new ExtractConvertInjectBackQuote()
      val input = "[[[#!read all\n#!Vim\n`x`\n]]]"
      assertEquals(e.extract(input), input)
      assertEquals(e.arrayBuffer.isEmpty, true)
    }

    // Scope guard: a wiki-like block keeps the old behavior -- its backtick is pulled here (so the
    // block body carries a placeholder), not left literal. This is what keeps #!Quote/#!Table code
    // cells and lines wrapped and separated exactly as before the fix.
    {
      val e = new ExtractConvertInjectBackQuote()
      val out = e.extract("[[[#!Quote\n`code`\n]]]")
      assertEquals(out.contains("[[[#!Quote"), true)
      assertEquals(out.contains("`code`"), false)
      assertEquals(values(e), List("<code>code</code>"))
    }
    {
      val e = new ExtractConvertInjectBackQuote()
      val out = e.extract("[[[#!Table tsv\na\t`b`\n]]]")
      assertEquals(out.contains("[[[#!Table"), true)
      assertEquals(out.contains("`b`"), false)
      assertEquals(values(e), List("<code>b</code>"))
    }

    // Mixed: backticks outside a literal block are pulled, the block interior is untouched.
    {
      val e = new ExtractConvertInjectBackQuote()
      val out = e.extract("`a`\n[[[#!Text\n`b`\n]]]\n`c`")
      assertEquals(out.contains("[[[#!Text\n`b`\n]]]"), true)
      assertEquals(out.contains("`a`"), false)
      assertEquals(out.contains("`c`"), false)
      assertEquals(values(e), List("<code>a</code>", "<code>c</code>"))
    }

    // A [[[ with no closing ]]] is not a block; a backtick after it is handled normally.
    {
      val e = new ExtractConvertInjectBackQuote()
      val out = e.extract("[[[#!Text\n`code`")
      assertEquals(out.contains("`"), false)
      assertEquals(values(e), List("<code>code</code>"))
    }

    // Double backtick (copyable) outside a block is pulled; inside a literal block it stays literal.
    {
      val e = new ExtractConvertInjectBackQuote()
      val out = e.extract("``copy``")
      assertEquals(out.contains("`"), false)
      assertEquals(e.arrayBuffer.length, 1)
    }
    {
      val e = new ExtractConvertInjectBackQuote()
      val input = "[[[#!Text\n``copy``\n]]]"
      assertEquals(e.extract(input), input)
      assertEquals(e.arrayBuffer.isEmpty, true)
    }

    // Markdown is deliberately NOT in the set. It would make the same code span of its own, but not a
    // Copyable, and not a short Secret: one written in a Markdown block would be shown.
    {
      val e = new ExtractConvertInjectBackQuote()
      val out = e.extract("[[[#!Markdown\nuse `code` here\n]]]")
      assertEquals(out.contains("`code`"), false)
      assertEquals(values(e), List("<code>code</code>"))
    }

    {
      val e = new ExtractConvertInjectBackQuote()
      e.extract("[[[#!Markdown\ns``hush`` and ``copy``\n]]]")
      assertEquals(values(e).exists(_.contains("MacroSecret")), true)
      assertEquals(values(e).count(_.contains("MacroCopyable")), 2)
    }
    // Its code blocks are kept, to their fences and what is in them: in a list and in a quote, of
    // tildes, one that a longer line of backticks opens, and one that nothing closes.
    Seq(
      "```js\nconst a = `b ${c}`; // ``d``\n```", "```\na\n```", "- one\n\n  ```\n  `a`\n  ```", "> ```\n> `a`\n> ```", "~~~\n`a`\n~~~", "````\n```\n`a`\n```\n````",
    ).foreach { code =>
      val e = new ExtractConvertInjectBackQuote()
      val out = e.extract(s"`x` [[[#!Markdown\nuse `y`\n\n$code\n\nand `z`\n]]] `w`")
      assertEquals(out.contains(code), true)
      assertEquals(values(e), List("<code>x</code>", "<code>y</code>", "<code>z</code>", "<code>w</code>"))
    }
    locally {
      val e = new ExtractConvertInjectBackQuote()
      assertEquals(e.extract("[[[#!Markdown\n```\n`a`\n]]] `b`").startsWith("[[[#!Markdown\n```\n`a`\n]]]"), true)
      assertEquals(values(e), List("<code>b</code>"))
    }
    // What the library does not read as one is not kept: a fence that ends with the quote it stands in,
    // and a line that is code only for being indented. A value hidden after it stays hidden.
    Seq("> ```\n> `a`\n\ns``hush``", "text\n\n    ```\n\ns``hush``", "- ```\n\ns``hush``", "```js `a`\ns``hush``").foreach { body =>
      val html = Interpreters.toHtmlString(s"[[[#!Markdown\n$body\n]]]")
      assertEquals((body, html.contains("MacroSecret"), html.contains("<code>hush</code>")), (body, true, false))
    }
    // Wherever the block's own lines end, and whatever its line breaks are.
    Seq("[[[#!Markdown\r\n```\r\n`a`\r\n```\r\n]]]", "[[[\n#!Markdown\n```\n`a`\n```]]]", "[[[#!read all\n#!Markdown\n~~~\n`a`\n~~~\n]]]").foreach { text =>
      val e = new ExtractConvertInjectBackQuote()
      assertEquals(e.extract(text), text)
      assertEquals(e.markupOnly(text).contains("`a`"), false)
    }
    // A line of backticks in any other block that is read as wiki is what it was.
    locally {
      val e = new ExtractConvertInjectBackQuote()
      assertEquals(e.extract("[[[#!Quote\n```\n`a`\n```\n]]]").contains("`a`"), false)
    }
    assertEquals(Interpreters.toHtmlString("[[[#!Markdown\n```js\nconst a = `b`;\n```\n]]]").contains("<pre><code class=\"language-js\">const a = `b`;\n</code></pre>"), true)

    // End to end: a #!Text block shows the literal backtick, not a code span.
    assertEquals(Interpreters.toHtmlString("[[[#!Text\n`code`\n]]]").contains("`code`"), true)
    assertEquals(Interpreters.toHtmlString("[[[#!Text\n`code`\n]]]").contains("<code>code</code>"), false)
    // End to end: what a Mermaid block hands to the browser is the diagram source, backtick and all.
    assertEquals(Interpreters.toHtmlString("[[[#!Mermaid\nA[`x`]\n]]]").contains("A[`x`]"), true)
    // End to end: the Kanban source the board parses still holds the backtick the card was written
    // with. This is the round trip -- what the board reads here is what it saves back.
    val kanbanHtml = Interpreters.toHtmlString("[[[#!Kanban\n=== ToDo\n==== card ==== #c1\n===== Description\nuse `Delete(32)`\n]]]")
    assertEquals(kanbanHtml.contains("use `Delete(32)`"), true)
    assertEquals(kanbanHtml.contains("<code>Delete(32)</code>"), false)
    // A wiki-like block still turns the backtick into a code span (unchanged behavior).
    assertEquals(Interpreters.toHtmlString("[[[#!Quote\n`code`\n]]]").contains("<code>code</code>"), true)
    // Outside a block a backtick still becomes a code span.
    assertEquals(Interpreters.toHtmlString("`code`").contains("<code>code</code>"), true)

    // s``value`` is a Secret (MacroSecret), ``value`` a Copyable. One pattern pairs them left to
    // right, so the closing backticks of ``hosts`` are not read as an `s``` opening.
    {
      def kinds(source: String): List[String] = {
        val e = new ExtractConvertInjectBackQuote()
        e.extract(source)
        values(e).map(html => if (html.contains("MacroSecret")) "secret" else if (html.contains("MacroCopyable")) "copyable" else html)
      }
      assertEquals(kinds("a s``pw`` b"), List("secret"))
      assertEquals(kinds("s``pw``"), List("secret"))
      assertEquals(kinds("``hosts`` and ``x``"), List("copyable", "copyable"))
      assertEquals(kinds("s``a`` ``b``"), List("secret", "copyable"))
      // After an ASCII letter the `s` is part of a word: items``x`` stays Copyable, its `items` kept.
      assertEquals(kinds("items``x``"), List("copyable"))
      // A Hangul syllable is not an ASCII letter, so the author meant the `s`.
      assertEquals(kinds("비번s``x``"), List("secret"))
      val e = new ExtractConvertInjectBackQuote()
      val out = e.extract("items``x`` s``y``")
      assertEquals(out.startsWith("items"), true)
      assertEquals(out.contains("s``"), false)
    }

    // A #!Graph and a #!Map are read as data, and keep the backticks they were written with.
    for (name <- Seq("Graph", "Map https://example.com/ Sheet `1`", "map")) {
      val block = s"[[[#!$name\na `b` -> ``c``\n]]]"
      assertEquals(new ExtractConvertInjectBackQuote().extract(s"x $block y"), s"x $block y")
    }

    // In a script, what a span says and not its HTML: here the JSON-LD of a #!Schema. A Secret says nothing.
    {
      val html = Interpreters.toHtmlString("`before`\n[[[#!Schema Movie\nname\tThe `\"x\"` ``</script>'y'`` s``pw``\n]]]\n`after`")
      val document = org.jsoup.Jsoup.parse(html)
      val jsonLd = play.api.libs.json.Json.parse(document.select("script[type=application/ld+json]").first.data)
      assertEquals((jsonLd \ "name").as[String], "The \"x\" </script>'y' ******")
      assertEquals(document.select("code").eachText().toArray.toSeq, Seq("before", "\"x\"", "after"))
    }

    // End to end: the value is in the masked field, not in the page's text.
    {
      val html = Interpreters.toHtmlString("id ``user`` / s``Fake!pw``")
      assertEquals(html.contains("""type="password""""), true)
      assertEquals(org.jsoup.Jsoup.parse(html).text().contains("Fake!pw"), false)
    }
  }
}
