package logics.wikis

import com.aha00a.commons.Implicits._
import com.aha00a.commons.utils.UriUtil
import logics.FrameText
import logics.ScreenLanguage.Language

object WikiSnippet {

  /**
   * A page name made safe to drop into wiki markup as literal text.
   *
   * The not-found snippet below builds AhaMark from the page name, and the name of a page that
   * does not exist is whatever the URL held. `[` opens a link, a macro (`[[Html(...)]]`) or a
   * block (`[[[#!Html ...]]]`), and the HTML macros emit their argument verbatim -- so until
   * 2026-09-15 `[[Html(<b>x</b>)]]` in the URL rendered as live markup on the not-found page, a
   * reflected XSS anyone could trigger with a link. Turning the brackets into parentheses (and a
   * backtick into an apostrophe) means no construct can form; `<` is left for the renderer, which
   * escapes it. A name that really holds a bracket is only ever shown this way on its not-found
   * page, so the cost is cosmetic.
   */
  def asLiteralText(name: String): String =
    name.replace("[", "(").replace("]", ")").replace("`", "'")

  /**
   * A link as an Html macro, for a name that may hold anything: the address comes escaped -- a
   * page's by `PageNameUrl.encode`, a query's value by `UriUtil.encodeURIComponent` -- the text is
   * escaped, and `)` is spelt out in both because the macro's argument ends at the first one and
   * neither escapes it. As HTML spells it, which a browser reads back: escaped as an address, as it
   * was until 2026-12-26, it was a second address of a page such as `XXX (MovieSeries)`. `text` is
   * escaped here; `before` goes in as it is, so it is FrameText's words alone.
   */
  private def htmlLink(href: String, text: String, before: String = ""): String =
    s"""[[Html(${s"""<a href="$href" rel="nofollow">$before${text.escapeHtml()}</a>""".replace(")", "&#41;")})]]"""

  /**
   * One line per template the reader may use, each linking to the editor on this page with that
   * template's text. Each starts with its own newline, so that no template means no blank line to
   * split the list.
   */
  private def templateLinks(templates: Seq[String], language: Language): String =
    templates.map { template =>
      // A value of the query, not a page's address: every mark escaped, the colon too.
      "\n * " + htmlLink(s"?action=edit&amp;template=${UriUtil.encodeURIComponent(template)}", PageTemplate.label(template), FrameText("notFound.fromTemplate", language) + " ")
    }.mkString

  /**
   * The pages whose names are close to this one (SimilarPageNames), under a heading of their own,
   * when there are any; nothing at all when there are none.
   */
  private def similarLinks(similar: Seq[String], language: Language): String =
    if (similar.isEmpty) ""
    else s"== ${FrameText("notFound.similar", language)}\n" + similar.map(n => " * " + htmlLink(s"/w/${PageNameUrl.encode(n)}", n)).mkString("\n") + "\n"

  /**
   * The page for a name nobody has written, in the reader's language (FrameText). The texts go
   * into this markup as they are, so FrameText keeps them free of the characters that would open
   * a link or close the Html macro. `similar` is what it offers under «did you mean»; the search of
   * this wiki is a link to its search page, not results drawn here, since that search reads every
   * page's text and a missing page is asked for by every crawler that follows an old address.
   */
  def notFound(name: String, templates: Seq[String], language: Language, similar: Seq[String] = Seq.empty): String = {
    val safeName = asLiteralText(name)
    def t(key: String): String = FrameText(key, language)
    def search(url: String, label: String, engine: String): String =
      " * " + t("notFound.search").replace("{link}", s"""["$url" $label]""").replace("{engine}", engine)
    s"""= $safeName
       |${t("notFound.body")}
       |${similarLinks(similar, language)}== ${t("notFound.actions")}
       | * [[Html(<a href="?action=edit" rel="nofollow">${t("notFound.create")}</a>)]]${templateLinks(templates, language)}
       | * ${t("notFound.searchWiki").replace("{link}", htmlLink(s"/search?q=${UriUtil.encodeURIComponent(name)}", name))}
       |${search(s"https://google.com/search?q=$safeName", safeName, "Google")}
       |${search(s"https://google.com/search?q=$safeName wiki", s"$safeName wiki", "Google")}
       |${search(s"https://duckduckgo.com/?q=$safeName", safeName, "DuckDuckGo")}
       |${search(s"https://duckduckgo.com/?q=$safeName wiki", s"$safeName wiki", "DuckDuckGo")}
       |""".stripMargin
  }

  def notFoundWithDayHeader(name: String, language: Language): String = "[[DayHeader]]\n" + notFound(name, Seq.empty, language)
}
