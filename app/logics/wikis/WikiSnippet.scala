package logics.wikis

import com.aha00a.commons.Implicits._
import com.aha00a.commons.utils.EnglishCaseConverter
import com.aha00a.commons.utils.UriUtil
import logics.FrameText
import logics.ScreenLanguage.Language
import logics.wikis.interpreters.ahaMark.AhaMarkLink

/**
 * Markup the engine writes: the page for a name nobody has written, and the pieces every other
 * place that writes some is made of.
 *
 * A page's name goes into markup through `pageLink`, and any other text from outside the engine -- a
 * value, a class or a property a page declared, what an address held -- through `pageLink` or
 * `asLiteralText`. A name is whatever its author typed, and nothing looks at it when the page is
 * saved: RawHtml.refusal reads the text. Until 2026-12-26 eight places wrote `["$name"]` by
 * themselves, and `["[[Html(<img src=x onerror=...>)]]"]` is not a link but a macro: a page of that
 * name, which anyone with an account may make on an open wiki, ran its script for every reader of a
 * list that named it -- TitleIndex, Backlinks, the schema: pages, and every page it linked to.
 */
object WikiSnippet {

  // What AhaMark reads wherever it stands: a bracket opens a link, a macro or a block, a backtick a
  // code span, and a pair of braces names a variable -- one of the page's own, when the markup is
  // added to a page's text. A line ends at a break, and what follows is a line of its own, which
  // may be a heading or a list.
  private def isLineBreak(c: Char): Boolean = Character.isISOControl(c) || c == '\u2028' || c == '\u2029'
  private def isMarkup(c: Char): Boolean = "[]`{".indexOf(c) >= 0 || isLineBreak(c)

  /** Whether `name` has none of those in it: what a rename may write into a link of a page's text (LinkRename). */
  def holdsNoMarkup(name: String): Boolean = !name.exists(isMarkup)

  /**
   * Text made safe to drop into a line of wiki markup as literal text.
   *
   * The not-found snippet below builds AhaMark from the page name, and the name of a page that
   * does not exist is whatever the URL held. `[` opens a link, a macro (`[[Html(...)]]`) or a
   * block (`[[[#!Html ...]]]`), and the HTML macros emit their argument verbatim -- so until
   * 2026-09-15 `[[Html(<b>x</b>)]]` in the URL rendered as live markup on the not-found page, a
   * reflected XSS anyone could trigger with a link. Turning the brackets into parentheses (and a
   * backtick into an apostrophe, a pair of braces into parentheses too, a line break into a space)
   * means no construct can form; `<` is left for the renderer, which escapes it. A name that really
   * holds a bracket is only ever shown this way where it is text and not a link, so the cost is
   * cosmetic.
   */
  def asLiteralText(text: String): String =
    text.replace("{{", "((").replace("}}", "))").map {
      case '[' => '('
      case ']' => ')'
      case '`' => '\''
      case c if isLineBreak(c) => ' '
      case c => c
    }

  /**
   * A link to `page` that reads `label`, as markup, whatever the two hold.
   *
   * The first of three forms that can hold both. The quoted one, `["page" label]`, is what these
   * lists have always written, and holds anything without a quote or a mark of markup. The one with
   * a bar, `[page|label]`, holds a quote, and so a name with a nickname in it, `Benjamin "Ben"
   * Whittaker`, of which a wiki of films has dozens; it holds no bar, and does not begin with a
   * quote. The rest -- a bracket, and a name the first two would read as something other than the
   * page of that name (AhaMarkLink.goesToPage) -- is an Html macro in which the markup sees nothing.
   */
  def pageLink(page: String, label: String): String =
    if (!AhaMarkLink.goesToPage(page) || (page + label).exists(isMarkup)) pageLinkAsHtml(page, label)
    else if (!page.contains('"')) s"""["$page" $label]"""
    else if (!page.startsWith("\"") && !page.contains('|')) s"[$page|$label]"
    else pageLinkAsHtml(page, label)

  private def pageLinkAsHtml(page: String, label: String): String = htmlLink(s"/w/${PageNameUrl.encode(page)}", label)

  /** A link to `page` that reads as a link to it does: `schema:Movie` as Movie. */
  def pageLink(page: String): String =
    if (AhaMarkLink.goesToPage(page) && !page.exists(c => c == '"' || isMarkup(c))) s"""["$page"]"""
    else pageLink(page, page)

  /** A numbered list in three columns: what the engine draws a list of pages, or of values, as. */
  def columns(items: Seq[String]): String =
    sm"""<Columns count="3" gap="16" minWidth="220">
       |${items.map(item => s" 1. $item").mkString("\n")}
       |</Columns>"""

  def pageColumns(pages: Seq[String]): String = columns(pages.map(page => pageLink(page)))

  /**
   * `name` as the id a heading of it is given (`== Title == #id`). The id is read as markup before it
   * is one, like the rest of the line, and goes into attributes, so it keeps letters, digits and
   * `_`, `:` and `-`, and has a hyphen for any run of the rest.
   */
  def headingId(name: String): String = name.replaceAll("""[^\p{L}\p{N}_:-]+""", "-")

  /**
   * The heading of a class among others: a link to `page`, how many pages the class has, and the
   * class's own name for the id. Left to itself the id is the title, number and all, and a link to
   * `#Restaurant-(27)` leads nowhere once there is a 28th.
   *
   * `idSuffix` is for a heading of the class the page itself is of: the title of `schema:Article` is
   * Article, and so is its id, and of two places with one id a link goes to the first.
   */
  def classHeading(mark: String, page: String, cls: String, count: Int, idSuffix: String = ""): String =
    s"$mark ${pageLink(page, EnglishCaseConverter.pascalCase2TitleCase(cls))} ($count) $mark #${headingId(cls)}$idSuffix"

  /**
   * A link as an Html macro, for a name that may hold anything: the address comes escaped -- a
   * page's by `PageNameUrl.encode`, a query's value by `UriUtil.encodeURIComponent` -- the text is
   * escaped, and what the markup would read in either is spelt out. A `)`, because the macro's
   * argument ends at the first one, and since 2026-12-26 a bracket, a backtick, a brace and a line
   * break too: a block is looked for before a macro is, so `[[[#!Markdown` in one name and `]]]` in
   * the next made a block of what stood between them. As HTML spells them, which a browser reads
   * back: escaped as an address, as `)` was until 2026-12-26, it was a second address of a page such
   * as `XXX (MovieSeries)`. `text` is escaped here; `before` goes in as it is, so it is FrameText's
   * words alone.
   */
  private def htmlLink(href: String, text: String, before: String = ""): String = {
    val link = s"""<a href="$href" rel="nofollow">$before${text.escapeHtml()}</a>"""
    s"[[Html(${link.flatMap(c => if (c == ')' || isMarkup(c)) s"&#${c.toInt};" else c.toString)})]]"
  }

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
    else s"== ${FrameText("notFound.similar", language)}\n" + similar.map(n => " * " + pageLinkAsHtml(n, n)).mkString("\n") + "\n"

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
    // The address ends at a quote in this form of a link; the label may hold one.
    def search(url: String, label: String, engine: String): String =
      " * " + t("notFound.search").replace("{link}", s"""["${url.replace("\"", "%22")}" $label]""").replace("{engine}", engine)
    sm"""= $safeName
       |${t("notFound.body")}
       |${similarLinks(similar, language)}== ${t("notFound.actions")}
       | * [[Html(<a href="?action=edit" rel="nofollow">${t("notFound.create")}</a>)]]${templateLinks(templates, language)}
       | * ${t("notFound.searchWiki").replace("{link}", htmlLink(s"/search?q=${UriUtil.encodeURIComponent(name)}", name))}
       |${search(s"https://google.com/search?q=$safeName", safeName, "Google")}
       |${search(s"https://google.com/search?q=$safeName wiki", s"$safeName wiki", "Google")}
       |${search(s"https://duckduckgo.com/?q=$safeName", safeName, "DuckDuckGo")}
       |${search(s"https://duckduckgo.com/?q=$safeName wiki", s"$safeName wiki", "DuckDuckGo")}
       |"""
  }

  def notFoundWithDayHeader(name: String, language: Language): String = "[[DayHeader]]\n" + notFound(name, Seq.empty, language)
}
