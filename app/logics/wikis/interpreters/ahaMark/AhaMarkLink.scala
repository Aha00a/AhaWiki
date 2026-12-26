package logics.wikis.interpreters.ahaMark

import com.aha00a.commons.Implicits._
import logics.wikis.ExtractConvertInject
import logics.wikis.RenderLimit.LimitedPattern
import models.ContextWikiPage

case class AhaMarkLink(uri: String, alias: String = "", noFollow: Boolean = false)(implicit wikiContext: ContextWikiPage) extends AhaMark {

  import models.tables.CalculatedLink

  import scala.xml.Elem
  import scala.xml.XML

  // Where the link goes. A code span in the address is what the span says: [`JsonResults`] goes to the
  // page JsonResults, and is shown as code. Until 2026-12-26 the span's HTML was the page's name.
  private lazy val address: String = ExtractConvertInject.replaceKeys(uri)(wikiContext.saidBySpan.get)
  lazy val uriNormalized: String = address.stripPrefix("wiki:")
  private lazy val uriShown: String = uri.stripPrefix("wiki:")
  lazy val aliasWithDefault: String = if (alias == null || alias.isEmpty) uriShown else alias

  import AhaMarkLink._

  // The page a link goes to, and what follows its name: the address is drawn from both, and the
  // link is stored by the name alone. One split for the two, so they cannot come to disagree; until
  // 2026-12-19 only the address split it.
  private lazy val nameAndSuffix: (String, String) = splitSuffix(uriNormalized)

  /**
   * A link to a place on the page it is on, an anchor (`#x`) or a query (`?q=10`), whether it is
   * written `[#x]` or `[wiki:#x]`. It is drawn as that place, and it is no link to a page, so it is
   * not stored as one. One check for the two: until 2026-12-19 the storing side
   * (`InterpreterWiki.extractLinkMarkup`) read the link as written, and stored `[wiki:#x]` as a link
   * to a page named "#x".
   */
  lazy val staysOnPage: Boolean = uriNormalized.startsWith("#") || uriNormalized.startsWith("?")

  private def toCountryFlagEmoji(alpha2Code: String): Option[String] = {
    val code = alpha2Code.trim
    if (!isIso3166Alpha2(code)) {
      None
    } else {
      Some(code.map(ch => Character.toChars(0x1F1E6 + (ch - 'A')).mkString).mkString)
    }
  }

  def toHtmlString(set: Set[String] = Set[String]()): String = {
    if (logics.wikis.PageNameLogic.isExternal(address) && runsScript(uriNormalized)) {
      // Shown as the text it was written as, not as a link: following it would run a script in
      // the reader's browser. `://` is all that makes a link external, so until 2026-12-01
      // `javascript://%0Aalert(1)` was a link anyone who could write a page could hand its readers.
      aliasWithDefault.escapeHtml()
    } else if (wikiContext.name == address) {
      // The page it is on: bold, not a link. Its words are text, as every other link's are. Until
      // 2026-12-05 they went out as written. A `#!Schema` value that is the page's own name comes
      // here unescaped, so on a page named `A & B` the block failed -- `<b>A & B</b>` is not XML --
      // and on a page whose name is markup, that markup was drawn.
      s"""<b>${aliasWithDefault.escapeHtml()}</b>"""
    } else {
      import com.aha00a.commons.utils.DateTimeUtil
      import com.aha00a.commons.utils.UriUtil
      import logics.DefaultPageLogic
      import logics.wikis.PageNameLogic
      import logics.wikis.PageNameUrl
      val external: Boolean = PageNameLogic.isExternal(address)
      val isSchema = uriNormalized.startsWith("schema:")
      val schemaTypeClass = if (isSchema) {
        uriNormalized.stripPrefix("schema:").trim match {
          case "" => Some("schema-link")
          case schemaType => Some(classMark(schemaType))
        }
      } else {
        None
      }
      val (pageName, suffix) = nameAndSuffix
      // An address outside the wiki is written to the page as the address a browser asks for, its
      // letters outside ASCII escaped, and shown as a reader reads it (below): written either way,
      // `https://ko.wikipedia.org/wiki/화이트_칼라` and its escaped form are one link. Until 2026-12-20
      // it went out as written, and most were written escaped -- `%ED%99%94…` was what a reader saw.
      // A page of the wiki has one address, and PageNameUrl spells it: what is written here is a
      // name, so a `?` in it is no query, a `#` at its end no anchor and a `%` no escape. What
      // follows the name, an anchor or a query, is escaped as a browser would escape it, and so is
      // a place on the page itself. Until 2026-12-25 the name went out as written. A client that
      // asks for an address as it found it sent the name's Korean as it was, which the server
      // refuses with 400 before the wiki sees the request: one of the two ways Meta's crawlers
      // fetch, 7,899 requests in five days (wiki page Dev Logs, «2026-12-25 에 나온 것»). And the name
      // as written was a second spelling of the page's address beside the canonical one,
      // `/w/schema:Movie` beside `/w/schema%3AMovie`, until the canonical one became this the same
      // day (PageNameUrl).
      val href: String =
        if (external) UriUtil.encodeNonAscii(uriNormalized)
        else if (staysOnPage) UriUtil.encodeNonAsciiAndSpaces(uriNormalized)
        else s"/w/${PageNameUrl.encode(pageName)}${UriUtil.encodeNonAsciiAndSpaces(suffix)}"
      val attrTarget: String = if (external) """ target="_blank" rel="noopener"""" else ""
      // The page set is asked first: most links name a page that exists. `Regex.matches` is the
      // whole-string match `String.matches` was, without compiling the pattern again per link.
      val isMissing = !(
        set.isEmpty ||
        external ||
        staysOnPage ||
        set.contains(pageName) ||
        // DateTimeUtil.regexIsoLocalDate.matches(uriNormalized) ||
        DateTimeUtil.regexYearDashMonth.matches(uriNormalized) ||
        DateTimeUtil.regexDashDashDashDay.matches(uriNormalized) ||
        DateTimeUtil.regexYear.matches(uriNormalized) ||
        DateTimeUtil.regexDashDashMonthDashDay.matches(uriNormalized) ||
        DateTimeUtil.regexDashDashMonth.matches(uriNormalized) ||
        DefaultPageLogic.isDefined(uriNormalized)
      )
      val countryFlagEmoji = toCountryFlagEmoji(uriNormalized)
      val classList = Seq(
        if (isSchema) Some("schema") else None,
        schemaTypeClass,
        if (countryFlagEmoji.isDefined) Some("iso3166-alpha2-link") else None,
        if (isMissing) Some("missing") else None,
      ).flatten
      val attrClass = if (classList.nonEmpty) s""" class="${classList.mkString(" ")}"""" else ""
      val attrRelMissing = if (isMissing) """ rel="nofollow"""" else ""
      val attrRel = if(noFollow) """ rel="nofollow"""" else ""
      val isUserPage = !external && uriNormalized.startsWith("User:")
      val rawDisplayText =
        if (isUserPage && (alias == null || alias.isEmpty)) {
          uriShown.stripPrefix("User:").trim
        } else if (isSchema && (alias == null || alias.isEmpty)) {
          uriShown.stripPrefix("schema:").trim
        } else if (external && (alias == null || alias.isEmpty)) {
          UriUtil.decodeNonAscii(uriShown)
        } else {
          aliasWithDefault
        }
      val displayText = countryFlagEmoji.map(flag => s"$flag ${rawDisplayText.escapeHtml()}").getOrElse(rawDisplayText.escapeHtml())
      val linkHtml = s"""<a href="${href.escapeHtmlAttribute()}"$attrTarget$attrClass$attrRelMissing$attrRel>${displayText}</a>"""

      if (isUserPage) {
        val nickname = uriNormalized.stripPrefix("User:").trim
        val profileImageUrl = logics.wikis.UserPageLogic.profileImageUrlByNickname(nickname)

        profileImageUrl
          .map { imageUrl =>
            s"""<span class="userInlineProfile"><a href="${href.escapeHtmlAttribute()}"$attrTarget$attrClass$attrRelMissing$attrRel><img src="${imageUrl.escapeHtmlAttribute()}" alt="${nickname.escapeHtmlAttribute()}" class="userInlineProfileImage"/>${displayText}</a></span>"""
          }
          .getOrElse(linkHtml)
      } else {
        linkHtml
      }
    }
  }

  /**
   * The link as stored, which backlinks, the adjacent-pages graph and the page map look a page up
   * by: to the page, without the anchor or query after its name. Until 2026-12-19 those were stored
   * with it, and `[끄적끄적201008#D2010-08-14 2010-08-14]` was not among the backlinks of
   * 끄적끄적201008. An address outside the wiki, which the page calculation leaves out, and a link
   * with no page name (`#x`, `?q=10` -- `staysOnPage`, which `InterpreterWiki.extractLinkMarkup`
   * leaves out) are stored as written.
   */
  def toLink(src: String): CalculatedLink = {
    val pageName = nameAndSuffix._1
    val dst = if (logics.wikis.PageNameLogic.isExternal(address) || pageName.isEmpty) uriNormalized else pageName
    CalculatedLink(src, dst, alias)
  }

  override def toHtml: Elem = XML.loadString(toHtmlString())
}

object AhaMarkLink {
  // Here rather than in each link: building the country set once per link was 6% of a render's
  // time (2026-10-07).
  private val iso3166Alpha2CodeSet: Set[String] = java.util.Locale.getISOCountries.toSet
  /** The classes that have the stylesheet draw a schema.org term's mark before a link: 🎞️ for `Movie`. */
  def classMark(term: String): String = "schema-link schema-" + term
    .replaceAll("([a-z0-9])([A-Z])", "$1-$2")
    .replaceAll("[^A-Za-z0-9]+", "-")
    .toLowerCase
  private val regexAlpha2 = """[A-Z]{2}""".limited
  /** A country's two-letter code, `KR`: the kind a link draws a flag for. */
  def isIso3166Alpha2(code: String): Boolean = regexAlpha2.matches(code) && iso3166Alpha2CodeSet.contains(code)
  private val regexSubdivision = """([A-Z]{2})-[A-Z0-9]{1,3}""".limited
  /** A country's code or one of its parts' (ISO 3166-2, `US-NY`): a place a map cannot look up by name. */
  def isIso3166Code(code: String): Boolean = code match {
    case regexSubdivision(country) => isIso3166Alpha2(country)
    case _ => isIso3166Alpha2(code)
  }
  /**
   * A page link split into the page name and what follows it: an anchor (`#x`) or a query
   * (`?revision=3`).
   *
   * A `?` starts a query only when what follows it has an `=`; otherwise it is part of the name, as
   * in `What If...?: Season One`. Until 2026-11-04 every `?` started a query, so that page drew as
   * a missing link whose address stopped at the `?`.
   */
  def splitSuffix(uri: String): (String, String) = regexAnchorOrQuery.findFirstMatchIn(uri) match {
    case Some(m) => (uri.substring(0, m.start), m.matched)
    case None => (uri, "")
  }
  private val regexAnchorOrQuery = """#.+$|\?(?=[^#]*=).*$""".limited

  /**
   * Whether a link written with `name` goes to the page of that very name, and not to an address, to
   * a place on the page the link is on, or to the page whose name ends where an anchor or a query
   * begins. For what writes links to pages it has the names of (WikiSnippet.pageLink).
   */
  def goesToPage(name: String): Boolean =
    !logics.wikis.PageNameLogic.isExternal(name) && !name.startsWith("wiki:") && !name.startsWith("?") && splitSuffix(name)._2.isEmpty

  /**
   * Whether following `uri` runs a script in the page: a `javascript:` address -- or `vbscript:` or
   * `data:`, which no wiki link needs -- read as a browser's URL parser reads an href, which first
   * drops leading spaces and control characters and every tab and line break, wherever they are.
   * Entities are no way round it: the href is escaped, `&` included, so the browser decodes back to
   * exactly this.
   */
  def runsScript(uri: String): Boolean =
    regexScheme.findPrefixMatchOf(uri.replaceAll("""[\t\n\r]""", "").dropWhile(_ <= ' '))
      .exists(m => scriptSchemes.contains(m.group(1).toLowerCase))
  private val regexScheme = """([a-zA-Z][a-zA-Z0-9+.-]*):""".limited
  private val scriptSchemes = Set("javascript", "vbscript", "data")
}
