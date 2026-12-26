package logics.wikis

import com.aha00a.commons.utils.UriUtil

import java.net.URLDecoder

/**
 * How a page name becomes a URL segment, and how it comes back.
 *
 * A page has one address: `/w/` and what `encode` gives of its name. Everything on the server that
 * writes a page's address calls `encode` -- a link in a page's text, the canonical link, the
 * sitemap, a list, a redirect, a notification -- and a script calls `AhaWiki.PageNameUrl.encode`
 * (public/js/AhaWiki.PageNameUrl.js), which is the same rule written again for a browser. One list
 * of names and their addresses, test/page-name-url.fixture.json, holds both to it, and
 * test/page-name-url.test.mjs fails when a source file spells an address by itself.
 *
 * The spelling is the name as far as an address can hold it. Letters outside ASCII, spaces and
 * every mark that means something to whatever reads an address are escaped, as JavaScript's
 * `encodeURIComponent` escapes them; the colon and the comma stay as written, which a path may hold
 * as they are (RFC 3986, `pchar`): `/w/schema:Movie`, `/w/Avengers:%20Endgame`.
 *
 * It was two spellings twice. Until 2026-08-10 the encode was written out in eight places and had
 * drifted into two forms; that day it became this one function, in `encodeURIComponent`'s form,
 * because the scripts already used the function of that name. That form escapes a colon, and the
 * links in a page's text were never brought under it: they wrote the name as typed. So
 * `schema:Movie` was `/w/schema:Movie` from a link and `/w/schema%3AMovie` from the canonical link,
 * the sitemap and the lists, on the same page more often than not, and a crawler fetched both. On
 * 2026-12-25 the owner chose one, the colon's: most links were already written so, and it reads as
 * the name does. What that gave up is the built-in function on the script's side, which is why the
 * scripts have a function of their own and the list above holds the two together. `&`, `+`, `/`,
 * `?`, `#` and `%` stay escaped: something that reads an address may take each for more than a
 * letter of a name. Wiki page Dev Page, «페이지명과 URL», has the counts.
 *
 * Both spellings open the page -- `decode` reads either -- and neither is sent on to the other.
 */
object PageNameUrl {

  /**
   * A page name as the path segment after `/w/`: `/w/${encode(name)}`. Only there: at the start of
   * a relative address, what stands before a colon is read as a scheme.
   */
  def encode(pageName: String): String = {
    // Escaped, a name is up to nine times as long, and a link's may be as long as the page it is on.
    RenderLimit.spend(3L * pageName.length)
    UriUtil.encodeURIComponent(pageName).replace("%3A", ":").replace("%2C", ",")
  }

  /**
   * The inverse, for a name arriving from a route.
   *
   * `+` is escaped to `%2B` first. Without that, `URLDecoder` reads a literal `+` in a page
   * name as the space it means in a query string, and the page is looked up under the wrong
   * name.
   */
  def decode(nameEncoded: String): String =
    URLDecoder.decode(nameEncoded.replace("+", "%2B"), "UTF-8")
}
