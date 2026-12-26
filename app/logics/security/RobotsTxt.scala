package logics.security

import scala.util.matching.Regex

/**
 * What /robots.txt asks of crawlers, written once: Home.robotsTxt serves it, and FilterAccessLog
 * answers 403 to a request it disallows when the User-Agent names itself a crawler.
 *
 * Until 2026-12-21 the file was all there was, and it asked only those that read it. meta-webindexer
 * never did. From 12-14 to 12-21 the crawlers that named themselves asked for what it disallows some
 * 20,000 to 60,000 times a day, nearly all of it meta-webindexer: the edit screen of every page
 * (answered 403 for want of a login), its history, diff, raw and blame, and the /api/ calls a page's
 * scripts make once a crawler that runs them has drawn it. Wiki page Dev BotDetection, «robots.txt».
 *
 * Who is held to it is decided by the name a User-Agent gives itself, never by an address: the
 * collectors of 2026-11-08 came from some 2,000 /16 blocks (wiki page Dev Page), and the same
 * addresses fetch what robots.txt allows. A browser, or an agent fetching on someone's behalf --
 * ChatGPT-User, Claude-User -- is not a crawler and is not held to it, as RFC 9309 has it.
 */
object RobotsTxt {

  /** A rule's path as RFC 9309 writes it: `*` for any run of characters, a final `$` for the end. */
  final case class Rule(allows: Boolean, path: String) {
    private val pattern: Regex = {
      val anchored = path.endsWith("$")
      val body = if (anchored) path.dropRight(1) else path
      (body.split("\\*", -1).map(Regex.quote).mkString(".*") + (if (anchored) "\\z" else "")).r
    }

    def matches(uri: String): Boolean = pattern.findPrefixOf(uri).isDefined
    def line: String = s"${if (allows) "Allow" else "Disallow"}: $path"
  }
  def Allow(path: String): Rule = Rule(allows = true, path)
  def Disallow(path: String): Rule = Rule(allows = false, path)

  final case class Group(agents: Seq[String], rules: Seq[Rule])

  val Groups: Seq[Group] = Seq(
    Group(Seq("Linguee"), Seq(Disallow("/"))),
    Group(Seq("SemrushBot"), Seq(Disallow("/"))),
    Group(Seq("SemrushBot-SA"), Seq(Disallow("/"))),
    Group(Seq("*"), Seq(
      Allow("/"),
      Disallow("/Admin"),
      Disallow("/api/"),
      Disallow("/actions/"),
      Disallow("/account"),
      Disallow("/login"),
      Disallow("/logout"),
      Disallow("/ws/"),
      Disallow("/dev/"),
      // Search results are already X-Robots-Tag: noindex.
      Disallow("/preview"),
      Disallow("/search"),
      // The history, blame, raw, diff and edit screens of every page (2026-11-08). They were already
      // noindex and linked nofollow. A `?` inside a page name is %3F in its address, so no page is
      // left out with them.
      Disallow("/*?action="),
    )),
  )

  def text(host: String): String =
    Groups.map(group => (group.agents.map(agent => s"User-agent: $agent") ++ group.rules.map(_.line)).mkString("\n"))
      .mkString("", "\n\n", "\n\n") + s"Sitemap: https://$host/sitemap.xml\n"

  /**
   * Whether `uri` -- the path and the query, as a crawler matches robots.txt against them -- is one
   * the file asks this User-Agent not to fetch, and the User-Agent says it is a crawler.
   *
   * The groups that name it, if any do; otherwise the `*` group, for a crawler that names itself
   * only as one. Of the rules that match, the longest decides, and an Allow wins a tie (RFC 9309
   * 2.2.2). /robots.txt itself is always allowed.
   */
  def refuses(userAgent: String, uri: String): Boolean = {
    val claimed = names(userAgent)
    val named = Groups.filter(_.agents.exists(agent => agent != "*" && claimed.exists(_.equalsIgnoreCase(agent))))
    val rules =
      if (named.nonEmpty) named.flatMap(_.rules)
      else if (claimed.exists(isCrawlerName)) Groups.filter(_.agents.contains("*")).flatMap(_.rules)
      else Nil
    uri != "/robots.txt" && disallows(rules, uri)
  }

  def disallows(rules: Seq[Rule], uri: String): Boolean =
    rules.filter(_.matches(uri)).maxByOption(rule => (rule.path.length, rule.allows)).exists(!_.allows)

  // A contact address, which crawlers put in their User-Agent: `+https://…/crawler`, `+http://…/bot.html`,
  // `+claudebot@anthropic.com`. Its words are not names -- ChatGPT-User's ends in `openai.com/bot`.
  private def isAddress(run: String): Boolean = run.contains("://") || run.contains("@") || run.contains("www.")
  // Each of these goes over the text once, however long it is, because every request is read here,
  // before anything else, and a header may be 8,000 characters. Until 2026-12-26 one pattern looked for
  // an address from every character on, `[^\s;(),]*(?:://|@|www\.)[^\s;(),]*`, and a User-Agent of that
  // length with no address in it took a second and a half of the processor.
  private val Run: Regex = """[^\s;(),]+""".r
  private val Word: Regex = """[A-Za-z0-9_-]+""".r
  private val Compatible: Regex = """(?i)\bcompatible\b""".r

  /**
   * The names a User-Agent gives itself: each word outside its comments, each `name/version` inside
   * one, and each word of a comment that says `compatible` -- `(compatible; Bytespider; …)`. Not the
   * other words of a comment, which describe the machine: `(Linux; Android 10; CUBOT X30)` is a
   * phone, whose maker's name ends in "bot".
   */
  def names(userAgent: String): Seq[String] = {
    val text = Run.replaceSomeIn(userAgent, run => if (isAddress(run.matched)) Some(" ") else None)
    val outside = new StringBuilder
    val comments = Seq.newBuilder[String]
    val comment = new StringBuilder
    var depth = 0
    text.foreach { c =>
      if (c == '(') { if (depth > 0) comment += ' '; depth += 1 }
      else if (c == ')' && depth > 0) {
        depth -= 1
        if (depth == 0) { comments += comment.toString; comment.clear() } else comment += ' '
      }
      else if (depth > 0) comment += c
      else outside += c
    }
    if (comment.nonEmpty) comments += comment.toString
    Word.findAllIn(outside.toString).toSeq ++ comments.result().flatMap { inside =>
      if (Compatible.findFirstIn(inside).isDefined) Word.findAllIn(inside).toSeq
      else Word.findAllMatchIn(inside).filter(word => inside.startsWith("/", word.end)).map(_.matched).toSeq
    }
  }

  // Crawlers that do not say so in their name. Each is here because the access log showed it asking
  // for what robots.txt disallows.
  private val KnownCrawlers: Set[String] = Set("meta-externalagent")
  private val CrawlerWord: Regex = """(?i).*(bot|crawler|spider|indexer)""".r

  /** `Googlebot`, `meta-webindexer`, `Slackbot-LinkExpanding`, `spider`: one of its parts says what it is. */
  def isCrawlerName(name: String): Boolean =
    KnownCrawlers.contains(name.toLowerCase) || name.split("[-_]").exists(CrawlerWord.matches)
}
