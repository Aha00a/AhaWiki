package logics.security

import org.scalatest.freespec.AnyFreeSpec

class RobotsTxtSpec extends AnyFreeSpec {
  import RobotsTxt._

  // User-Agents as the production access log had them in December 2026.
  private val metaWebindexer = "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/159.0.0.0 Safari/537.36 (compatible; meta-webindexer/1.1 (+https://developers.facebook.com/docs/sharing/webmasters/crawler))"
  private val metaExternalagent = "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/145.0.0.0 Safari/537.36 (compatible; meta-externalagent/1.1 (+https://developers.facebook.com/docs/sharing/webmasters/crawler))"
  private val claudeBot = "Mozilla/5.0 AppleWebKit/537.36 (KHTML, like Gecko; compatible; ClaudeBot/1.0; +claudebot@anthropic.com)"
  private val googlebot = "Mozilla/5.0 (Linux; Android 6.0.1; Nexus 5X Build/MMB29P) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/158.0.8127.107 Mobile Safari/537.36 (compatible; Googlebot/2.1; +http://www.google.com/bot.html)"
  private val bytespider = "Mozilla/5.0 (compatible; Bytespider; spider-feedback@bytedance.com) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/70.0.0.0 Safari/537.36"
  private val petalBot = "Mozilla/5.0 (Linux; Android 7.0;) AppleWebKit/537.36 (KHTML, like Gecko) Mobile Safari/537.36 (compatible; PetalBot;+https://webmaster.petalsearch.com/site/petalbot)"
  private val applebot = "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_5) AppleWebKit/605.1.15 (KHTML, like Gecko) Version/13.1.1 Safari/605.1.15 (Applebot/0.1; +http://www.apple.com/go/applebot)"
  private val sogou = "Sogou web spider/4.0(+http://www.sogou.com/docs/help/webmasters.htm#07)"
  private val telegram = "TelegramBot (like TwitterBot)"
  private val semrush = "Mozilla/5.0 (compatible; SemrushBot/7~bl; +http://www.semrush.com/bot.html)"
  private val semrushSa = "Mozilla/5.0 (compatible; SemrushBot-SA/0.97; +http://www.semrush.com/bot.html)"
  private val linguee = "Linguee Bot (http://www.linguee.com/bot; bot@linguee.com)"

  private val chrome = "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/143.0.0.0 Safari/537.36"
  private val cubotPhone = "Mozilla/5.0 (Linux; Android 10; CUBOT X30 Build/QP1A.190711.020) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/120.0.0.0 Mobile Safari/537.36"
  private val chatGptUser = "Mozilla/5.0 AppleWebKit/537.36 (KHTML, like Gecko); compatible; ChatGPT-User/1.0; +https://openai.com/bot"
  private val claudeUser = "Claude-User (claude-code/2.1; +https://support.anthropic.com/)"
  private val facebookPreview = "facebookexternalhit/1.1 (+http://www.facebook.com/externalhit_uatext.php)"

  private val crawlers = Seq(metaWebindexer, metaExternalagent, claudeBot, googlebot, bytespider, petalBot, applebot, sogou, telegram)
  private val notCrawlers = Seq(chrome, cubotPhone, chatGptUser, claudeUser, facebookPreview, "node", "curl/7.81.0", "")

  "a crawler that names itself" - {
    "is refused what the * group disallows" in {
      for (ua <- crawlers; uri <- Seq("/w/FrontPage?action=history", "/w/FrontPage?action=edit", "/api/links/FrontPage", "/search?q=a", "/login"))
        assert(refuses(ua, uri), s"$ua\n$uri")
    }

    "is not refused what it allows" in {
      for (ua <- crawlers; uri <- Seq("/", "/w/FrontPage", "/w/schema:Movie", "/sitemap.xml", "/robots.txt", "/public/css/wiki.css", "/w/FrontPage?rev=3"))
        assert(!refuses(ua, uri), s"$ua\n$uri")
    }

    "is refused everything by a group that names it, and still allowed robots.txt" in {
      for (ua <- Seq(semrush, semrushSa, linguee)) {
        assert(refuses(ua, "/w/FrontPage"), ua)
        assert(!refuses(ua, "/robots.txt"), ua)
      }
    }
  }

  "a User-Agent that is not a crawler is refused nothing" in {
    for (ua <- notCrawlers; uri <- Seq("/w/FrontPage?action=history", "/api/v1/page/FrontPage", "/search?q=a", "/login"))
      assert(!refuses(ua, uri), s"$ua\n$uri")
  }

  // The filter reads it of every request, and it may be as long as a request's headers may be. Until
  // 2026-12-26 the patterns that take an address out of it went over the rest of it at each of its
  // characters: eight thousand took more than a second.
  "a User-Agent of eight thousand characters is read at once" in {
    val threads = java.lang.management.ManagementFactory.getThreadMXBean
    for (piece <- Seq("a", "a.", "http", "https://", "://", "a@", "(", "; ", "+", " ", "compatible", "bot")) {
      val ua = piece * (8000 / piece.length)
      refuses(ua, "/w/FrontPage")
      val before = threads.getCurrentThreadCpuTime
      refuses(ua, "/w/FrontPage")
      val milliseconds = (threads.getCurrentThreadCpuTime - before) / 1000000
      assert(milliseconds < 300, s"$piece $milliseconds")
    }
  }

  "names" - {
    "are not the words of an address" in {
      assert(names(chatGptUser).contains("ChatGPT-User"))
      assert(!names(chatGptUser).exists(isCrawlerName))
      assert(!names(claudeBot).contains("claudebot"))
      assert(names(claudeBot).contains("ClaudeBot"))
    }

    "are not the words that describe the machine" in {
      assert(!names(cubotPhone).contains("CUBOT"))
      assert(names(cubotPhone).contains("Build"))
    }

    "find a group by its whole name only" in {
      assert(names(semrushSa).contains("SemrushBot-SA"))
      assert(!names(semrushSa).contains("SemrushBot"))
    }
  }

  "rules" - {
    "the longest that matches decides, and an Allow wins a tie" in {
      val rules = Seq(Allow("/"), Disallow("/w/Secret"), Allow("/w/Secret/Open"), Disallow("/x"), Allow("/x"))
      assert(!disallows(rules, "/w/Open"))
      assert(disallows(rules, "/w/Secret/Closed"))
      assert(!disallows(rules, "/w/Secret/Open/More"))
      assert(!disallows(rules, "/x"))
    }

    "* matches any run of characters, and a final $ the end" in {
      val rules = Seq(Disallow("/*?action="), Disallow("/*.gif$"))
      assert(disallows(rules, "/w/Page?action=raw"))
      assert(!disallows(rules, "/w/Page%3Faction=raw"))
      assert(disallows(rules, "/a/b.gif"))
      assert(!disallows(rules, "/a/b.gif?x=1"))
    }

    "a rule's characters are only characters" in {
      assert(!disallows(Seq(Disallow("/a.c")), "/abc"))
      assert(disallows(Seq(Disallow("/a.c")), "/a.c/d"))
    }

    "no rule allows" in {
      assert(!disallows(Nil, "/anything"))
    }
  }

  "the file" - {
    val file = text("example.com")

    "begins with the first group and ends with the sitemap of the host it was asked for" in {
      assert(file.startsWith("User-agent: Linguee\nDisallow: /\n\nUser-agent: SemrushBot\n"))
      assert(file.endsWith("\n\nSitemap: https://example.com/sitemap.xml\n"))
    }

    "holds every rule the filter holds a crawler to, in its group" in {
      for (group <- Groups)
        assert(file.contains((group.agents.map(agent => s"User-agent: $agent") ++ group.rules.map(_.line)).mkString("\n")), group)
      assert(file.contains("User-agent: *\nAllow: /\nDisallow: /Admin\n"))
      assert(file.contains("\nDisallow: /*?action=\n"))
    }
  }
}
