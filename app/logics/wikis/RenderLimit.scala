package logics.wikis

import java.lang.management.ManagementFactory
import java.util.concurrent.{Semaphore, TimeUnit}
import java.util.regex.Matcher
import scala.collection.mutable
import scala.concurrent.duration._
import scala.util.control.NoStackTrace
import scala.util.matching.Regex

/**
 * How much it may take to draw one text, or to read its links and its schema.org values off it, or to
 * tell one revision of it from another (LineDiff).
 *
 * What a text costs is up to whoever wrote it, and a preview draws what anyone sends. Until
 * 2026-12-26 nothing but the text said when to stop, and there were three ways never to:
 *
 *   - Text inside text: a day page that shows its own month (`[[InlineDays]]`), a block in a block in
 *     a block. The thread ran out of stack, and that is an error Pekko ends the process for -- at
 *     every view of the page, and again whenever its links and terms were calculated.
 *   - Text that makes text: a page that includes the next one twice, a variable written a thousand
 *     times. The process has a heap of half a gigabyte, and ends when it is full.
 *   - One long line: most patterns of AhaMark go over the rest of the line at every character that
 *     could open something, so a line of `[` costs the square of its length. The text of a request
 *     may be two megabytes, and a thread that had begun on one never came back.
 *
 * So all of it spends from an account of the thread's, opened by the outermost drawing (`within`) and
 * closed with it: its time, by its own clock and by the wall's; the characters it makes, every copy
 * of them; and how deep one drawing stands in another. When it is spent, an [[Exceeded]] goes through
 * everything up to `within`, which puts something else where the text would have been. Each block and
 * each macro keeps its own failures (Interpreters.render), but not this one: the rest of the text
 * would only fail one piece at a time.
 *
 * The characters stand for the heap: one of them for three bytes at the most, of what a drawing has
 * at a time. What is many small things rather than one long text costs more than its characters,
 * then: a line, a cell of a table, a mark in a Markdown text. And one account's worth fits in the
 * heap, but not ten: so only so many drawings go on at once past the size of an ordinary page
 * (`waitForTurn`).
 *
 * The account is the thread's rather than the context's because most of what spends it -- a pattern,
 * the pieces a text is taken apart into -- has no context, and because the time is the thread's.
 */
object RenderLimit {
  /** The text is too much; the message says in what. */
  final class Exceeded(what: String) extends RuntimeException(what) with NoStackTrace

  /**
   * @param cpu        what the thread itself may work.
   * @param clock      what may pass on the clock, waiting for the database or for vi included. nginx
   *                   waits 60 seconds for an answer, so nobody would see a later one.
   * @param characters what may be made, every copy counted. The largest page there is, a list of
   *                   the six thousand roles in the films of a wiki, takes a quarter of it.
   * @param depth      how many drawings may stand inside one another. A block in a page is two: the
   *                   block, and the text in it.
   */
  case class Limits(cpu: FiniteDuration, clock: FiniteDuration, characters: Long, depth: Int)

  val Default: Limits = Limits(cpu = 10.seconds, clock = 60.seconds, characters = 30000000L, depth = 60)

  /**
   * `f` under the limit. The outermost on this thread opens the account, and when it is spent gives
   * `instead` of the reason, which has nothing left to spend and so is made when the account is closed.
   * One inside is a drawing deeper in the same account, and lets what stops it pass.
   */
  def within[A](f: => A)(instead: String => A): A = under(Default)(f)(instead)

  /** `within`, with limits of the caller's: the specs', which cannot wait ten seconds for each text. */
  def under[A](limits: Limits)(f: => A)(instead: String => A): A = {
    val opened = account.get
    if (opened != null) opened.deeper(f)
    else {
      val mine = new Account(limits)
      account.set(mine)
      val made =
        try Right(f)
        catch {
          case e: Exceeded => Left(e.getMessage)
          // The depth is limited, but a pattern has a depth of its own: java.util.regex calls itself for
          // each turn of a group whose turns differ in length, as a letter and an emoji do.
          case _: StackOverflowError => Left(OutOfStack)
        }
        finally {
          account.remove()
          mine.close()
        }
      made.fold(instead, identity)
    }
  }

  /** `f` under the limit, for a caller that has nothing to put in its place: an [[Exceeded]] when it is spent. */
  def whole[A](f: => A): A = within(f)(reason => throw new Exceeded(reason))

  /**
   * `f`, one of many that a caller goes over in one account: what is too much gets `instead`, and the
   * others go on. Once the account is spent each of them is given up at once.
   */
  def each[A](f: => A)(instead: String => A): A =
    try whole(f)
    catch {
      case e: Exceeded => instead(e.getMessage)
      case _: StackOverflowError => instead(OutOfStack)
    }

  private val OutOfStack = "it ran out of stack"

  /** `n` characters about to be made, or work about as much. Free outside a drawing. */
  def spend(n: Long): Unit = {
    val opened = account.get
    if (opened != null) opened.spend(n)
  }

  /** `html`, which is about to be taken apart into Jsoup's tree: a few objects for each element. */
  def spendOnTree(html: String): Unit = spend(4L * html.length)

  /** `text`, which is about to be split into its lines: each is an object or two, and a few more in what is made of it. */
  def spendOnLines(text: String): Unit = spend(100L * (1 + text.count(_ == '\n')))

  /** `text`, which has just been made. */
  def made(text: String): String = {
    spend(text.length)
    text
  }

  /** Where a library writes the text it makes, a piece at a time: every piece is counted before it is kept. */
  final class Counted extends Appendable {
    private val text = new java.lang.StringBuilder

    override def append(s: CharSequence): Counted = append(s, 0, s.length)
    override def append(s: CharSequence, start: Int, end: Int): Counted = {
      spend(end - start)
      text.append(s, start, end)
      this
    }
    override def append(c: Char): Counted = {
      spend(1)
      text.append(c)
      this
    }
    override def toString: String = text.toString
  }

  /**
   * What the outermost drawing on this thread has used until now, when that is more than a quarter
   * of what it may. For the log: a page that grows should be seen before it is cut.
   */
  def nearly: Option[String] = Option(account.get).filter(_.isOutermost).flatMap(_.nearly)

  /** `f`, unless it is asked for while `name` is being drawn already: `instead` then. */
  def notInsideItself[A](name: String)(f: => A)(instead: => A): A = {
    val opened = account.get
    if (opened == null) f
    else if (!opened.drawing.add(name)) instead
    else try f finally opened.drawing.remove(name)
  }

  // Past this a drawing is a long one, as a few pages in ten thousand are.
  private val LongFrom = 5000000L
  private val turns = new Semaphore(2, true)

  private val account = new ThreadLocal[Account]
  private val threads = ManagementFactory.getThreadMXBean
  private val CharactersBetweenLooks = 10000L

  private final class Account(limits: Limits) {
    private val cpuAtStart = threads.getCurrentThreadCpuTime
    private val clockAtStart = System.nanoTime()
    private var characters = 0L
    private var nextLook = CharactersBetweenLooks
    private var depth = 0
    private var hasTurn = false
    val drawing: mutable.Set[String] = mutable.Set.empty

    private def cpu: FiniteDuration = (threads.getCurrentThreadCpuTime - cpuAtStart).nanos
    private def clock: FiniteDuration = (System.nanoTime() - clockAtStart).nanos

    def isOutermost: Boolean = depth == 0

    def nearly: Option[String] = {
      val (cpuNow, clockNow) = (cpu, clock)
      if (cpuNow * 4 > limits.cpu || clockNow * 4 > limits.clock || characters * 4 > limits.characters)
        Some(s"${cpuNow.toMillis}ms of ${limits.cpu}, ${clockNow.toMillis}ms of ${limits.clock} by the clock, $characters of ${limits.characters} characters")
      else None
    }

    /** Asks the clocks. */
    def look(): Unit = {
      if (cpu > limits.cpu) throw new Exceeded(s"it takes more than ${limits.cpu}")
      if (clock > limits.clock) throw new Exceeded(s"it takes more than ${limits.clock}")
    }

    def spend(n: Long): Unit = {
      characters += n
      if (characters > limits.characters)
        throw new Exceeded(s"it comes to more than ${limits.characters} characters")
      if (characters > LongFrom && !hasTurn) waitForTurn()
      if (characters >= nextLook) {
        nextLook = characters + CharactersBetweenLooks
        look()
      }
    }

    /** Two long drawings may go on at once, one for each processor; a third waits for as long as its clock allows. */
    private def waitForTurn(): Unit = {
      hasTurn = turns.tryAcquire((limits.clock - clock).toMillis, TimeUnit.MILLISECONDS)
      if (!hasTurn) throw new Exceeded(s"it takes more than ${limits.clock}")
    }

    def close(): Unit = if (hasTurn) turns.release()

    def deeper[A](f: => A): A = {
      if (depth >= limits.depth)
        throw new Exceeded(s"it stands inside itself more than ${limits.depth} deep")
      depth += 1
      try {
        look()
        f
      } finally depth -= 1
    }
  }

  implicit class LimitedPattern(private val pattern: String) extends AnyVal {
    /** `.r`, for a pattern that goes over what someone wrote: [[LimitedRegex]]. */
    def limited: LimitedRegex = new LimitedRegex(pattern)
  }

  /**
   * A pattern for an author's text: it stops when the drawing it is part of has spent its time, and
   * outside one -- a search goes over pages too -- when it has read the text absurdly often. Java's
   * matcher asks nobody whether to go on, but it reads the text through `charAt`, so it is the text
   * that stops it. A short text is handed over as it is: no pattern here takes long over one, and
   * most texts are short.
   */
  final class LimitedRegex(expression: String) extends Regex(expression) {
    private def watched(s: CharSequence): CharSequence = if (s == null || s.length < ShortText) s else new Watched(s.toString)

    /** The matcher itself, for reading a text in steps (`region`). */
    def matcher(s: String): Matcher = pattern.matcher(watched(s))

    override def unapplySeq(s: CharSequence): Option[List[String]] = super.unapplySeq(watched(s))
    override def matches(source: CharSequence): Boolean = super.matches(watched(source))
    override def findAllIn(source: CharSequence): Regex.MatchIterator = super.findAllIn(watched(source))
    override def findAllMatchIn(source: CharSequence): Iterator[Regex.Match] = super.findAllMatchIn(watched(source))
    override def findFirstIn(source: CharSequence): Option[String] = super.findFirstIn(watched(source))
    override def findFirstMatchIn(source: CharSequence): Option[Regex.Match] = super.findFirstMatchIn(watched(source))
    override def findPrefixOf(source: CharSequence): Option[String] = super.findPrefixOf(watched(source))
    override def findPrefixMatchOf(source: CharSequence): Option[Regex.Match] = super.findPrefixMatchOf(watched(source))
    override def replaceAllIn(target: CharSequence, replacement: String): String = super.replaceAllIn(watched(target), replacement)
    override def replaceAllIn(target: CharSequence, replacer: Regex.Match => String): String = super.replaceAllIn(watched(target), replacer)
    override def replaceSomeIn(target: CharSequence, replacer: Regex.Match => Option[String]): String = super.replaceSomeIn(watched(target), replacer)
    override def replaceFirstIn(target: CharSequence, replacement: String): String = super.replaceFirstIn(watched(target), replacement)
    override def split(toSplit: CharSequence): Array[String] = super.split(watched(toSplit))
  }

  private val ShortText = 200
  private val ReadsBetweenLooks = 1L << 16
  private val ReadsWithoutAccount = 1L << 29

  private final class Watched(s: String) extends CharSequence {
    private var reads = 0L

    override def charAt(index: Int): Char = {
      reads += 1
      if ((reads & (ReadsBetweenLooks - 1)) == 0) look()
      s.charAt(index)
    }

    private def look(): Unit = {
      val opened = account.get
      if (opened != null) opened.look()
      else if (reads > ReadsWithoutAccount) throw new Exceeded("a pattern reads it too often")
    }

    override def length: Int = s.length
    override def subSequence(start: Int, end: Int): CharSequence = s.substring(start, end)
    override def toString: String = s
  }
}
