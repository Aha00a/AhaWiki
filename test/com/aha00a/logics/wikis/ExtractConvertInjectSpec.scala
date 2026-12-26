package com.aha00a.logics.wikis

import logics.wikis.ExtractConvertInject
import models.ContextWikiPage
import org.scalatest.freespec.AnyFreeSpec

import scala.collection.mutable

/** `inject` puts each converted block back where its key was. It used to call `String.replace` once
  * per key; it now reads the text once and asks what has the form of a key what it is. These are the
  * cases where the two could have parted. */
class ExtractConvertInjectSpec extends AnyFreeSpec {
  private implicit val wikiContext: ContextWikiPage = null

  // A key has the form of a UUID: that is how it is found.
  private val k1 = "00000000-0000-0000-0000-000000000001"
  private val k2 = "00000000-0000-0000-0000-000000000002"

  private class Upper(keys: String*) extends ExtractConvertInject {
    private val nextKey = mutable.Queue(keys: _*)
    val converted: mutable.Buffer[String] = mutable.Buffer.empty
    override def getUniqueKey: String = nextKey.dequeue()
    override def extract(s: String): String = extractByMarkers(s)
    override def convert(s: String)(implicit wikiContext: ContextWikiPage): String = { converted += s; s.toUpperCase }
  }

  "puts every block back in place, every occurrence of its key" in {
    val e = new Upper(k1, k2)
    val extracted = e.extract("a [[[x]]] b [[[y]]] c")
    assert(extracted === s"a $k1 b $k2 c")
    assert(e.inject(s"$extracted $k1") === "a X b Y c X")
    assert(e.inject(s"$k1$k2-$k1") === "XY-X")
  }

  "converts every block in order, even one whose key is no longer in the text" in {
    val e = new Upper(k1, k2)
    e.extract("[[[x]]] [[[y]]]")
    assert(e.inject(s"only $k2 is left") === "only Y is left")
    assert(e.converted === Seq("x", "y"))
  }

  // A later block can hold an earlier key: a code span written inside a ``double`` one is pulled
  // first, and the single one around it then takes its key along. Replacing key by key had already
  // passed the earlier key when the later text went in, so the earlier key stayed as written.
  "leaves an earlier key that arrives inside a later block's text" in {
    val e = new Upper()
    e.arrayBuffer += k1 -> "x"
    e.arrayBuffer += k2 -> s"$k1 in here"
    assert(e.inject(k2) === s"$k1 IN HERE")
  }

  "a key listed twice keeps its first text" in {
    val e = new Upper()
    e.arrayBuffer += k1 -> "first"
    e.arrayBuffer += k1 -> "second"
    assert(e.inject(s"$k1 $k1") === "FIRST FIRST")
  }

  "text with no blocks comes back as it was" in {
    assert(new Upper().inject("plain") === "plain")
  }

  "leaves alone what only looks like a key" in {
    val e = new Upper(k1)
    e.extract("[[[x]]]")
    val cut = k1.dropRight(1)
    Seq(cut, s"-$cut-", k2, "2026-12-26 - 2026-12-31", "--------", s"${k1.take(9)}$k1".take(40)).foreach(s => assert(e.inject(s) === s))
    assert(e.inject(s"${k1.take(9)}$k1") === s"${k1.take(9)}X")
    assert(e.inject(s"$cut$k1") === s"${cut}X")
  }

  // Until 2026-12-26 the second was an exception, and so was a text of some thousand blocks: each
  // block was a call inside the one before it.
  "an opening mark with no closing one after it is text" in {
    val e = new Upper(k1)
    assert(e.extract("a [[[x b") === "a [[[x b")
    assert(e.extract("a [[[x]]] b [[[y c") === s"a $k1 b [[[y c")
    assert(e.extract("]]] a [[[") === "]]] a [[[")
  }

  "takes out blocks by the hundred thousand" in {
    val count = 100000
    val e = new Upper((1 to count).map(i => f"00000000-0000-0000-0000-$i%012d"): _*)
    val extracted = e.extract("[[[x]]]" * count)
    assert(extracted.length === 36 * count)
    assert(e.inject(extracted) === "X" * count)
  }

  "knows its keys, including ones extracted after it was first asked" in {
    val e = new Upper(k1, k2)
    e.extract("[[[x]]]")
    assert(e.contains(k1))
    assert(!e.contains(k2))
    e.extract("[[[y]]]")
    assert(e.extracted(k2) === Some("y"))
    assert(e.extracted(k1) === Some("x"))
    assert(!e.contains("plain"))
  }
}
