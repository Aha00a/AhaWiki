package com.aha00a.tests.unit

import com.aha00a.commons.Implicits._
import com.aha00a.tests.TestUtil
import com.github.difflib.DiffUtils
import logics.wikis.LineDiff
import models.Blame

import scala.jdk.CollectionConverters._

object BlameUnit {
  def run(testUtil: TestUtil): Unit = {
    import testUtil.assertEquals

    class MetaData(val revision: Int)

    assertEquals(new Blame().size, 0)
    val blame1 = new Blame().next(new MetaData(1), "A".splitLinesSeq())
    assertEquals(blame1.size, 1)
    assertEquals(blame1.seqBlameLine(0).metaData.revision, 1)

    val blame2 = blame1.next(new MetaData(2), "B".splitLinesSeq())
    assertEquals(blame2.seqBlameLine(0).metaData.revision, 2)

    val blame3 = blame2.next(new MetaData(3), "a\nb\nc\nd\ne".splitLinesSeq())
    assertEquals(blame3.size, 5)

    val blame4 = blame3.next(new MetaData(4), "a\nb\nd\ne".splitLinesSeq())
    assertEquals(blame4.size, 4)
    assertEquals(blame4.seqBlameLine.map(_.item), Seq("a", "b", "d", "e"))

    val b1 = new Blame().next(new MetaData(1), "1\n1\n1\n2\n2\n2\n2\n1\n1\n1".splitLinesSeq())
    val b2 = b1.next(new MetaData(2), "1\n1\n2\n2\n1\n1".splitLinesSeq())
    assertEquals(b2.size, 6)
    assertEquals(b2.seqBlameLine.map(_.item), Seq("1", "1", "2", "2", "1", "1"))

    // Several changes in one revision: a line put in, one replaced by two, two taken out, one at each end.
    def said(blame: Blame[MetaData, String]): String = blame.seqBlameLine.map(l => s"${l.item}${l.metaData.revision}").mkString(" ")
    val several = new Blame[MetaData, String]().next(new MetaData(1), Seq("a", "b", "c", "d", "e", "f", "g"))
      .next(new MetaData(2), Seq("A", "b", "x", "c", "y", "z", "e", "h"))
    assertEquals(said(several), "A2 b1 x2 c1 y2 z2 e1 h2")
    assertEquals(said(several.next(new MetaData(3), Seq("b", "x", "c", "y", "e", "h", "i"))), "b1 x2 c1 y2 e1 h2 i3")
    assertEquals(said(several.next(new MetaData(3), Seq())), "")

    // What LineDiff finds without looking is what the library would have.
    for ((before, after) <- Seq("" -> "", "" -> "a b", "a b" -> "", "a b" -> "c", "a b" -> "b", "a a" -> "a")) {
      val (from, to) = (before.split(" ").toSeq.filter(_.nonEmpty), after.split(" ").toSeq.filter(_.nonEmpty))
      assertEquals(LineDiff(from, to).toString, DiffUtils.diff(from.asJava, to.asJava).toString)
    }
    // It would have looked for ten minutes here.
    def lines(side: String): Seq[String] = (1 to 100000).map(side + _)
    val anew = new Blame[MetaData, String]().next(new MetaData(1), lines("a")).next(new MetaData(2), lines("b"))
    assertEquals(anew.seqBlameLine.map(_.metaData.revision).distinct, Seq(2))
  }
}
