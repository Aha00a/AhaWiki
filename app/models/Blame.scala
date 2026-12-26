package models

import logics.wikis.LineDiff

import scala.collection.immutable.ArraySeq
import scala.jdk.CollectionConverters._

class BlameItem[MetaData, Item](val metaData:MetaData, val item:Item)

class Blame[MetaData, Item](val seqBlameLine: IndexedSeq[BlameItem[MetaData, Item]] = IndexedSeq()) {
  def size: Int = seqBlameLine.size

  /** The lines of the next revision: those that were there before with whose they were, the others `metaData`'s. */
  def next(metaData: MetaData, seq: Seq[Item]): Blame[MetaData, Item] = {
    // In one pass. Until 2026-12-26 each change copied all the lines, into a list, in which the next
    // revision's comparison then went to each line it asked for from the first one on.
    val lines = ArraySeq.untagged.newBuilder[BlameItem[MetaData, Item]]
    var from = 0
    for (delta <- LineDiff(seqBlameLine.map(_.item), seq).getDeltas.asScala) {
      val source = delta.getSource
      lines ++= seqBlameLine.view.slice(from, source.getPosition)
      lines ++= delta.getTarget.getLines.asScala.map(new BlameItem[MetaData, Item](metaData, _))
      from = source.getPosition + source.size
    }
    lines ++= seqBlameLine.view.drop(from)
    new Blame(lines.result())
  }
}
