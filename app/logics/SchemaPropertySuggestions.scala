package logics

import models.tables.CalculatedSchemaOrg.ClsPropCnt

/**
 * What the editor offers at the start of a line in a `#!Schema` block: the properties of its
 * classes, the likeliest first.
 *
 *  1. What the pages of these classes have, the most written first.
 *  2. What the pages of their nearest relatives have, of what these classes may have: of the
 *     classes under these, and when those have no pages, of the classes under the ones right over
 *     these, and so on up. The first distillery of a wiki is offered what its restaurants have.
 *  3. The rest of what these classes may have, by the vocabulary: their own properties, then those
 *     of the classes right over them, and so on up to Thing's.
 *
 * Until 2026-12-26 it was the first, and of the vocabulary the classes' own properties alone. Most
 * of what a page writes belongs to a class further up -- `name` is Thing's and `address` is
 * Place's -- and Restaurant, Country and OperatingSystem have no property of their own, so the
 * first page of such a class was offered nothing. The editor shows thirty names at most, which is
 * what the order is for. How the orders compare on aha00a.com is on wiki page Dev Editor.
 */
object SchemaPropertySuggestions {

  /** `used` is what every class of the wiki has (models.tables.CalculatedSchemaOrg.selectPropCounts). */
  def of(classes: Seq[String], used: Seq[ClsPropCnt]): Seq[String] =
    (mostWritten(used.filter(u => classes.contains(u.cls))).map(_._1) ++ ofRelatives(classes, used) ++ ofVocabulary(classes)).distinct

  /** Each property with how often it is written, the most first. */
  def mostWritten(used: Seq[ClsPropCnt]): Seq[(String, Int)] =
    used.groupMapReduce(_.prop)(_.cnt)(_ + _).toSeq.sortBy { case (prop, cnt) => (-cnt, prop) }

  /** What the vocabulary gives these classes: their own properties by name, then those of the classes right over them, and so on up. */
  def ofVocabulary(classes: Seq[String]): Seq[String] =
    levelsUp(classes).flatMap(level => CalculatedSchemaOrg.seqProperty.filter(_.domainIncludes.exists(level.contains)).map(_.id).sorted).distinct

  private def ofRelatives(classes: Seq[String], used: Seq[ClsPropCnt]): Seq[String] = {
    val theirs = ofVocabulary(classes).toSet
    levelsUp(classes).iterator.map { level =>
      val relatives = CalculatedSchemaOrg.classAndBelow(level: _*).toSet -- classes
      mostWritten(used.filter(u => relatives(u.cls) && theirs(u.prop))).map(_._1)
    }.find(_.nonEmpty).getOrElse(Seq())
  }

  /** These classes, then the ones right over them, and so on up, each class once and where it is nearest. */
  private def levelsUp(classes: Seq[String]): Seq[Seq[String]] =
    Seq.unfold((classes, Set.empty[String])) { case (level, below) =>
      Option.when(level.nonEmpty) {
        val seen = below ++ level
        (level, (level.flatMap(CalculatedSchemaOrg.getParents).distinct.filterNot(seen), seen))
      }
    }
}
