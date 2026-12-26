package logics.wikis.interpreters

import actors.ActorGeocode.Geocode
import com.aha00a.colors.Color
import com.aha00a.colors.GradientPreset
import com.aha00a.commons.Implicits._
import com.aha00a.commons.utils.Using
import logics.wikis.RenderLimit
import logics.wikis.interpreters.InterpreterTable.convert
import logics.wikis.macros.MacroError
import models._
import models.tables.GeocodeCache
import models.tables.CalculatedLink
import models.tables.CalculatedLink.DstMaxMinCount
import models.tables.Site
import org.supercsv.io.CsvListReader
import org.supercsv.prefs.CsvPreference

import java.io.StringReader
import java.net.URLEncoder

object InterpreterMap extends TraitInterpreter {


  case class Location(
                       name:String,
                       exists: Boolean,
                       address:String,
                       scoreRaw:String,
                       raw:Seq[String]
                     ) {


    val score: Double = scoreRaw.toDoubleOrZero

    // A place with no score, or 0, has a small white dot with a grey rim. Until 2026-12-26 its dot's
    // radius was its score, so it had none, and a name of the palest grey: it was nowhere to be seen.
    private val scored: Boolean = score > 0
    val fillOpacity: Double = if (scored) score / 10 else 1
    val color: Color = GradientPreset.ahaWikiMap.getColor(score / 10)

    val strokeColor: String = if (scored) (color / 1.2).toHashString else "#757575"
    val fillColor: String = color.toHashString
    /** The dot's radius in px: the score, or for a low one what can still be seen and pressed. */
    val scale: Double = math.max(score, 4)
    /** How far under the dot's middle its name is, in radii: 10px from the rim whatever the size. */
    val nameDrop: Double = 1 + 10 / scale
    val urlMap:String = address.toOption.map(u => s"https://www.google.com/maps/search/${URLEncoder.encode(u, "utf-8")}").getOrElse("")
  }

  case class LocationLatLngDstMaxMinCount(location: Location, latLng: LatLng, dstMaxMinCount: DstMaxMinCount)

  /**
   * Where each of the places comes in the order their names are written on the map, 0 for the first:
   * by score, and of those with the same one by visits. A name is left out where one before it is in
   * its way (public/js/AhaWiki.Map.js).
   */
  def nameOrder(places: Seq[LocationLatLngDstMaxMinCount]): Seq[Int] = {
    val best = places.toVector.zipWithIndex.sortBy { case (place, _) =>
      (-place.location.score, -Option(place.dstMaxMinCount).map(_.count).getOrElse(0L))
    }
    best.map(_._2).zipWithIndex.sorted.map(_._2)
  }

  /** One place, in RenderLimit's characters: its row of the table and what the map reads of it come to so many. */
  private val CostOfPlace = 2000L

  def parse(pageContent: PageContent)(implicit wikiContext: ContextWikiPage): (Seq[String], Seq[Location]) = {
    val setPageName: Set[String] = wikiContext.setPageNameByPermission
    Using(new CsvListReader(new StringReader(pageContent.content), CsvPreference.TAB_PREFERENCE)) { listReader =>
      val rowColumnData: Seq[Seq[String]] = convert(listReader)
      // An empty block has no header row to read. `.head` threw here, which the page answered as
      // a 500; now an empty block parses to nothing and toHtmlString says what is missing.
      val head: Seq[String] = rowColumnData.headOption.getOrElse(Seq.empty)
      val tail: Seq[Seq[String]] = rowColumnData.drop(1)
      RenderLimit.spend(CostOfPlace * tail.size)

      val indexName = head.indexOf("Name")
      val indexScore = head.indexOf("Score")
      val indexAddress = head.indexOf("Address")

      //noinspection ZeroIndexToHead
      val seqLocation: Seq[Location] = tail.map(row => {
        val name = row.getOrElse(indexName, "")
        Location(name, setPageName.contains(name), row.getOrElse(indexAddress, ""), row.getOrElse(indexScore, ""), row)
      })

      (head, seqLocation)
    }
  }

  /**
   * Which of a map's columns the drawing reads for what, and which get a drop-down filter.
   *
   * A `#!Map` names its columns itself (`Name`, `Score`, `Address`, `Tag`, `Category`), and those
   * are the defaults. A `#!Query` drawn as a map (InterpreterQuery, `view map`, since 2026-12-22)
   * names them by the properties it shows -- `ratingValue`, `address`, `keywords` -- and its cells
   * may hold several values each, so its drop-downs are given their options and pick a row when any
   * one of its values is the one chosen (`anyOf`). A `Tag` cell holds one value, and tablesorter
   * gathers the options from the cells (`selects`).
   *
   * `openingHours` are the columns of opening hours, each cell the values with tabs between them:
   * drawn read (OpeningHours) and filtered by the day of the week (InterpreterQuery, since 2026-12-23).
   * A `#!Map`'s `영업시간` is the owner's own shorthand and stays text.
   *
   * `rateable` are the rows whose rating the reader may set from the table, as from a #!Query
   * table (PageRating.control); a `#!Map`'s rows are not pages' ratings and have none.
   *
   * `sorted` is the column the rows come sorted by and whether downwards, for the table to mark as
   * a #!Query table's is (QueryEngine.Spec.sortedColumn); a `#!Map`'s rows are in the order written.
   */
  case class Columns(
    name: String = "Name",
    score: String = "Score",
    address: String = "Address",
    selects: Seq[String] = Seq("Tag", "Category"),
    onlyAvailable: Seq[String] = Seq("Category"),
    anyOf: Seq[(String, Seq[String])] = Seq.empty,
    openingHours: Seq[String] = Seq.empty,
    rateable: Set[String] = Set.empty,
    sorted: Option[(Int, Boolean)] = None,
  )

  /** Why there is no map, or None when the site has the keys for Google's APIs. */
  def missingKeys(implicit wikiContext: ContextWikiPage): Option[String] = {
    val geocodingKey = wikiContext.applicationConf.AhaWiki.google.credentials.api.Geocoding.key()
    val mapJavaScriptApiKey = wikiContext.applicationConf.AhaWiki.google.credentials.api.MapsJavaScriptAPI.key()
    if (geocodingKey.isNullOrEmpty || mapJavaScriptApiKey.isNullOrEmpty) Some("Please setup Geocoding and MapsJavaScriptAPI key in your application.conf")
    else None
  }

  override def toHtmlString(content: String)(implicit wikiContext: ContextWikiPage): String = {
    val pageContent: PageContent = PageContent(content)
    if (missingKeys.isDefined) {
      return MacroError.toHtmlString(s"[[[#!Map Error - ${missingKeys.get}]]]")
    }

    val (seqHeader, seqLocation) = parse(pageContent)
    // A block with no header row, or one that names neither column the map reads, has nothing to
    // put on a map. Saying so is the same answer the missing-key case above gives; before
    // 2026-09-25 it was an exception and the page did not open.
    if (seqHeader.isEmpty || (!seqHeader.contains("Name") && !seqHeader.contains("Address"))) {
      return MacroError.toHtmlString("[[[#!Map Error - The first line has to name the columns, and needs at least Name or Address.]]]")
    }

    val query: Map[String, String] = "Name,Score,Tag,Category,Comment,Address".split(",")
      .map(q => (q, wikiContext.requestWrapper.getQueryString(q).getOrElse(""))).filter(_._2.isNotNullOrEmpty).toMap
    draw(pageContent.argument.getOrElse(0, ""), pageContent.argument.getOrElse(1, ""), seqHeader, seqLocation, query, Columns())
  }

  /**
   * The map and its table, for the locations given: each one's point from the stored coordinates of
   * its address (asked of Google when there are none yet), and its visits from the date pages that
   * link to its name. A `#!Map` and a `#!Query` drawn as a map both come here.
   */
  def draw(
    url: String,
    sheetName: String,
    seqHeader: Seq[String],
    seqLocation: Seq[Location],
    query: Map[String, String],
    columns: Columns,
  )(implicit wikiContext: ContextWikiPage): String = {
    val mapJavaScriptApiKey = wikiContext.applicationConf.AhaWiki.google.credentials.api.MapsJavaScriptAPI.key()
    wikiContext.withConnection { implicit connection =>
      implicit val site: Site = wikiContext.site

      val seqDstMaxMinCount: Seq[DstMaxMinCount] = CalculatedLink.selectDstMaxMinCountWhereSrcIsDatePage(seqLocation.map(_.name))
      val mapDstMaxMinCount: Map[String, DstMaxMinCount] = seqDstMaxMinCount.map(_.dst).zip(seqDstMaxMinCount).toMap

      val seqGeocodeCache: Seq[GeocodeCache] = GeocodeCache.select(seqLocation.map(_.address))
      val mapAddressLatLng: Map[String, LatLng] = seqGeocodeCache.map(geocodeCache => (geocodeCache.address, geocodeCache.latLng)).toMap
      val seqLocationWithCalculatedField = seqLocation.map(location => {
        val latLng = mapAddressLatLng.get(location.address) match {
          case Some(latLng) => latLng
          case _ =>
            if (location.address.isNotNullOrEmpty)
              wikiContext.geocodeActor ! Geocode(location.address)

            LatLng.Empty
        }

        LocationLatLngDstMaxMinCount(location, latLng, mapDstMaxMinCount.getOrElse(location.name, null))
      })
      views.html.Wiki.map(
        mapJavaScriptApiKey,
        url,
        sheetName,
        seqHeader,
        seqLocationWithCalculatedField,
        query,
        columns,
      ).toString()
    }
  }

  override def toSeqLink(content: String)(implicit wikiContext: ContextWikiPage): Seq[CalculatedLink] = {
    val pageContent: PageContent = PageContent(content)
    val (_, seqLocation) = parse(pageContent)
    val links = seqLocation.filter(l => wikiContext.setPageNameByPermission.contains(l.name)).map(l => CalculatedLink(wikiContext.name, l.name, ""))
    links
  }
}
