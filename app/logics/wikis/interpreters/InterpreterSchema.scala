package logics.wikis.interpreters

import com.aha00a.commons.Implicits._
import com.aha00a.commons.utils.DateTimeUtil
import com.aha00a.commons.utils.EnglishCaseConverter
import com.aha00a.commons.utils.Hangul
import com.aha00a.commons.utils.UriUtil
import logics.wikis.RenderLimit
import logics.wikis.RenderLimit.LimitedPattern
import logics.wikis.RenderingMode
import logics.wikis.interpreters.ahaMark.AhaMarkLink
import logics.wikis.macros.MacroAttachment
import logics.wikis.macros.MacroPeriod
import models.ContextWikiPage
import models.PageContent
import play.api.libs.json.{JsArray, JsObject, JsString, JsValue, Json}

import scala.util.matching.Regex
import scala.xml.XML

object InterpreterSchema extends TraitInterpreter {

  import models.tables.CalculatedLink
  import models.tables.CalculatedSchemaOrg

  // A block may name several classes: `[[[#!Schema SoftwareApplication SoftwareSourceCode` is how
  // six pages already describe a program together with the code it is built from. Only the first
  // was read, so the rest were dropped without a word -- which is why those pages looked like they
  // were carrying properties from the wrong class.
  case class ParseResult(schemaClasses: Seq[String], seqSeqField: Seq[Seq[String]]) {
    def hasClass: Boolean = schemaClasses.nonEmpty

    /** RDFa's `typeof` takes the classes separated by spaces, so this is the attribute's value. */
    def typeofValue: String = schemaClasses.mkString(" ")
  }

  object ParseResult {
    /** One class, written as one string. Splits, so a caller may still pass "A B". */
    def apply(schemaClass: String, seqSeqField: Seq[Seq[String]]): ParseResult =
      ParseResult(schemaClass.split("""\s+""").toSeq.filter(_.isNotNullOrEmpty), seqSeqField)
  }

  def createPageContent(content: String): PageContent = {
    val pageContent: PageContent = PageContent(content)
    // The interpreter lookup ignores case (Interpreters.getInterpreter), so `#!schema` reaches
    // here too. Until 2026-09-12 this compared case-sensitively, and the exception failed the
    // whole page with a 500.
    if (!pageContent.interpreter.exists(_.equalsIgnoreCase(name)))
      throw new Exception(s"pageContent.interpreter is not $name")

    pageContent
  }

  // What a block's cells, links and classes cost, in RenderLimit's characters. A link is read back
  // as XML and written again, a cell is looked at a dozen times, and the editor's preview goes over
  // schema.org's whole tree for each class the block names.
  private val CostOfCell = 300
  private val CostOfLink = 300
  private val CostOfClass = 5000

  def parse(pageContent: PageContent): ParseResult = {
    // A class named twice is one class: it is stored once, and its link would be drawn twice.
    val schemaClasses: Seq[String] = pageContent.argument.filter(_.isNotNullOrEmpty).distinct
    val seqSeqField: Seq[Seq[String]] = fieldsOf(pageContent.content)
    RenderLimit.spend(seqSeqField.map(_.size.toLong).sum * CostOfCell)
    ParseResult(schemaClasses, seqSeqField)
  }

  private def fieldsOf(content: String): Seq[Seq[String]] =
    content.splitLinesSeq().filter(_.isNotNullOrEmpty).filterNot(_.startsWith("#"))
      .map(_.splitTabsSeq().filter(_.isNotNullOrEmpty)).filter(_.nonEmpty)

  val mapPair: Map[String, String] = Seq(
    "birthDate" -> "deathDate",
    "startDate" -> "endDate",
    "actor" -> "character",
  ).toMap
  // Two properties that often hold the same places: where a work is set and where it was shot.
  // aha00a.com's SchemaConvention has both written even when they agree -- each is its own list,
  // and an empty one means «not found» -- so when they agree the reader would see the places
  // twice. They are drawn as one row then, and each value keeps both properties for RDFa.
  // When they differ they are drawn as they are written, one row each.
  val mapSame: Map[String, String] = Seq(
    "contentLocation" -> "locationCreated",
  ).toMap
  private val imageKeys = Set("image", "logo")
  private def imagesAmong(seqSeqField: Seq[Seq[String]]): Seq[String] =
    seqSeqField.collect { case key +: values if imageKeys.contains(key) => values }.flatten

  /** The pictures named by a block with this content, the lines under its `#!Schema`, as they are written. */
  def imagesOf(content: String): Seq[String] = imagesAmong(fieldsOf(content))
  private val urlKeys = Set("url", "codeRepository", "sameAs")
  // locationCreated starts with Location rather than ending with it, so until 2026-12-20 it was a
  // plain link: a work's places had a map where it was set and none where it was shot.
  private val locationKeys = Set("address", "geo", "location", "foundingLocation", "birthPlace", "locationCreated")
  private val attachmentMacroRegex: Regex = """^\[\[Attachment\((.*)\)]]$""".limited

  /** `same`: the pair holds the same values, drawn once with both properties (mapSame). */
  case class DisplayField(key: String, values: Seq[String], pairKey: Option[String] = None, pairValues: Seq[String] = Seq.empty, same: Boolean = false)

  def mergeFieldsForDisplay(seqSeqField: Seq[Seq[String]], mapPair: Map[String, String] = mapPair, mapSame: Map[String, String] = mapSame): Seq[DisplayField] = {
    val buffer = scala.collection.mutable.ArrayBuffer.empty[DisplayField]
    var i = 0
    while (i < seqSeqField.size) {
      val seqNow = seqSeqField(i)
      val key = seqNow.head
      val values = seqNow.tail

      val seqNext: Option[Seq[String]] = seqSeqField.lift(i + 1)
      val paired = mapPair.get(key)
        .flatMap { pairKey =>
          seqNext.filter(next => next.head == pairKey && values.size == next.tail.size)
            .map(next => DisplayField(key, values, Some(pairKey), next.tail))
        }
      // The same places in another order are the same places.
      val merged = paired.orElse(mapSame.get(key)
        .flatMap { pairKey =>
          seqNext.filter(next => next.head == pairKey && values.toSet == next.tail.toSet)
            .map(next => DisplayField(key, values, Some(pairKey), next.tail, same = true))
        })

      merged match {
        case Some(v) =>
          buffer += v
          i += 2
        case None =>
          buffer += DisplayField(key, values)
          i += 1
      }
    }
    buffer.toSeq
  }

  def mergeFields(seqSeqField: Seq[Seq[String]], mapPair: Map[String, String] = mapPair): Seq[Seq[String]] = {
    val (seqSeqFieldNew, skip) = seqSeqField.sliding(2).foldLeft((Seq.empty[Seq[String]], false)) {
      case ((acc, false), Seq(_)) => (acc, false)
      case ((acc, true), Seq(_, _)) => (acc, false)
      case ((acc, false), Seq(seqNow, seqNext)) =>
        val key1 = seqNow.head
        val key2 = seqNext.head

        mapPair.get(key1).filter(_ == key2) match {
          case Some(_) =>
            val mergedValues = seqNow.tail.zipAll(seqNext.tail, "", "").flatMap { case (a, b) => Seq(a, b) }
            (acc :+ (s"$key1 $key2" +: mergedValues), true)
          case None =>
            (acc :+ seqNow, false)
        }
      case (state, _) => state
    }
    if (skip) seqSeqFieldNew else seqSeqFieldNew :+ seqSeqField.last
  }

  // Not private: MacroAroundThisDay asks the same question of the properties it finds in the database,
  // and the answer has to be the one this renderer gives.
  def isDateKey(key: String): Boolean = key.startsWith("date") || key.endsWith("Date")
  /**
   * A day nobody wrote down, as a date's value: `dissolutionDate ?` says a restaurant has gone out of
   * business and leaves open when (since 2026-12-28). That it has such a day is the statement, and a
   * map draws the place by it (InterpreterQuery); a year made up to have something to write would be
   * read as known. Drawn as written -- there is no day page to go to and no time since to reckon --
   * and left out of the JSON-LD, where schema.org has no word for it and a date is expected.
   */
  val UnknownDate: String = "?"
  def isUnknownDate(key: String, value: String): Boolean = isDateKey(key) && value.trim == UnknownDate
  // One question for drawing a place and for storing it: a property drawn as a map is split into
  // its Korean address's steps when stored. Until 2026-12-20 only locationKeys were split, and
  // contentLocation -- drawn as a place, by its name -- was stored as written.
  private def isLocationKey(key: String): Boolean = locationKeys.contains(key) || key.endsWith("Location")
  private def attachmentMacroArgument(v: String): Option[String] = v.trim match {
    case attachmentMacroRegex(argument) => Some(argument)
    case _ => None
  }
  private def isAttachmentMacroValue(v: String): Boolean = attachmentMacroArgument(v).isDefined
  /** The addresses of the pictures among these that are on another server, as a block's `src` has them. */
  def pictureUrls(images: Seq[String]): Seq[String] =
    images.filterNot(isAttachmentMacroValue).map(normalizeUrlValue(_, None)).filter(_.matches("^https?://.*"))

  // The JSON-LD and an image's src get the address a browser asks for, letters outside ASCII
  // escaped: a reader may write it either way (AhaMarkLink, which draws the link the same way).
  private def normalizeUrlValue(v: String, baseUrl: Option[String]): String =
    UriUtil.encodeNonAscii(normalizeUrlForm(v, baseUrl))
  private def normalizeUrlForm(v: String, baseUrl: Option[String]): String = {
    if (v.matches("^[\\w.+-]+://.*")) v
    else if (v.startsWith("//")) s"https:$v"
    else if (v.startsWith("/")) baseUrl.map(_ + v).getOrElse(v)
    else s"https://$v"
  }

  private def toJsonFieldValue(key: String, values: Seq[String], baseUrl: Option[String]): JsValue = {
    val normalizedValues =
      if (urlKeys.contains(key) || imageKeys.contains(key)) values.map(v => if (isAttachmentMacroValue(v)) v else normalizeUrlValue(v, baseUrl))
      else values

    val normalizedDistinct = normalizedValues.distinct
    val convertedValues: Seq[JsValue] = key match {
      case "address" =>
        normalizedDistinct.map(v => Json.obj("@type" -> "PostalAddress", "streetAddress" -> v))
      case "location" | "foundingLocation" =>
        normalizedDistinct.map(v => Json.obj("@type" -> "Place", "name" -> v))
      case "geo" =>
        normalizedDistinct.map { v =>
          v.split(",").map(_.trim).toSeq match {
            case Seq(lat, lng) if lat.matches("""^-?\d+(\.\d+)?$""") && lng.matches("""^-?\d+(\.\d+)?$""") =>
              Json.obj("@type" -> "GeoCoordinates", "latitude" -> lat, "longitude" -> lng)
            case _ =>
              JsString(v)
          }
        }
      case _ =>
        normalizedDistinct.map(JsString)
    }

    if (convertedValues.size == 1) convertedValues.head else JsArray(convertedValues)
  }

  def toJsonLdObject(
    parseResult: ParseResult,
    baseUrl: Option[String] = None,
    pageUrl: Option[String] = None,
    pageName: Option[String] = None,
  ): Option[JsObject] = {
    if (!parseResult.hasClass) {
      None
    } else {
      // themeColor is the wiki's display hint, not a statement schema.org has a word for.
      val fields = parseResult.seqSeqField
        .collect { case key +: values if values.nonEmpty && key != logics.PageColor.Key => key -> values }
        .groupMap(_._1)(_._2)
        .map { case (key, groupedValues) => key -> groupedValues.flatten.filterNot(isUnknownDate(key, _)) }
        .filter(_._2.nonEmpty)
      val properties: Seq[(String, JsValue)] = fields.toSeq.map { case (key, values) => key -> toJsonFieldValue(key, values, baseUrl) }
      val defaultProperties = Seq(
        pageUrl.filter(_ => !fields.contains("url")).map("url" -> JsString(_)),
        pageUrl.map("mainEntityOfPage" -> JsString(_)),
        pageUrl.map("@id" -> JsString(_)),
        pageName.filter(_ => !fields.contains("name")).map("name" -> JsString(_)),
        // No inLanguage default. This object describes the thing the block is about, so its
        // inLanguage is that thing's language: a Japanese drama described in Korean is still ja.
        // The page's own language is <html lang> and the page-level JSON-LD in view.scala.html.
      ).flatten

      // JSON-LD takes @type as a string or as an array. Keep the string for the ordinary single
      // class so the output of every existing page is untouched.
      val jsonType: JsValue = parseResult.schemaClasses match {
        case Seq(only) => JsString(only)
        case several   => JsArray(several.map(JsString.apply))
      }

      Some((Json.obj(
        "@context" -> "https://schema.org",
        "@type" -> jsonType
      ) ++ JsObject(defaultProperties ++ properties)))
    }
  }

  private def renderPropertyTitle(key: String, pairKey: Option[String]): scala.xml.NodeSeq = {
    (logics.CalculatedSchemaOrg.mapProperty.get(key), pairKey.flatMap(logics.CalculatedSchemaOrg.mapProperty.get)) match {
      case (None, None) if key == logics.PageColor.Key =>
        <span class="wikiProperty" title="This page's colour, for the wiki only: not a schema.org property, and left out of the JSON-LD.">{EnglishCaseConverter.camelCase2TitleCase(key)}</span>
      case (Some(keySchema), Some(pairSchema)) =>
        <span>{keySchema.toXmlSpan()} / {pairSchema.toXmlSpan()}</span>
      case (Some(keySchema), None) =>
        keySchema.toXmlSpan()
      case (None, Some(_)) =>
        <span class="unknown" title="Unknown property">{EnglishCaseConverter.camelCase2TitleCase(key)} / {EnglishCaseConverter.camelCase2TitleCase(pairKey.get)}</span>
      case (None, None) =>
        <span class="unknown" title="Unknown property">{EnglishCaseConverter.camelCase2TitleCase(key)}</span>
    }
  }

  private def toAddressCandidates(v: String): Seq[String] =
    if (Hangul.containsKo(v)) expandAddress(v).map(_.mkString(" ")) else Seq(v)

  private def mapAndWrapLink(v: String, pageNameSet: Set[String])(implicit contextWikiPage: ContextWikiPage): scala.xml.NodeSeq =
    mapAndWrapLink(AhaMarkLink(v), pageNameSet)

  private def mapAndWrapLink(link: AhaMarkLink, pageNameSet: Set[String]): scala.xml.NodeSeq = {
    RenderLimit.spend(CostOfLink)
    XML.loadString(link.toHtmlString(pageNameSet))
  }

  private def spaced(nodes: Seq[scala.xml.NodeSeq]): scala.xml.NodeSeq =
    nodes.zipWithIndex.flatMap { case (node, 0) => node; case (node, _) => scala.xml.Text(" ") ++ node }

  private def renderAttachmentMacro(v: String)(implicit wikiContext: ContextWikiPage): scala.xml.NodeSeq =
    attachmentMacroArgument(v)
      .map(argument => scala.xml.Unparsed(MacroAttachment.toHtmlString(argument)))
      .getOrElse(scala.xml.NodeSeq.Empty)

  /**
   * A place's hours, read (OpeningHours): a line for each set of days -- `화–일 12:00–15:30,
   * 17:00–20:30` -- where each hours is the value it came from for RDFa. Until 2026-12-23 each
   * value was a link, and `T17:00/T24:00`, `일요일 휴무` and every open day were pages nobody wrote.
   * A value that does not read is shown as written, and not as a link either.
   */
  private def renderOpeningHours(values: Seq[String], property: String): scala.xml.NodeSeq =
    logics.wikis.OpeningHours.lines(values).flatMap {
      case Left(v) =>
        <dd class="schemaFieldValue" property={property}>{v}</dd>
      case Right(line) if line.values.forall(_._2.isEmpty) =>
        // Days alone, open all day on them: the days are the value.
        <dd class="schemaFieldValue">{line.values.zipWithIndex.map { case ((v, _), i) =>
          <span class={logics.wikis.OpeningHours.PartClass} property={property} content={v}>{if (i == 0) line.days else ""}</span>
        }}</dd>
      case Right(line) =>
        // Each part kept whole, a line breaking only between them (OpeningHours.PartClass).
        def part(text: String): scala.xml.Elem = <span class={logics.wikis.OpeningHours.PartClass}>{text}</span>
        val hours = logics.wikis.OpeningHours.drawn(line).map { case (v, labels) => <span property={property} content={v}>{spaced(labels.map(part))}</span>: scala.xml.NodeSeq }
        <dd class="schemaFieldValue">{spaced(part(line.days) +: hours)}</dd>
    }

  override def toHtmlString(content: String)(implicit wikiContext: ContextWikiPage): String = {
    import models.tables.Site
    implicit val site: Site = wikiContext.site
    val pageContent: PageContent = createPageContent(content)
    val parseResult: ParseResult = parse(pageContent)

    val pageNameSet: Set[String] = wikiContext.setPageNameByPermission
    val baseUrl: Option[String] = Option(wikiContext.requestWrapper.host).filter(_.isNotNullOrEmpty).map(host => s"https://$host")
    val pageUrl: Option[String] = baseUrl.map(base => s"$base/w/${logics.wikis.PageNameUrl.encode(wikiContext.name)}")

    val propertiesUsed: Set[String] = parseResult.seqSeqField.flatMap(_.headOption).toSet
    // Asked only of a Rating block: every other block of every page would ask for nothing.
    lazy val canRate: Boolean = wikiContext.withConnection { implicit connection => logics.wikis.PageRating.canRate(wikiContext.name) }
    // Asked only by a block with a picture, for the same reason.
    lazy val pictureSizes: Map[String, logics.PictureFile.Size] = wikiContext.withConnection { implicit connection =>
      models.tables.PictureSize.select(pictureUrls(imagesAmong(parseResult.seqSeqField)))
    }

    val dl =
      <dl vocab="https://schema.org/" typeof={parseResult.typeofValue}>
        <h5 class="schemaClassTitle">
          {if (!parseResult.hasClass) {
            <div class="error">Schema class is required.</div>
          } else {
            // One link per class, so both are reachable from the page that declares them.
            spaced(parseResult.schemaClasses.map(schemaClass => mapAndWrapLink(logics.CalculatedSchemaOrg.getSchemaClass(schemaClass).toAhaMarkLink, pageNameSet)))
          }}
        </h5>
        <div class="schemaFields">
          {
            mergeFieldsForDisplay(parseResult.seqSeqField).map { field =>
              val key = field.key
              val tail = field.values
              val isActorCharacterField = key == "actor" && field.pairKey.contains("character")
              // RDFa takes several properties separated by spaces: each value is both.
              val property = if (field.same) (key +: field.pairKey.toSeq).mkString(" ") else key
              <div class={s"schemaFieldRow${if(isActorCharacterField) " actorCharacterPairRow" else ""}"}>
                <dt class="schemaFieldKey">
                  {renderPropertyTitle(key, field.pairKey)}
                </dt>
                {
                  field.pairKey.filterNot(_ => field.same) match {
                    case Some(pairKey) =>
                      tail.zip(field.pairValues).map {
                        case (v1, v2) =>
                          <dd class="schemaFieldValue schemaFieldValuePair">
                            <span property={key}>{mapAndWrapLink(v1, pageNameSet)}</span>
                            <span class="pairSeparator"> / </span>
                            <span property={pairKey}>{mapAndWrapLink(v2, pageNameSet)}</span>
                          </dd>
                      }
                    case None if key == logics.wikis.OpeningHours.Key =>
                      renderOpeningHours(tail, property)
                    case None =>
                      tail.map {
                        case v if key == logics.PageColor.Key =>
                          logics.PageColor.parse(v) match {
                            case Some(color) =>
                              <dd class="schemaFieldValue schemaFieldColor"><span class="colorSwatch" style={s"background-color: $color"}></span>{color}</dd>
                            case None =>
                              <dd class="schemaFieldValue"><span class="error">{s"$v — #rgb or #rrggbb"}</span></dd>
                          }
                        case v if isAttachmentMacroValue(v) =>
                          val className = if (imageKeys.contains(key)) "schemaFieldValue schemaFieldImage schemaFieldAttachment" else "schemaFieldValue schemaFieldAttachment"
                          <dd class={className} property={property}>{renderAttachmentMacro(v)}</dd>
                        case v if imageKeys.contains(key) =>
                          // With its size, when that is known, the browser keeps the picture's place until it
                          // comes. Until 2026-12-27 none had one, and what is under a film's poster went down
                          // some 360px when it did.
                          val src = normalizeUrlValue(v, baseUrl)
                          val size = pictureSizes.get(src)
                          <dd class="schemaFieldValue schemaFieldImage" property={property}><img src={src} width={size.map(s => scala.xml.Text(s.width.toString))} height={size.map(s => scala.xml.Text(s.height.toString))} alt={s"${wikiContext.name} $key"}></img></dd>
                        case v if urlKeys.contains(key) =>
                          <dd class="schemaFieldValue" property={property}>{mapAndWrapLink(normalizeUrlValue(v, baseUrl), pageNameSet)}</dd>
                        // A page's own rating: a number, and for a reader who may edit the page something to press.
                        // Until 2026-12-18 it went to the last case and was a link to a page called 9.0.
                        case v if key == logics.wikis.PageRating.RatingValue && logics.wikis.PageRating.isRating(parseResult) =>
                          <dd class="schemaFieldValue" property={property}>{
                            if (canRate) scala.xml.Unparsed(logics.wikis.PageRating.control(wikiContext.name, Some(v))) else scala.xml.Text(v)
                          }</dd>
                        // A review's words are read, not followed: as a link each went to a list of the
                        // one page that holds those words. Since 2026-12-22 (PageRating.reviewKeys).
                        case v if logics.wikis.PageRating.reviewKeys.contains(key) =>
                          <dd class="schemaFieldValue schemaFieldText" property={property}>{v}</dd>
                        case v if isUnknownDate(key, v) =>
                          <dd class="schemaFieldValue schemaFieldUnknown">{UnknownDate}</dd>
                        case v if isDateKey(key) =>
                          <dd class="schemaFieldValue" property={property}>
                            {mapAndWrapLink(v, pageNameSet)}
                            <span class="datePeriod">({MacroPeriod.toHtmlString(v)})</span>
                          </dd>
                        // A country's code is a link to the country, not a map: Google Maps reads `KR` as
                        // whatever is named so nearby, and until 2026-12-20 drew a building in Busan.
                        case v if isLocationKey(key) && AhaMarkLink.isIso3166Code(v.trim) =>
                          <dd class="schemaFieldValue" property={property}>{mapAndWrapLink(v, pageNameSet)}</dd>
                        case v if isLocationKey(key) =>
                          val mapJavaScriptApiKey = wikiContext.applicationConf.AhaWiki.google.credentials.api.MapsJavaScriptAPI.key()
                          <div class="address">
                            <dd property={property}>
                              {
                                if(Hangul.containsKo(v)) {
                                  expandAddress(v).flatMap(seq => Seq(
                                    mapAndWrapLink(AhaMarkLink(seq.mkString(" "), seq.last), pageNameSet),
                                    " ",
                                  ))
                                } else {
                                  mapAndWrapLink(v, pageNameSet)
                                }
                              }
                              <div class="aspectRatioWrapper">
                                <div class="ratio_1_1" ></div>
                                <div class="aspectRatioContent">
                                  <iframe
                                  width="100%" height="100%" frameborder="0"
                                  allowfullscreen="allowfullscreen"
                                  src={s"https://www.google.com/maps/embed/v1/place?q=${UriUtil.encodeURIComponent(v)}&key=${mapJavaScriptApiKey}"}></iframe>
                                </div>
                              </div>
                              {
                                if (Hangul.containsKo(v)) {
                                  <div class="mapServiceLinks">
                                    <a rel="noopener" target="_blank" href={s"https://www.google.com/maps/search/${UriUtil.encodeURIComponent(v)}?hl=en&source=opensearch"}><img class="iconMap" src="/public/img/GoogleMap.ico" alt="Google Map"/>Google&nbsp;Map</a>
                                    <a rel="noopener" target="_blank" href={s"https://map.naver.com/p/search/${UriUtil.encodeURIComponent(v)}"}><img class="iconMap" src="/public/img/NaverMap.ico" alt="Naver Map"/>Naver&nbsp;Map</a>
                                    <a rel="noopener" target="_blank" href={s"http://map.daum.net/?q=${UriUtil.encodeURIComponent(v)}"}><img class="iconMap" src="/public/img/KakaoMap.ico" alt="KakaoMap"/>Kakao&nbsp;Map</a>
                                  </div>
                                }
                              }
                            </dd>
                          </div>
                        case v =>
                          <dd class="schemaFieldValue" property={property}>{mapAndWrapLink(v, pageNameSet)}</dd>
                      }
                  }
                }
              </div>
            }
          }
        </div>
      </dl>
    // An Article block is the page's own Article, which view.scala.html writes with the block's
    // properties folded in (PageArticle). Written here as well, it was a second article.
    // A Rating block is the site's review of the page's thing, written as a Review (PageRating).
    val json: Option[JsObject] =
      if (logics.wikis.PageRating.isRating(parseResult))
        logics.wikis.PageRating.toReviewJsonLd(parseResult, pageUrl, Option(wikiContext.requestWrapper.host).filter(_.isNotNullOrEmpty))
      else
        toJsonLdObject(
          parseResult = parseResult,
          baseUrl = baseUrl,
          pageUrl = pageUrl,
          pageName = Some(wikiContext.name),
        )
    val jsonLdScript = json.filterNot(_ => logics.wikis.PageArticle.describesThePage(parseResult)).map(json =>
      <script type="application/ld+json">{scala.xml.Unparsed(logics.HtmlJson.stringify(json))}</script>
    )
    // Read from the block being drawn, not from this page's stored rows, so a preview shows the
    // colour a save would give; the parents' own colours are what is stored. Asked only when the
    // block has no colour of its own and names a parent.
    val parents = logics.PageColor.parentsFromFields(parseResult.seqSeqField)
    lazy val parentColour = wikiContext.withConnection { implicit connection =>
      models.tables.CalculatedSchemaOrg.selectOwnPageColorMap(parents)
    }
    val pageColor: Option[String] = logics.PageColor.resolve(
      logics.PageColor.fromFields(parseResult.seqSeqField), parents, name => parentColour.get(name), parseResult.schemaClasses
    )
    val preview: scala.xml.NodeSeq = wikiContext.renderingMode match {
      case RenderingMode.Normal =>
        scala.xml.NodeSeq.Empty
      case RenderingMode.Preview =>
        RenderLimit.spend(CostOfClass.toLong * parseResult.schemaClasses.size)
        // Recommendations come from every declared class, deduplicated: a page typed as both a
        // program and its source should be offered the properties of both.
        val recommendedProperties = if (parseResult.hasClass) {
          val used = wikiContext.withConnection { implicit connection =>
            models.tables.CalculatedSchemaOrg.selectPropCounts(parseResult.schemaClasses)
          }
          logics.SchemaPropertySuggestions.mostWritten(used)
            .filterNot { case (prop, _) => propertiesUsed.contains(prop) }
            .map { case (prop, cnt) => s"$prop($cnt)" }
            .mkString(", ")
        } else {
          ""
        }
        <div class="preview info">
          <h6>Recommended Properties</h6>
          {recommendedProperties}
          <h6>Hierarchical Search</h6>
          {parseResult.schemaClasses.map(schemaClass =>
            <div>
              {logics.CalculatedSchemaOrg.getHtmlTree(schemaClass)}
              {
                if(logics.CalculatedSchemaOrg.mapClass.isDefinedAt(schemaClass)) {
                  <div>{logics.CalculatedSchemaOrg.getHtmlProperties(schemaClass, propertiesUsed)}</div>
                } else {

                }
              }
            </div>
          )}
        </div>
    }
    // The colour as written goes in the style, which is what shows without scripts; with them,
    // AhaWiki.Color.js reads data-page-color and sets the style to a shade that stands on the
    // theme's background (InterpreterSchema «페이지 색»). The attribute is also what the
    // stylesheet draws the stripe by.
    <div class="schema InterpreterSchema" style={pageColor.map(c => scala.xml.Text(s"--page-color: $c"))} data-page-color={pageColor.map(scala.xml.Text(_))}>{dl}{jsonLdScript.getOrElse(scala.xml.NodeSeq.Empty)}{preview}</div>.toString()
  }

  /** An address's steps, the widest first, each as its words: `서울특별시`, `서울특별시 마포구`, … */
  def expandAddress(v: String): Seq[Seq[String]] = {
    val words = v.split("\\s+").toSeq.filter(_.isNotNullOrEmpty)
    // Each step holds the ones before it, so together they are as long as the square of the address.
    RenderLimit.spend(words.scanLeft(0L)(_ + _.length + 1).sum)
    words.indices.map(i => words.take(i + 1))
  }

  override def toSeqLink(content: String)(implicit wikiContext: ContextWikiPage): Seq[CalculatedLink] = Seq()

  override def toSeqSchemaOrg(content: String)(implicit wikiContext: ContextWikiPage): Seq[CalculatedSchemaOrg] = {
    val pageContent: PageContent = createPageContent(content)
    val parseResult: ParseResult = parse(pageContent)

    val seqKeyValue: Seq[(String, String)] = parseResult.seqSeqField
      .collect { case key +: values if values.nonEmpty => key +: values }
      .filterNot {
        case _ +: value +: _ => value.startsWith("http://") || value.startsWith("https://")
        case _ => false
      }
      .flatMap {
        case key +: tail if isLocationKey(key) =>
          tail.flatMap(toAddressCandidates).map(v => key -> v)
        case key +: tail =>
          tail.flatMap(DateTimeUtil.expand_ymd_to_ymd_ym).map(v => key -> v)
      }

    // A row per class, so a page declaring both is listed under both on schema:Schema rather than
    // only under whichever was written first. cls is part of the key, so the copies do not collide.
    // A block with no class keeps producing its one empty-class row, as before.
    val seqSchemaClass: Seq[String] = if (parseResult.hasClass) parseResult.schemaClasses else Seq("")
    RenderLimit.spend(seqSchemaClass.size.toLong * (1 + seqKeyValue.size) * CostOfCell)
    seqSchemaClass.flatMap(schemaClass =>
      CalculatedSchemaOrg(wikiContext.name, schemaClass, "", s"schema:$schemaClass") +:
        seqKeyValue.map { case (key, value) => CalculatedSchemaOrg(wikiContext.name, schemaClass, key, value) }
    )
  }
}
