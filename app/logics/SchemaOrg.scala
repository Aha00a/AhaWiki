package logics

import com.aha00a.commons.Implicits._
import com.aha00a.commons.utils.EnglishCaseConverter
import com.aha00a.commons.utils.Using
import logics.wikis.WikiSnippet
import logics.wikis.interpreters.ahaMark.AhaMarkLink
import models.ContextWikiPage
import play.api.libs.json.JsLookupResult
import play.api.libs.json.JsObject
import play.api.libs.json.JsValue
import play.api.libs.json.Json

import scala.Ordering.Implicits._
import scala.collection.mutable
import scala.io.Codec
import scala.xml.Elem
import scala.xml.NodeSeq

object CalculatedSchemaOrg {
  case class SchemaType(
                         id:String,
                         schemaType:String,
                         subClassOf: Seq[String],
                         domainIncludes: Seq[String],
                         comment: String,
                         supersededBy: Seq[String],
                         inverseOf: Seq[String] = Seq()
                       ) {
    /** A link to the term's page, with its description as the title. Its words are `text`, or else the term's own name. */
    def toXmlSpan(toTitleCase: Boolean = true, classes: Seq[String] = Seq(), text: Option[String] = None): Elem = {
      val (title, seqClass) = if (supersededBy.nonEmpty) (
        "Superseded by " + supersededBy.mkString(",") + "\n" + comment,
        classes :+ "supersededBy"
      ) else (
        comment,
        classes
      )

      <a href={"/w/" + logics.wikis.PageNameUrl.encode("schema:" + id)} title={title} class={seqClass.mkString(" ")}>{text.getOrElse(if(toTitleCase) EnglishCaseConverter.camelCase2TitleCase(id) else id)}</a>
    }
    def toAhaMarkLink(implicit wikiContext:ContextWikiPage): AhaMarkLink = {
      val title = if (id.matches("^[A-Za-z0-9]+$")) EnglishCaseConverter.pascalCase2TitleCase(id) else id
      AhaMarkLink(s"schema:$id", title)
    }
  }

  def withNameSpace(s: String): String = s"schema:$s"

  // 클래스패스에서 읽는다. 파일시스템 경로로 읽으면 sbt stage/dist 배포본에서 동작하지 않는다
  // (작업 디렉터리가 소스 체크아웃일 때만 우연히 동작한다).
  // public/** 는 sbt-web 이 assets JAR 안 public/ 으로 그대로 패키징하므로 경로가 동일하다.
  private def readResourceString(path: String): String = {
    val is = getClass.getClassLoader.getResourceAsStream(path)
    require(is != null, s"resource not found on classpath: $path")
    Using(scala.io.Source.fromInputStream(is)(Codec.UTF8))(_.mkString)
  }

  // The one version the application reads. public/schema.org/ also holds 5.0 and 14.0, which are
  // history. These files are not what schema.org publishes — see docs/ahawiki.net/'Dev
  // SchemaOrgVocabulary' for what produces them and how to raise this.
  private val version = "30.1"

  /**
   * Classes this wiki needs that schema.org does not define, in the same shape as the vocabulary.
   *
   * Without this a class the vocabulary does not know still renders — `getSchemaClass` falls back
   * to an empty SchemaType — but it has no parent, no description and no inherited properties, and
   * `renderExistingPages` drops its pages into a flat "Custom" heap at the bottom. Naming a parent
   * is what puts them back in the tree.
   */
  lazy val jsonCustom: JsValue = Json.parse(readResourceString("public/schema.org/custom.jsonld"))

  /**
   * The class tree, with each custom class grafted under the parent it declares.
   *
   * The tree is a separate file from the vocabulary and knows nothing about custom classes, so
   * merging only into `seqAll` would give `Standard` a parent everywhere except the one place that
   * lists pages by class.
   */
  lazy val jsonTree: JsValue = {
    val base = Json.parse(readResourceString(s"public/schema.org/$version/tree.pruned.jsonld"))
    seqCustom.filter(_.schemaType == "Class").foldLeft(base) { (tree, custom) =>
      custom.subClassOf.headOption.fold(tree)(parent => graftChild(tree, parent, custom.id))
    }
  }

  private def childrenOf(node: JsValue): Seq[JsValue] = (node \ "children").asOpt[Seq[JsValue]].getOrElse(Seq())

  /** `tree` with `{"id": child}` appended to the children of the node named `parent`. */
  private def graftChild(tree: JsValue, parent: String, child: String): JsValue = tree match {
    case node: JsObject =>
      val children = childrenOf(node)
      if ((node \ "id").asOpt[String].contains(parent))
        node ++ Json.obj("children" -> (children :+ Json.obj("id" -> child)))
      else if (children.isEmpty) node
      else node ++ Json.obj("children" -> children.map(graftChild(_, parent, child)))
    case other => other
  }

  /** The classes with `q` in their names, whichever case it is in: each under its parents, and over all its children. */
  def getHtmlTree(q: String): NodeSeq = htmlTreeOf(q.toLowerCase, jsonTree)

  // `q` is in lower case already. Until 2026-12-26 it was put into it again for each class of the
  // tree, some 900 times, and a block may name a class as long as the page.
  private def htmlTreeOf(q: String, node: JsValue): NodeSeq = {
    val id = (node \ "id").as[String]
    val idWithNameSpace = withNameSpace(id)
    val children = (node \ "children").asOpt[Seq[JsValue]]
    if(id.toLowerCase.contains(q)) {
      <ul>
        <li><a href={s"/w/${logics.wikis.PageNameUrl.encode(idWithNameSpace)}"}>{id}</a></li>
        {children.map(seq => seq.map(n => htmlTreeOf("", n))).getOrElse(NodeSeq.Empty)}
      </ul>
    } else {
      val c: Seq[xml.Node] = children.map(seq => seq.map(n => htmlTreeOf(q, n))).getOrElse(NodeSeq.Empty).flatten
      if(c.isEmpty) {
        c
      } else {
        <ul>
          <li><a href={s"/w/${logics.wikis.PageNameUrl.encode(idWithNameSpace)}"}>{id}</a></li>
          {c}
        </ul>
      }
    }
  }

  def renderExistingPages(map: Map[String, Seq[String]]): String = {

    val defined = renderSchemaClassTreeWithExistingPages(map, jsonTree)
    val mapCustom = map.filter(e => !mapClass.isDefinedAt(e._1))
    if(mapCustom.isEmpty) {
      defined
    } else {
      s"""
         |$defined
         |
         |= Custom
         |${mapCustom.toSeq.sortBy(_._1).map(k =>
      s"""${WikiSnippet.classHeading("==", s"schema:${k._1}", k._1, k._2.distinct.size)}
         |${renderPageListColumns(k._2)}
         |""".stripMargin).mkString(System.lineSeparator)}
         |""".stripMargin
    }

  }

  /**
   * The classes that have pages, as the tree has them: each a heading that says how many pages are
   * of it or of a class under it, and the names of its own.
   *
   * The pages are counted by the vocabulary (classAndBelow) and not by the tree's nodes. The tree
   * has the classes under a class of several parents in one of that class's places alone:
   * LocalBusiness has thirty under Organization, and none under Place. Counted by the nodes, until
   * 2026-12-26, Place had 15 pages on aha00a.com and Series 1, where there are 49 and 173. In a
   * place without them such a class is its heading alone. What it has is listed in the other, and
   * on the page the heading leads to.
   */
  def renderSchemaClassTreeWithExistingPages(map: Map[String, Seq[String]], node:JsValue = jsonTree, depth: Int = 1): String = {
    val id = (node \ "id").as[String]
    val pages = classAndBelow(id).flatMap(map.getOrElse(_, Seq())).distinct
    if(pages.isEmpty) {
      ""
    } else {
      val children = childrenOf(node)
      val listedElsewhere = children.isEmpty && parentsInTree(id)
      s"""${WikiSnippet.classHeading("=" * depth, s"schema:$id", id, pages.size)}
         |${if (listedElsewhere) "" else renderPageListColumns(map.getOrElse(id, Seq()))}
         |${children.map(renderSchemaClassTreeWithExistingPages(map, _, depth + 1)).filter(_.nonEmpty).mkString(System.lineSeparator)}
         |""".stripMargin
    }
  }

  /** The classes that have others under them somewhere in the tree. */
  private lazy val parentsInTree: Set[String] = {
    def of(node: JsValue): Seq[String] = {
      val children = childrenOf(node)
      if (children.isEmpty) Seq() else (node \ "id").as[String] +: children.flatMap(of)
    }
    of(jsonTree).toSet
  }

  private def renderPageListColumns(seq: Seq[String]): String = if (seq.isEmpty) "" else WikiSnippet.pageColumns(seq)



  lazy val jsonAllLayers: JsValue = Json.parse(readResourceString(s"public/schema.org/$version/schemaorg-current-https.jsonld"))

  /**
   * Terms this vocabulary carries that are not schema.org's, and must not reach the class browser
   * or the property suggestions. Neither filter has anything to drop before 29.4: the releases
   * from 26.0 to 29.3 carry no such term.
   *
   *  - A namespaced id. The release bundles other vocabularies: `bibo:`, `cmns-*:`, `fibo-*:`,
   *    `gs1:`, `unece:`, `eli:` and more. 30.1 brings 231 of them, every one typed Class or
   *    Property, so without this they land in mapClass and mapProperty as if they were ours.
   *
   *  - No comment. SchemaOrgTransform strips the `rdf:` and `rdfs:` prefixes along with
   *    schema.org's own, which it has to — `rdfs:Class` is how a class says it is one. The side
   *    effect is that `rdf:type` and `rdfs:label` arrive as bare `type` and `label`, looking like
   *    schema.org properties and colliding with the keys of the same name. Every real term carries
   *    rdfs:comment and these two carry nothing, which is the difference worth reading.
   */
  private def isSchemaOrgTerm(id: String, comment: Option[String]): Boolean =
    !id.contains(":") && comment.nonEmpty

  private def parseGraph(json: JsValue): Seq[SchemaType] = {
    val values: Seq[JsValue] = (json \ "graph").as[Seq[JsValue]]
    values.flatMap(v =>{
      val id = (v \ "id").as[String]
      // Both spellings occur: a plain string, or {language, value} once the term is localised.
      val comment: Option[String] = (v \ "comment" \ "value").asOpt[String].orElse((v \ "comment").asOpt[String])
      Option.when(isSchemaOrgTerm(id, comment)) {
        val typeStr: String = getSeqString(v \ "type").find(v => v == "Class" || v == "Property").getOrElse("")
        val supersededBy: Seq[String] = getSeqString(v \ "supersededBy")
        SchemaType(id, typeStr, keptOnly(v \ "subClassOf"), keptOnly(v \ "domainIncludes"), comment.get, supersededBy, keptOnly(v \ "inverseOf"))
      }
    })
  }

  private lazy val seqSchemaOrg: Seq[SchemaType] = parseGraph(jsonAllLayers)

  /**
   * Our own terms, minus any that schema.org has since defined.
   *
   * The moment schema.org defines a name we had been filling in, the real one wins and ours stops
   * being used — otherwise a stand-in would quietly outlive its reason. A test names the collision
   * rather than leaving it to be noticed: that is when to delete our entry and, if it was ever
   * proposed, close the proposal.
   *
   * The maps and the tree both read this one list, so a dropped term cannot linger in one of them.
   */
  lazy val seqCustom: Seq[SchemaType] = {
    val taken = seqSchemaOrg.map(_.id).toSet
    parseGraph(jsonCustom).filterNot(custom => taken.contains(custom.id))
  }

  lazy val seqAll:Seq[SchemaType] = seqSchemaOrg ++ seqCustom

  /**
   * Whether this term is one of ours rather than schema.org's.
   *
   * Anything that links to `https://schema.org/<id>` has to ask first: for our own terms that URL
   * is a 404, and the four class pages carried one from the day they started existing.
   */
  def isCustom(id: String): Boolean = seqCustom.exists(_.id == id)

  /**
   * References to terms the filter above dropped, removed.
   *
   * Ten schema.org classes name a bundled foreign class as a parent — `Brand` is a
   * `cmns-cls:Classifier`, `Country` a `cmns-ge:GeopoliticalEntity`. Dropping the term and
   * keeping the reference leaves `getParents` handing out a name that is in no map, which
   * `getPathHierarchy` then walks into. Every one of the ten also has a schema.org parent, so
   * removing the foreign half orphans nothing.
   *
   * domainIncludes has no such reference today. The same rule covers it so that a later release
   * cannot introduce one quietly.
   */
  private def keptOnly(lookup: JsLookupResult): Seq[String] = getSeqString(lookup).filterNot(_.contains(":"))
  lazy val seqClass: Seq[SchemaType] = seqAll.filter(_.schemaType == "Class")
  lazy val seqProperty: Seq[SchemaType] = seqAll.filter(_.schemaType == "Property")
  lazy val mapAll: Map[String, SchemaType] = seqAll.map(n => (n.id, n)).toMap
  lazy val mapClass: Map[String, SchemaType] = seqClass.map(n => (n.id, n)).toMap
  lazy val mapProperty: Map[String, SchemaType] = seqProperty.map(n => (n.id, n)).toMap

  /**
   * A property's name from the other end, where schema.org gives one: `hasPart` for `isPartOf`,
   * `subjectOf` for `about`, `member` for `memberOf`.
   *
   * The vocabulary writes `inverseOf` on both properties of a pair, but this reads either side, so
   * a pair a later release declares on one side only still works both ways. Only properties the
   * vocabulary keeps are paired: a bundled foreign term is in no map to link to.
   *
   * See Also uses it to list a page that points here by the name the property has from here
   * (Wiki.getMarkupSchema).
   */
  lazy val mapInverseOf: Map[String, String] =
    seqProperty.flatMap(p => p.inverseOf.filter(mapProperty.isDefinedAt).flatMap(i => Seq(p.id -> i, i -> p.id))).toMap

  def inverseOf(property: String): Option[String] = mapInverseOf.get(property)

  def getHtmlProperties(schema:String, propertiesUsed: Set[String]): Elem = {
    val seqClass = getClassHierarchy(schema)
    <div>
      {
        seqClass.map(c => {
          <div class="properties">
            <h6>Properties of {c}</h6>
            <div>
              {
                val groupByFirstLetter: Map[Char, Seq[SchemaType]] = seqProperty.filter(p => p.domainIncludes.contains(c)).sortBy(_.id).groupBy(p => p.id(0))
                groupByFirstLetter.keys.toSeq.sorted.map { firstLetter =>
                  <ol class="groupedProperties">
                    {
                      groupByFirstLetter(firstLetter)
                        .map(p => <li>{p.toXmlSpan(toTitleCase = false, if(propertiesUsed.contains(p.id)){Seq("match")}else{Seq("")})}</li>)
                    }
                  </ol>
                }
              }
            </div>
          </div>
        })
      }
    </div>
  }

  def getSchemaClass(schema:String): SchemaType = mapClass.getOrElse(schema, SchemaType(schema, "Class", Seq(), Seq(), "", Seq()))
  def getClassHierarchy(schema: String): Seq[String] = {
    mapClass.get(schema).map(v => v.id +: v.subClassOf.flatMap(p => getClassHierarchy(p))).getOrElse(Seq())
  }

  def getParents(schema:String): Seq[String] = {
    mapClass.get(schema) match {
      case Some(n) => n.subClassOf
      case None => Seq()
    }
  }

  /** The classes right under each class, those of custom.jsonld among them. */
  private lazy val mapChildren: Map[String, Seq[String]] =
    seqClass.flatMap(c => c.subClassOf.map(_ -> c.id)).groupMap(_._1)(_._2)

  /**
   * Classes and every class under them, each once: what a class stands for wherever pages are
   * looked for by it -- its own page, the lists of its properties and their values, the counts of
   * schema:Schema and of a link's preview, a `#!Query` and the API's.
   *
   * A page says the narrowest thing it knows of itself: a restaurant is a Restaurant, and not a
   * LocalBusiness or a Place as well. Until 2026-12-26 a class stood for its name alone, so on
   * aha00a.com the pages of 22 classes that have others under them were empty, Place's among them,
   * where schema:Schema said how many pages they had and linked to them. `#!Query Place` found
   * nothing either.
   *
   * By the vocabulary's `subClassOf` and not by jsonTree, which has the classes under a class of
   * several parents in one place alone (renderSchemaClassTreeWithExistingPages). A name that is no
   * class is by itself.
   *
   * A class's colour and icon are not looked for up or down the classes: PageColor.ClassColours.
   */
  def classAndBelow(classes: String*): Seq[String] = {
    val found = mutable.LinkedHashSet[String]()
    def add(cls: String): Unit = if (found.add(cls)) mapChildren.getOrElse(cls, Seq()).foreach(add)
    classes.foreach(add)
    found.toSeq
  }

  def traverse(path: Seq[String], callback: Seq[String] => Unit): Unit = {
    val strings = getParents(path.head)
    if (strings.isEmpty) {
      callback(path)
    } else {
      strings.foreach(p => traverse(p +: path, callback))
    }
  }

  def getPathHierarchy(schema:String): Seq[Seq[String]] = {
    val buffer: mutable.Buffer[Seq[String]] = mutable.Buffer[Seq[String]]()
    traverse(Seq(schema), s => buffer += s)
    buffer.sorted.toSeq
  }

  def getSeqString(jsLookupResult: JsLookupResult): Seq[String] = {
    None
      .orElse(jsLookupResult.asOpt[String].map(v => Seq(v)))
      .orElse(jsLookupResult.asOpt[Seq[String]])
      .getOrElse(Seq[String]())
  }

}
