package org.podval.tools.publish.page

import org.podval.store.selector
import org.podval.tools.publish.markup.{Geo, GeoResult, PageErrorKind}
import org.podval.tools.publish.path.Path
import org.podval.tools.publish.site.{CollectionAliases, Site, SiteOptions}
import org.podval.tools.publish.util.Files
import org.scalatest.funsuite.AnyFunSuite
import org.slf4j.event.Level
import java.io.File
import java.nio.file.{Files as NioFiles, Path as NioPath}

final class PlaceMapSpec extends AnyFunSuite:
  test("Geo.parse reads latitude then longitude") {
    assertPoint("54.68722 25.28000", 54.68722, 25.28)
    assertPoint("  -10.5   20 ", -10.5, 20.0)
    assertPoint("90 180", 90.0, 180.0)
    assertPoint("-90 -180", -90.0, -180.0)
    assert(Geo.parse("91 10") == GeoResult.Bad("91 10"))
    assert(Geo.parse("10 181") == GeoResult.Bad("10 181"))
    assert(Geo.parse("1 2 3") == GeoResult.Bad("1 2 3"))
    assert(Geo.parse("nope") == GeoResult.Bad("nope"))
    assert(Geo.parse("  nope  ") == GeoResult.Bad("nope"))
    assert(Geo.parse("91   10") == GeoResult.Bad("91   10"))
    assert(Geo.parse("") == GeoResult.Absent)
    assert(Geo.parse("   ") == GeoResult.Absent)
  }

  test("circle area follows the case count") {
    assert(PlaceMap.radius(4, 4) == 18.0)
    assert(PlaceMap.radius(1, 4) == 9.0)
    assert(PlaceMap.radius(0, 4) == 4.5)
    assert(PlaceMap.radius(1, 0) == 4.5)
  }

  test("a place far from the cluster stays outside the frame") {
    val places: Seq[PlaceMap.Place] = Seq(
      place("Калиш", 51.757, 18.083),
      place("Каменец", 48.68056, 26.58056),
      place("Вильна", 54.68722, 25.28),
      place("Петербург", 59.95, 30.31667),
      place("Ляды", 54.60139, 31.16972),
      place("Варшава", 52.23, 21.01111),
      place("Могилев", 53.90894, 30.34296),
      place("Гамбург", 53.55, 10.0),
      place("Иерусалим", 31.77668, 35.23416)
    )
    val (inside, outside) = PlaceMap.partition(places)
    assert(inside.exists(_.name == "Калиш"))
    assert(inside.exists(_.name == "Каменец"))
    assert(outside.map(_.name).toSet == Set("Гамбург", "Иерусалим"))
  }

  private def place(name: String, lat: Double, lon: Double): PlaceMap.Place =
    PlaceMap.Place(name, s"/$name", None, lat, lon, 1)

  private def assertPoint(text: String, lat: Double, lon: Double): Unit =
    Geo.parse(text) match
      case GeoResult.Point(geo) =>
        assert(geo.lat == lat)
        assert(geo.lon == lon)
        assert(Geo.parse(s"$lat $lon") == GeoResult.Point(geo))
      case other =>
        fail(s"$text parsed as $other")

  test("the map counts a case once, draws a ring, and tables an outlier") {
    withSite(): (site, target) =>
      val page: String = html(target, "map.html")
      val svgEnd: Int = page.indexOf("</svg>")
      assert(svgEnd > 0, page)
      val svg: String = page.substring(0, svgEnd)
      val rest: String = page.substring(svgEnd)
      assert(page.contains("""<h1 class="page-title">Карта</h1>"""), page)
      assert(svg.contains("Места, названные в делах"), svg)
      assert(svg.contains("place-map-dot"), svg)
      assert(svg.contains("place-map-ring"), svg)
      assert(svg.contains("place-map-river"), svg)
      assert(svg.contains("place-map-coast"), svg)
      assert(svg.contains("""href="/name/Вильна.html""""), svg)
      assert(svg.contains("""href="/name/Рига.html""""), svg)
      assert(svg.contains("""href="/name/Гродно.html""""), svg)
      assert(svg.contains("Вильна, 2"), svg)
      assert(svg.contains("Рига, 0"), svg)
      assert(!svg.contains("Иерусалим"), svg)
      assert(!svg.contains("Литва"), svg)
      assert(!svg.contains("target="), svg)
      assert(rest.contains("Иерусалим"), rest)
      assert(rest.contains("за рамкой"), rest)
      assert(rest.contains("берег"), rest)
      assert(!rest.contains("Литва"), rest)
      assert(!File(target, "_place-map-base.txt").exists)
      val places: String = html(target, "name/places.html")
      assert(places.contains("Вильна"), places)
      assert(places.contains("Литва"), places)
      assert(!places.contains("Гродно"), places)
      assert(!places.contains("<svg"), places)
      assert(!places.contains("place-map"), places)
      assert(site.pages.rewriteRequest(Path.fromHref("/map")).exists(_.toString == "/map.html"))
      val alias = CollectionAliases.entries(site.pages).find(_.from == Seq("map")).get
      // A map page is a leaf index, so the worker row has no directory `to`.
      assert(alias.to.isEmpty, alias.to)
      assert(alias.index.toString == "/map.html", alias.index.toString)
  }

  test("a site without a base file still draws the map") {
    withSite(includeBase = false): (_, target) =>
      val page: String = html(target, "map.html")
      assert(page.contains("place-map-dot"), page)
      assert(page.contains("Вильна, 2"), page)
      assert(!page.contains("place-map-river"), page)
      assert(!page.contains("place-map-coast"), page)
      assert(!page.contains("берег"), page)
  }

  test("root listing does not link the map") {
    withSite(): (_, target) =>
      val index: String = html(target, "index.html")
      assert(index.contains("Home."), index)
      assert(index.contains("""class="page-list""""), index)
      assert(!index.contains("map.html"), index)
      assert(!index.contains("""href="/map""""), index)
      assert(!index.contains(">Карта<"), index)

    withSite(source = files - "index.md"): (_, target) =>
      val index: String = html(target, "index.html")
      assert(index.contains("""class="page-list""""), index)
      assert(index.contains("Имена"), index)
      assert(!index.contains("map.html"), index)
      assert(!index.contains(">Карта<"), index)
  }

  test("a bad coordinate row is a place map error and the line is kept") {
    val badBase: String =
      """# creek
        |25.0 55.0
        |not-a-point
        |25.2 55.1
        |
        |# coast
        |24.0 57.0
        |24.5 57.2
        |""".stripMargin
    withSite(includeBase = false, source = files ++ Map("_place-map-base.txt" -> badBase)): (_, target) =>
      val errors: String = html(target, "errors.html")
      assert(errors.contains("place map"), errors)
      assert(errors.contains("not a coordinate: not-a-point"), errors)
      assert(errors.contains("/_place-map-base.txt"), errors)
      assert(errors.contains("""id="place-map""""), errors)
      assert(PageErrorKind.PlaceMap.id == "place-map")
      val page: String = html(target, "map.html")
      assert(page.contains("place-map-river"), page)
      assert(page.contains("place-map-coast"), page)
  }

  test("an out-of-range base coordinate is a place-map error") {
    val badBase: String =
      """# creek
        |91.0 25.0
        |25.0 91.0
        |91.1 25.1
        |""".stripMargin
    withSite(includeBase = false, source = files ++ Map("_place-map-base.txt" -> badBase)): (_, target) =>
      val errors: String = html(target, "errors.html")
      val mapStart: Int = errors.indexOf("""id="place-map"""")
      assert(mapStart >= 0, errors)
      val mapUl: Int = errors.indexOf("<ul", mapStart)
      val mapEnd: Int = errors.indexOf("</ul>", mapUl)
      val mapItems: String = errors.substring(mapUl, mapEnd)
      assert(mapItems.contains("not a coordinate: 25.0 91.0"), mapItems)
      assert(!mapItems.contains("not a coordinate: 91.0 25.0"), mapItems)
      assert(!mapItems.contains("not a coordinate: 91.1 25.1"), mapItems)
      assert(!errors.contains("bad geo:"), errors)
      assert(!errors.contains("""id="bad-geo""""), errors)
      val page: String = html(target, "map.html")
      assert(page.contains("place-map-river"), page)
  }

  test("a parent selector that is the catalog name дело still counts the case") {
    val renamed: Map[String, String] = files.map: (name, content) =>
      val path: String = name.replace("inv/case/", "inv/дело/")
      val body: String =
        if name == "inv.xml" then content.replace("""selector="case"""", """selector="дело"""")
        else content
      path -> body
    withSite(source = renamed): (_, target) =>
      val page: String = html(target, "map.html")
      assert(page.contains("Вильна, 2"), page)
  }

  test("an authored axis case resolves to shelf and is not a case") {
    val source: Map[String, String] = files.updated("_terms.xml", collisionTerms)
    withSite(source = source): (site, target) =>
      val inv: Page = site.pages.pages.find(_.sourcePath.exists(_.toString == "/inv.xml")).get
      inv.store.get.axis match
        case StoreAxis.Resolved(file, selector) =>
          assert(file.name == "case")
          assert(selector.id == "shelf")
          assert(selector.names.hasName("case"))
          assert(selector.names.hasName("shelf"))
        case other => fail(other.toString)
      val bound = StoreTree.by(inv).get.selector
      assert(bound.id == "shelf")
      assert(bound == site.terms.selector("shelf"))
      assert(bound.names.hasName("shelf"))
      assert(bound.names.hasName("case"))
      assert(StoreTree.childPages(inv).exists(_.sourcePath.exists(_.toString == "/inv/case/one.xml")))
      assert(site.pages.pages.exists(_.sourcePath.exists(_.toString == "/inv/case/one.xml")))
      assert(!site.pages.pages.exists(_.sourcePath.exists(_.toString.contains("shelf"))))
      assert(site.backLinks.all.exists(link =>
        link.from.sourcePath.exists(_.toString == "/inv/case/one/000.xml") &&
          link.to.page.sourcePath.exists(_.toString == "/name/Вильна.xml")
      ))
      val page: String = html(target, "map.html")
      assert(page.contains("Вильна, 0"), page)
      assert(!page.contains("Вильна, 2"), page)
  }

  test("an unknown store axis is an unknown-axis page error") {
    val source: Map[String, String] = files.updated(
      "inv.xml",
      """<store>
        |  <by selector="missing-axis">
        |    <file>one.xml</file>
        |  </by>
        |</store>
        |""".stripMargin
    ) + ("inv/missing-axis/one.xml" -> tei("One."))
    withSite(source = source): (site, target) =>
      val errors: String = html(target, "errors.html")
      assert(errors.contains("""id="unknown-axis""""), errors)
      val sentence: String = "unknown axis: 'missing-axis' is not a selector"
      assert(errors.split(java.util.regex.Pattern.quote(sentence), -1).length - 1 == 1, errors)
      assert(errors.contains(s"$sentence (/inv.xml)"), errors)
      assert(!errors.contains("Unknown term:"), errors)
      assert(!errors.contains("Not a selector:"), errors)
      val inv: Page = site.pages.pages.find(_.sourcePath.exists(_.toString == "/inv.xml")).get
      inv.store.get.axis match
        case StoreAxis.Unknown(file) => assert(file.name == "missing-axis")
        case other => fail(other.toString)
      assert(StoreTree.by(inv).isEmpty)
      val one: Page =
        site.pages.pages.find(_.sourcePath.exists(_.toString == "/inv/missing-axis/one.xml")).get
      assert(one.sourcePath.exists(_.toString == "/inv/missing-axis/one.xml"))
      assert(StoreTree.childPages(inv).exists(_.sourcePath.exists(_.toString == "/inv/missing-axis/one.xml")))
  }

  test("a non-selector id is not resolved by getById") {
    val terms: String = collisionTerms.replace("    <name lang=\"ru\" n=\"case\"/>\n", "")
    val source: Map[String, String] = files.updated("_terms.xml", terms).updated(
      "inv.xml",
      """<store>
        |  <by selector="case">
        |    <file>one.xml</file>
        |  </by>
        |</store>
        |""".stripMargin
    )
    withSite(source = source): (site, target) =>
      val errors: String = html(target, "errors.html")
      val sentence: String = "unknown axis: 'case' is not a selector"
      assert(errors.split(java.util.regex.Pattern.quote(sentence), -1).length - 1 == 1, errors)
      val inv: Page = site.pages.pages.find(_.sourcePath.exists(_.toString == "/inv.xml")).get
      inv.store.get.axis match
        case StoreAxis.Unknown(file) => assert(file.name == "case")
        case other => fail(other.toString)
  }

  test("an unparseable place geo is bad-geo and is omitted from the map") {
    val badBase: String =
      """# creek
        |25.0 55.0
        |not-a-point
        |25.2 55.1
        |
        |# coast
        |24.0 57.0
        |24.5 57.2
        |""".stripMargin
    val source: Map[String, String] = files ++ Map(
      "_place-map-base.txt" -> badBase,
      "name/Nowhere.xml" ->
        """<place>
          |  <placeName>Nowhere</placeName>
          |  <location><geo>nope</geo></location>
          |</place>
          |""".stripMargin
    )
    withSite(includeBase = false, source = source): (site, target) =>
      val nowhere: Content =
        site.pages.pages.find(_.sourcePath.exists(_.toString == "/name/Nowhere.xml")).get.doc.get
      val vilna: Content =
        site.pages.pages.find(_.sourcePath.exists(_.toString == "/name/Вильна.xml")).get.doc.get
      assert(nowhere.geo == GeoResult.Bad("nope"))
      assert(vilna.geo == Geo.parse("54.68722 25.28"))
      val errors: String = html(target, "errors.html")
      val badStart: Int = errors.indexOf("""id="bad-geo"""")
      assert(badStart >= 0, errors)
      val badUl: Int = errors.indexOf("<ul", badStart)
      val badEnd: Int = errors.indexOf("</ul>", badUl)
      val badItems: String = errors.substring(badUl, badEnd)
      assert(badItems.contains("bad geo: nope"), badItems)
      assert(badItems.contains("/name/Nowhere.xml"), badItems)
      assert(badItems.indexOf("bad geo: nope") == badItems.lastIndexOf("bad geo: nope"), badItems)
      assert(!badItems.contains("not a coordinate"), badItems)
      val mapStart: Int = errors.indexOf("""id="place-map"""")
      assert(mapStart >= 0, errors)
      val mapUl: Int = errors.indexOf("<ul", mapStart)
      val mapEnd: Int = errors.indexOf("</ul>", mapUl)
      val mapItems: String = errors.substring(mapUl, mapEnd)
      assert(mapItems.contains("not a coordinate: not-a-point"), mapItems)
      assert(mapItems.contains("/_place-map-base.txt"), mapItems)
      assert(!mapItems.contains("bad geo:"), mapItems)
      assert(!mapItems.contains("nope"), mapItems)
      val page: String = html(target, "map.html")
      val svgEnd: Int = page.indexOf("</svg>")
      assert(svgEnd > 0, page)
      val svg: String = page.substring(0, svgEnd)
      assert(svg.contains("""href="/name/Вильна.html""""), svg)
      assert(svg.contains("place-map-dot"), svg)
      assert(!svg.contains("""href="/name/Nowhere.html""""), svg)
      assert(!svg.contains("Nowhere"), svg)
      assert(!page.contains("Nowhere"), page)
  }

  test("a parsed geo beside a bad one is a point on the map and one bad-geo row") {
    val source: Map[String, String] = files ++ Map(
      "name/Near.xml" ->
        """<place>
          |  <placeName>Near</placeName>
          |  <location>
          |    <geo>54.69000 25.29000</geo>
          |    <geo>nope</geo>
          |  </location>
          |</place>
          |""".stripMargin,
      "name/Who.xml" ->
        """<person>
          |  <persName>Who</persName>
          |  <geo>nope</geo>
          |</person>
          |""".stripMargin,
      "name/Blank.xml" ->
        """<place>
          |  <placeName>Blank</placeName>
          |  <location><geo>   </geo></location>
          |</place>
          |""".stripMargin
    )
    withSite(source = source): (site, target) =>
      val near: Page =
        site.pages.pages.find(_.sourcePath.exists(_.toString == "/name/Near.xml")).get
      val who: Page =
        site.pages.pages.find(_.sourcePath.exists(_.toString == "/name/Who.xml")).get
      val blank: Page =
        site.pages.pages.find(_.sourcePath.exists(_.toString == "/name/Blank.xml")).get
      assert(near.doc.get.geo == Geo.parse("54.69 25.29"))
      assert(who.doc.get.geo == GeoResult.Absent)
      assert(blank.doc.get.geo == GeoResult.Absent)
      val map: String = html(target, "map.html")
      val svgEnd: Int = map.indexOf("</svg>")
      assert(svgEnd > 0, map)
      val svg: String = map.substring(0, svgEnd)
      assert(svg.contains(s"""href="${near.real.publishedPath}""""), svg)
      val errors: String = html(target, "errors.html")
      val badStart: Int = errors.indexOf("""id="bad-geo"""")
      assert(badStart >= 0, errors)
      val badUl: Int = errors.indexOf("<ul", badStart)
      val badEnd: Int = errors.indexOf("</ul>", badUl)
      val badItems: String = errors.substring(badUl, badEnd)
      assert(badItems.contains("bad geo: nope"), badItems)
      assert(badItems.contains("/name/Near.xml"), badItems)
      assert(badItems.indexOf("bad geo: nope") == badItems.lastIndexOf("bad geo: nope"), badItems)
      assert(badItems.indexOf("/name/Near.xml") == badItems.lastIndexOf("/name/Near.xml"), badItems)
      assert(!badItems.contains("/name/Who.xml"), badItems)
      assert(!badItems.contains("/name/Blank.xml"), badItems)
  }

  test("a bad geo before a valid one stores the point and records one bad-geo row") {
    val source: Map[String, String] = files + (
      "name/Later.xml" ->
        """<place>
          |  <placeName>Later</placeName>
          |  <location>
          |    <geo>nope</geo>
          |    <geo>54.69000 25.29000</geo>
          |  </location>
          |</place>
          |""".stripMargin
    )
    withSite(source = source): (site, target) =>
      val later: Page =
        site.pages.pages.find(_.sourcePath.exists(_.toString == "/name/Later.xml")).get
      assert(later.doc.get.geo == Geo.parse("54.69 25.29"))
      val map: String = html(target, "map.html")
      val svgEnd: Int = map.indexOf("</svg>")
      assert(svgEnd > 0, map)
      val svg: String = map.substring(0, svgEnd)
      assert(svg.contains(s"""href="${later.real.publishedPath}""""), svg)
      val errors: String = html(target, "errors.html")
      val badStart: Int = errors.indexOf("""id="bad-geo"""")
      assert(badStart >= 0, errors)
      val badUl: Int = errors.indexOf("<ul", badStart)
      val badEnd: Int = errors.indexOf("</ul>", badUl)
      val badItems: String = errors.substring(badUl, badEnd)
      assert(badItems.contains("bad geo: nope"), badItems)
      assert(badItems.contains("/name/Later.xml"), badItems)
      assert(badItems.indexOf("bad geo: nope") == badItems.lastIndexOf("bad geo: nope"), badItems)
      assert(badItems.indexOf("/name/Later.xml") == badItems.lastIndexOf("/name/Later.xml"), badItems)
  }

  test("no parseable geo omits the map and the alias") {
    val bare: Map[String, String] = files.map: (name, content) =>
      name -> content.replaceAll("(?s)\\s*<location>.*?</location>", "")
    withSite(source = bare): (site, target) =>
      val vilna: Page = site.pages.pages.find(_.sourcePath.exists(_.toString == "/name/Вильна.xml")).get
      assert(vilna.doc.get.geo == GeoResult.Absent)
      assert(!File(target, "map.html").isFile)
      assert(site.pages.rewriteRequest(Path.fromHref("/map")).isEmpty)
      assert(!CollectionAliases.entries(site.pages).exists(_.from == Seq("map")))
  }

  test("a site with no listPlace still writes the map") {
    val peopleOnly: Map[String, String] = files.updated(
      "name.xml",
      """<entityLists>
        |  <title>Имена</title>
        |  <listPerson n="people"><title>Люди</title></listPerson>
        |</entityLists>
        |""".stripMargin
    )
    withSite(source = peopleOnly): (_, target) =>
      val page: String = html(target, "map.html")
      assert(page.contains("""href="/name/Вильна.html""""), page)
      assert(!File(target, "name/places.html").isFile)
  }

  test("map.md is prose above the figure and its h1 replaces Карта") {
    val prose: Map[String, String] = files + (
      "map.md" ->
        """# Край
          |
          |Смотри реки.
          |""".stripMargin
    )
    withSite(source = prose): (_, target) =>
      val page: String = html(target, "map.html")
      val proseAt: Int = page.indexOf("Смотри реки.")
      val svgAt: Int = page.indexOf("<svg")
      assert(proseAt >= 0 && svgAt > proseAt, page)
      assert(page.contains("""<h1 class="page-title">Край</h1>"""), page)
      assert(page.contains("""<title>Край | Place Map Fixture</title>"""), page)
      assert(!page.contains("""<h1 class="page-title">Карта</h1>"""), page)
      val svgEnd: Int = page.indexOf("</svg>")
      assert(page.substring(svgAt, svgEnd).contains("Места, названные в делах"), page)
  }

  test("a link in map.md is a backlink and an SVG href is not") {
    val prose: Map[String, String] = files ++ Map(
      "map.md" -> "Смотри [заметку](/note.html).\n",
      "note.md" ->
        """---
          |title: Note
          |---
          |Заметка.
          |""".stripMargin
    )
    withSite(source = prose): (site, target) =>
      val note: String = html(target, "note.html")
      val back: Int = note.indexOf("class=\"backlinks\"")
      assert(back >= 0, note)
      assert(note.substring(back).contains("/map.html"), note)
      val map: String = html(target, "map.html")
      assert(map.contains("""href="/name/Вильна.html""""), map)
      assert(!map.contains("class=\"backlinks\""), map)
      val vilna: String = html(target, "name/Вильна.html")
      val vilnaBack: Int = vilna.indexOf("class=\"backlinks\"")
      val section: String = if vilnaBack < 0 then "" else vilna.substring(vilnaBack)
      assert(!section.contains("/map.html"), section)
      assert(!site.backLinks.all.exists(link =>
        link.from.publishedPath.toString == "/map.html" &&
          link.to.page.publishedPath.toString == "/name/Вильна.html"
      ))
  }

  private def withSite(
    includeBase: Boolean = true,
    source: Map[String, String] = Map.empty
  )(body: (Site, File) => Unit): Unit =
    val path: NioPath = NioFiles.createTempDirectory("site-publisher-place-map")
    try
      val dir: File = path.toFile
      val chosen: Map[String, String] = if source.isEmpty then files else source
      val written: Map[String, String] =
        if includeBase then chosen + ("_place-map-base.txt" -> baseText) else chosen
      written.foreach: (relative, content) =>
        Files.write(File(dir, relative), content)
      val target: File = File(dir, "_site")
      val site: Site = Site(SiteOptions(
        sourceDirectoryPath = dir.getAbsolutePath,
        targetDirectoryNameOpt = Some(target.getAbsolutePath),
        treatErrorsAsWarnings = true,
        logLevel = Level.WARN
      ))
      site.generate()
      body(site, target)
    finally
      NioFiles.walk(path).sorted(java.util.Comparator.reverseOrder()).forEach(NioFiles.delete(_))

  private def html(target: File, relative: String): String =
    val file: File = File(target, relative)
    assert(file.isFile, s"missing $relative under $target")
    Files.read(file).replaceAll("\\s+", " ").replace("= ", "=")

  private def tei(body: String): String =
    s"""<TEI>
       |  <teiHeader><fileDesc><titleStmt><title>Leaf</title></titleStmt></fileDesc></teiHeader>
       |  <text><body><p>$body</p></body></text>
       |</TEI>
       |""".stripMargin

  private val collisionTerms: String =
    """<?xml version="1.0" encoding="UTF-8"?>
      |<Terms>
      |  <term id="shelf" selector="yes">
      |    <name lang="en" n="shelf"/>
      |    <name lang="ru" n="case"/>
      |  </term>
      |  <term id="case">
      |    <name lang="en" n="case" plural="cases"/>
      |    <name lang="ru" n="дело" plural="дела"/>
      |  </term>
      |  <term id="book" selector="yes">
      |    <name lang="en" n="book" plural="books"/>
      |    <name lang="ru" n="книга" plural="книги"/>
      |  </term>
      |</Terms>
      |""".stripMargin

  private val baseText: String =
    """# creek
      |25.0 55.0
      |25.2 55.1
      |
      |# coast
      |24.0 57.0
      |24.5 57.2
      |""".stripMargin

  private val files: Map[String, String] = Map(
    "_site_config.yml" ->
      """title: Place Map Fixture
        |description: place map
        |domain: places.test
        |author: Test
        |email: test@places.test
        |lang: ru
        |""".stripMargin,
    "index.md" -> "Home.\n",
    "name.xml" ->
      """<entityLists>
        |  <title>Имена</title>
        |  <listPerson n="people"><title>Люди</title></listPerson>
        |  <listPlace n="places"><title>Места</title></listPlace>
        |</entityLists>
        |""".stripMargin,
    "name/Кто.xml" ->
      """<person>
        |  <persName>Кто</persName>
        |</person>
        |""".stripMargin,
    "name/Вильна.xml" ->
      """<place>
        |  <placeName>Вильна</placeName>
        |  <location><geo>54.68722 25.28000</geo></location>
        |</place>
        |""".stripMargin,
    "name/Рига.xml" ->
      """<place>
        |  <placeName>Рига</placeName>
        |  <location><geo>56.94750 24.10694</geo></location>
        |</place>
        |""".stripMargin,
    "name/Иерусалим.xml" ->
      """<place>
        |  <placeName>Иерусалим</placeName>
        |  <location><geo>31.77668 35.23416</geo></location>
        |</place>
        |""".stripMargin,
    "name/Литва.xml" ->
      """<place>
        |  <placeName>Литва</placeName>
        |</place>
        |""".stripMargin,
    "name/Гродно.xml" ->
      """<place role="town">
        |  <placeName>Гродно</placeName>
        |  <location><geo>53.66935 23.81313</geo></location>
        |</place>
        |""".stripMargin,
    "_terms.xml" ->
      """<?xml version="1.0" encoding="UTF-8"?>
        |<Terms>
        |  <term id="case" selector="yes">
        |    <name lang="en" n="case" plural="cases"/>
        |    <name lang="ru" n="дело" plural="дела"/>
        |  </term>
        |  <term id="book" selector="yes">
        |    <name lang="en" n="book" plural="books"/>
        |    <name lang="ru" n="книга" plural="книги"/>
        |  </term>
        |</Terms>
        |""".stripMargin,
    "inv.xml" ->
      """<store>
        |  <by selector="case">
        |    <file>one.xml</file>
        |    <file>two.xml</file>
        |  </by>
        |</store>
        |""".stripMargin,
    "inv/case/one.xml" ->
      """<collection n="1">
        |  <title>One</title>
        |</collection>
        |""".stripMargin,
    "inv/case/one/000.xml" -> tei("""<placeName ref="Вильна">Вильна</placeName>"""),
    "inv/case/one/001.xml" -> tei("""<placeName ref="Вильна">Вильне</placeName>"""),
    "inv/case/two.xml" ->
      """<collection n="2">
        |  <title>Two</title>
        |</collection>
        |""".stripMargin,
    "inv/case/two/000.xml" -> tei("""<placeName ref="Вильна">Вильна</placeName>"""),
    "loose.xml" -> tei("""<placeName ref="Вильна">Вильна</placeName>"""),
    "books.xml" ->
      """<store>
        |  <by selector="book">
        |    <file>tale.xml</file>
        |  </by>
        |</store>
        |""".stripMargin,
    "books/book/tale.xml" ->
      """<collection n="tale">
        |  <title>Tale</title>
        |</collection>
        |""".stripMargin,
    "books/book/tale/000.xml" -> tei("""<placeName ref="Вильна">Вильна</placeName>""")
  )
