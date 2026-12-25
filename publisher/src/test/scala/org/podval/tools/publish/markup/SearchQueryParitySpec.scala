package org.podval.tools.publish.markup

import org.podval.tools.publish.TempSite
import org.podval.tools.publish.util.Json
import org.scalatest.funsuite.AnyFunSuite
import java.io.File
import java.nio.charset.StandardCharsets
import java.nio.file.Files as NioFiles
import scala.util.Using

final class SearchQueryParitySpec extends AnyFunSuite:
  test("search.js parseQuery and matchRecord agree with SearchQuery on the shared table") {
    val rows: Seq[SearchQueryCases.Match] = SearchQueryCases.matches
    val parseRows: Seq[SearchQueryCases.Parse] = SearchQueryCases.parses
    val payload: String = Json.arr(
      rows.map(row => Json.obj(Seq(
        "query" -> Json.string(row.query),
        "record" -> row.page.recordJson
      ))) ++ parseRows.map(row => Json.obj(Seq(
        "query" -> Json.string(row.query),
        "record" -> SearchQueryCases.Page("").recordJson
      )))
    )
    val results: Seq[JsResult] = runNode(payload)
    assert(results.length == rows.length + parseRows.length, results.toString)

    rows.zip(results.take(rows.length)).foreach: (row, js) =>
      val scalaOk: Boolean = SearchQuery.parse(row.query).isRight
      assert(js.ok == scalaOk, s"parse ${row.query}: js=${js.ok} scala=$scalaOk")
      val scalaMatch: Boolean =
        SearchQuery.parse(row.query).exists(parsed => SearchQuery.matches(parsed.node, row.page.hit))
      assert(js.matches == scalaMatch, s"match ${row.query} / ${row.page.text}: js=${js.matches} scala=$scalaMatch")
      assert(js.matches == row.accepts, s"table ${row.query} / ${row.page.text}")

    parseRows.zip(results.drop(rows.length)).foreach: (row, js) =>
      val scala: Either[String, SearchQuery.Parsed] = SearchQuery.parse(row.query)
      assert(js.ok == scala.isRight, s"parse ${row.query}: js=${js.ok} scala=${scala.isRight}")
      assert(js.ok == row.ok, row.query)
      scala.foreach: parsed =>
        assert(js.words == parsed.words, s"${row.query}: js=${js.words} scala=${parsed.words}")
        assert(js.words == row.words, s"${row.query}: js=${js.words} table=${row.words}")
  }

  private final case class JsResult(ok: Boolean, words: Seq[String], matches: Boolean)

  private def runNode(payload: String): Seq[JsResult] =
    var results: Seq[JsResult] = Nil
    TempSite.withTempDirectory("site-publisher-search-parity"): dir =>
      copyResource("/org/podval/tools/publish/site/assets/js/search.js", File(dir, "search.mjs"))
      copyResource("/search-query-parity.mjs", File(dir, "search-query-parity.mjs"))
      val process: Process = ProcessBuilder("node", File(dir, "search-query-parity.mjs").getAbsolutePath)
        .directory(dir)
        .start()
      process.getOutputStream.write(payload.getBytes(StandardCharsets.UTF_8))
      process.getOutputStream.close()
      val stdout: String = new String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8)
      val stderr: String = new String(process.getErrorStream.readAllBytes(), StandardCharsets.UTF_8)
      val code: Int = process.waitFor()
      assert(code == 0, s"node exit $code\n$stderr\n$stdout")
      results = stdout.linesIterator.filter(_.nonEmpty).map: line =>
        val parts: Array[String] = line.split("\t", -1)
        assert(parts.length >= 2, line)
        JsResult(
          ok = parts(0) == "1",
          matches = parts(1) == "1",
          words = parts.drop(2).toSeq.filter(_.nonEmpty)
        )
      .toSeq
    results

  private def copyResource(path: String, target: File): Unit =
    val stream = getClass.getResourceAsStream(path)
    assert(stream != null, s"missing classpath resource $path")
    Using.resource(stream): in =>
      NioFiles.write(target.toPath, in.readAllBytes())
