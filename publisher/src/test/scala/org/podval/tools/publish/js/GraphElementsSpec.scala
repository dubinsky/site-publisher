package org.podval.tools.publish.js

import org.podval.tools.publish.TempSite
import org.podval.tools.publish.util.Json
import org.scalatest.funsuite.AnyFunSuite
import java.io.File
import java.nio.charset.StandardCharsets
import java.nio.file.Files as NioFiles
import scala.util.Using

final class GraphElementsSpec extends AnyFunSuite:
  private final case class Case(nodes: Seq[String], edges: Seq[(String, String, String)]):
    def json: String = Json.obj(Seq(
      "nodes" -> Json.arr(nodes.map(id => Json.obj(Seq("id" -> Json.string(id), "title" -> Json.string(id))))),
      "edges" -> Json.arr(edges.map((source, target, kind) => Json.obj(Seq(
        "source" -> Json.string(source),
        "target" -> Json.string(target),
        "kind" -> Json.string(kind)
      ))))
    ))

  private final case class Built(directed: Boolean, nodes: Int, skipped: Int, edges: Seq[String]) derives CanEqual

  test("graph.js keeps edge direction on a small graph, collapses opposite edges on a large one, and skips missing endpoints") {
    val small: Seq[String] = Seq("/a", "/b", "/c")
    val large: Seq[String] = (0 to 400).map(n => s"/n$n")
    val cases: Seq[Case] = Seq(
      Case(small, Seq(("/a", "/b", "link"), ("/b", "/a", "link"))),
      Case(small, Seq(("/a", "/b", "link"), ("/a", "/b", "link"))),
      Case(small, Seq(("/a", "/b", "link"), ("/a", "/b", "transclude"))),
      Case(small, Seq(("/a", "/missing", "link"), ("/missing", "/a", "link"), ("/a", "/c", "link"))),
      Case(large, Seq(("/n0", "/n1", "link"), ("/n1", "/n0", "link"), ("/n0", "/n1", "transclude"))),
      Case(Seq.empty, Seq.empty)
    )
    val built: Seq[Built] = runNode(Json.arr(cases.map(_.json)))
    assert(built.length == cases.length, built.toString)

    assert(built(0) == Built(directed = true, 3, 0, Seq("/a->/b:link", "/b->/a:link")))
    assert(built(1) == Built(directed = true, 3, 0, Seq("/a->/b:link")))
    assert(built(2) == Built(directed = true, 3, 0, Seq("/a->/b:link", "/a->/b:transclude")))
    assert(built(3) == Built(directed = true, 3, 2, Seq("/a->/c:link")))
    assert(built(4) == Built(directed = false, 401, 0, Seq("/n0~/n1:link", "/n0~/n1:transclude")))
    assert(built(5) == Built(directed = true, 0, 0, Seq.empty))
  }

  private def runNode(payload: String): Seq[Built] =
    var results: Seq[Built] = Nil
    TempSite.withTempDirectory("site-publisher-graph-elements"): dir =>
      copyResource("/org/podval/tools/publish/site/assets/js/graph.js", File(dir, "graph.mjs"))
      copyResource("/graph-elements.mjs", File(dir, "graph-elements.mjs"))
      val process: Process = ProcessBuilder("node", File(dir, "graph-elements.mjs").getAbsolutePath)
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
        assert(parts.length == 4, line)
        Built(
          directed = parts(0) == "1",
          nodes = parts(1).toInt,
          skipped = parts(2).toInt,
          edges = parts(3).split("\\|").toSeq.filter(_.nonEmpty)
        )
      .toSeq
    results

  private def copyResource(path: String, target: File): Unit =
    val stream = getClass.getResourceAsStream(path)
    assert(stream != null, s"missing classpath resource $path")
    Using.resource(stream): in =>
      NioFiles.write(target.toPath, in.readAllBytes())
