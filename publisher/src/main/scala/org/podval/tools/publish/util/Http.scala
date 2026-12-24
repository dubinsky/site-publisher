package org.podval.tools.publish.util

import com.sun.net.httpserver.{HttpExchange, HttpServer, SimpleFileServer}
import org.podval.tools.publish.path.UrlPath
import java.io.{File, UncheckedIOException}
import java.net.{BindException, InetSocketAddress, URLConnection}
import java.nio.file.Files as NioFiles

object Http:
  val localhost: String = "127.0.0.1"
  val defaultPort: Int = 8000

  // Prefer 8000 so `serve()` has a stable URL. If it is taken (another serve,
  // CI sibling, …), bind an ephemeral port; callers read the real port from
  // the returned server / `httpServerPort` / `Page.uri`.
  def start(
    root: File,
    rewrite: String => Option[String] = _ => None
  ): HttpServer =
    val rootPath: java.nio.file.Path = root.getAbsoluteFile.toPath
    try
      startOn(rootPath, defaultPort, rewrite)
    catch
      case e: UncheckedIOException if e.getCause.isInstanceOf[BindException] =>
        startOn(rootPath, 0, rewrite)
      case e: java.io.IOException if e.getCause.isInstanceOf[BindException] =>
        startOn(rootPath, 0, rewrite)
      case e: BindException =>
        startOn(rootPath, 0, rewrite)

  private def startOn(
    root: java.nio.file.Path,
    port: Int,
    rewrite: String => Option[String]
  ): HttpServer =
    val address: InetSocketAddress = InetSocketAddress(localhost, port)
    val files = SimpleFileServer.createFileHandler(root)
    val result: HttpServer = HttpServer.create(address, 0)
    result.createContext("/", (ex: HttpExchange) =>
      val raw: String = Option(ex.getRequestURI.getRawPath).getOrElse("/")
      val decoded: String = UrlPath.decodePath(raw).getOrElse(raw)
      rewrite(decoded) match
        case Some(target) if target != decoded =>
          sendRedirect(ex, UrlPath.encodePath(target))
        case Some(target) =>
          val file: File = fileAt(root, target)
          if file.isFile then sendFile(ex, file, 200)
          else sendNotFound(ex, root)
        case None =>
          val file: File = fileAt(root, decoded)
          if file.isFile || directoryIndex(root, decoded).isFile then files.handle(ex)
          else sendNotFound(ex, root)
    )
    result.setExecutor(null)
    result.start()
    result

  private def fileAt(root: java.nio.file.Path, urlPath: String): File =
    urlPath.split("/").filter(_.nonEmpty).foldLeft(root)(_.resolve(_)).toFile

  private def directoryIndex(root: java.nio.file.Path, urlPath: String): File =
    val directory: File = fileAt(root, urlPath)
    if urlPath.endsWith("/") || directory.isDirectory then File(directory, "index.html")
    else File(root.toFile, "missing")

  private def sendRedirect(ex: HttpExchange, location: String): Unit =
    ex.getResponseHeaders.set("Location", location)
    ex.getResponseHeaders.set("Cache-Control", "no-store")
    ex.sendResponseHeaders(301, -1)
    ex.close()

  private def sendNotFound(ex: HttpExchange, root: java.nio.file.Path): Unit =
    val page: File = root.resolve("404.html").toFile
    if page.isFile then sendFile(ex, page, 404)
    else
      ex.sendResponseHeaders(404, -1)
      ex.close()

  private def sendFile(ex: HttpExchange, file: File, status: Int): Unit =
    val mime: String =
      Option(URLConnection.guessContentTypeFromName(file.getName)).getOrElse("application/octet-stream")
    val bytes: Array[Byte] = NioFiles.readAllBytes(file.toPath)
    ex.getResponseHeaders.set("Content-Type", mime)
    val writeBody: Boolean = !ex.getRequestMethod.equalsIgnoreCase("HEAD")
    if writeBody then
      ex.sendResponseHeaders(status, bytes.length.toLong)
      val out = ex.getResponseBody
      out.write(bytes)
      out.close()
    else
      ex.sendResponseHeaders(status, -1)
      ex.close()
