package org.podval.tools.publish.util

import java.io.{File, IOException, InputStream}
import java.nio.charset.{CharacterCodingException, StandardCharsets}
import java.nio.file.{Path as NioPath, StandardCopyOption, StandardOpenOption, Files as NFiles}
import java.nio.file.StandardCopyOption.ATOMIC_MOVE
import java.nio.file.attribute.PosixFilePermission
import scala.util.control.NonFatal

object Files:
  def requireExists(file: File): Unit = require(file.exists, s"File does not exist: $file")

  def requireDirectory(file: File): Unit = require(file.isDirectory, s"File is not a directory: $file")

  def requireFile(file: File): Unit = require(file.isFile, s"File is a directory: $file")

  def list(directory: File): List[File] =
    Option(directory.listFiles).getOrElse(Array.empty[File]).toList.sortBy(_.getName)

  // A leading dot, an empty suffix, and a digit-only suffix are part of the name.
  def nameAndExtension(fullName: String): (String, Option[String]) =
    val dot: Int = fullName.lastIndexOf('.')
    if dot <= 0 then (fullName, None)
    else
      val ext: String = fullName.substring(dot + 1)
      if ext.isEmpty || ext.forall(_.isDigit) then (fullName, None)
      else (fullName.substring(0, dot), Some(ext))

  def lastSegment(path: String): String =
    path.split('/').lastOption.getOrElse(path)

  def readUtf8(file: File): Either[CharacterCodingException, String] =
    try Right(NFiles.readString(file.toPath, StandardCharsets.UTF_8))
    catch case error: CharacterCodingException => Left(error)

  def read(file: File): String =
    readUtf8(file).fold(error => throw IOException(s"not UTF-8: $file", error), identity)

  def replaceUtf8(file: File, output: String): Unit =
    val path: NioPath = file.toPath
    // Rewrite the referent so a symlink stays a symlink.
    val target: NioPath = if NFiles.isSymbolicLink(path) then path.toRealPath() else path
    val temp: NioPath = target.resolveSibling(target.getFileName.toString + ".pretty-print.tmp")
    val permissions: Option[java.util.Set[PosixFilePermission]] =
      try Some(NFiles.getPosixFilePermissions(target))
      catch case _: UnsupportedOperationException => None
    try
      NFiles.writeString(
        temp,
        output,
        StandardCharsets.UTF_8,
        StandardOpenOption.CREATE,
        StandardOpenOption.TRUNCATE_EXISTING
      )
      permissions.foreach(NFiles.setPosixFilePermissions(temp, _))
      NFiles.move(temp, target, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING)
    catch
      case error: Exception =>
        NFiles.deleteIfExists(temp)
        throw error

  def write(toFile: File, content: String): Unit =
    toFile.getParentFile.mkdirs()
    NFiles.writeString(toFile.toPath, content, StandardOpenOption.CREATE, StandardOpenOption.TRUNCATE_EXISTING)

  def deleteDirectory(file: File): Unit =
    if file.isDirectory then
      val children: Array[File] = file.listFiles
      if children == null then
        throw IOException(s"Cannot list directory: $file")
      children.foreach(deleteDirectory)
    if !file.delete then
      throw IOException(s"Cannot delete: $file")

  // `Files.move` cannot replace a non-empty directory. Two renames on the same parent.
  // A symlink at `target` is renamed aside; its referent is not walked.
  def replaceDirectory(staging: File, target: File, previous: File): Unit =
    if target.getParentFile == null then
      throw IllegalArgumentException(s"Target directory has no parent: $target")
    if !target.exists() then
      NFiles.move(staging.toPath, target.toPath, ATOMIC_MOVE)
    else
      NFiles.move(target.toPath, previous.toPath, ATOMIC_MOVE)
      try
        NFiles.move(staging.toPath, target.toPath, ATOMIC_MOVE)
      catch case NonFatal(error) =>
        NFiles.move(previous.toPath, target.toPath, ATOMIC_MOVE)
        throw error
      deletePrevious(previous)

  // Do not promote staging. A partial write and a finished tree look the same on disk.
  def recoverInterruptedSwap(target: File, previous: File, staging: File): Unit =
    if !target.exists() && previous.exists() then
      NFiles.move(previous.toPath, target.toPath, ATOMIC_MOVE)
    else if target.exists() && previous.exists() then
      deletePrevious(previous)
    if staging.exists() then deleteDirectory(staging)

  private def deletePrevious(previous: File): Unit =
    if NFiles.isSymbolicLink(previous.toPath) then NFiles.delete(previous.toPath)
    else deleteDirectory(previous)

  def copy(fromFile: File, toFile: File): Unit =
    requireExists(fromFile)
    requireFile(fromFile)
    toFile.getParentFile.mkdirs()
    NFiles.copy(fromFile.toPath, toFile.toPath, StandardCopyOption.REPLACE_EXISTING)

  def readResource(name: String): String =
    val stream: InputStream = getClass.getResourceAsStream(name)
    try
      String(stream.readAllBytes(), StandardCharsets.UTF_8)
    finally
      stream.close()

