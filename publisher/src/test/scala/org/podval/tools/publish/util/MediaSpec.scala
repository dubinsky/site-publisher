package org.podval.tools.publish.util

import org.scalatest.funsuite.AnyFunSuite

final class MediaSpec extends AnyFunSuite:
  test("avif is an image with its own media type, in any case") {
    assert(Media.imageMediaType("avif").contains("image/avif"))
    assert(Media.imageMediaType("AVIF").contains("image/avif"))
    assert(Media.isImage("avif"))
    assert(Media.isAsset("avif"))
  }

  test("flac, opus, and aac are audio") {
    Seq("flac", "opus", "aac", "FLAC").foreach: extension =>
      assert(Media.isAudio(extension), extension)
      assert(!Media.isVideo(extension), extension)
      assert(!Media.isImage(extension), extension)
      assert(Media.isAsset(extension), extension)
  }

  test("mov is video") {
    Seq("mov", "MOV").foreach: extension =>
      assert(Media.isVideo(extension), extension)
      assert(!Media.isAudio(extension), extension)
      assert(Media.isAsset(extension), extension)
  }

  test("the earlier types are unchanged, and webm stays video only") {
    assert(Media.imageMediaType("webp").contains("image/webp"))
    assert(Media.isAudio("mp3"))
    assert(Media.isVideo("webm"))
    assert(!Media.isAudio("webm"))
    assert(Media.isAsset("pdf"))
    assert(!Media.isAsset("txt"))
  }
