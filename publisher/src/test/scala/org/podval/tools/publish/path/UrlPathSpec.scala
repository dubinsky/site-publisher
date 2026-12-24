package org.podval.tools.publish.path

import org.scalatest.funsuite.AnyFunSuite

final class UrlPathSpec extends AnyFunSuite:
  test("encodes reserved characters in each segment and keeps the slashes") {
    assert(UrlPath.encodePath("/a b/c?d.html") == "/a%20b/c%3Fd.html")
    assert(UrlPath.encodePath("/notes/") == "/notes/")
    assert(UrlPath.encodePath("/") == "/")
    assert(UrlPath.encodePath("/100%.html") == "/100%25.html")
    assert(UrlPath.encodePath("/a#b.html") == "/a%23b.html")
    assert(UrlPath.encodePath("/\"<>\\`{}|^") == "/%22%3C%3E%5C%60%7B%7D%7C%5E")
    assert(UrlPath.encodePath("/\u0001\u007f") == "/%01%7F")
  }

  test("leaves unreserved characters, sub-delimiters, @, and non-ASCII raw") {
    val raw: String = "/книги/a-b_c.d~e@f!$&'()*+,;=:"
    assert(UrlPath.encodePath(raw) == raw)
    assert(!UrlPath.encodePath("/a b").contains('+'))
  }

  test("a fragment stays raw") {
    assert(UrlPath.encodeUrl("/What?.html", Some("What?")) == "/What%3F.html#What?")
    assert(UrlPath.encodeUrl("/notes.html", None) == "/notes.html")
    assert(UrlPath.encodeUrl("", Some("id")) == "#id")
  }

  test("a query stays raw and sits before the fragment") {
    assert(UrlPath.encodeUrl("/pixel.svg", None, Some("?v=2")) == "/pixel.svg?v=2")
    assert(UrlPath.encodeUrl("/pixel.svg", Some("x"), Some("?v=2")) == "/pixel.svg?v=2#x")
  }

  test("decodePath restores reserved characters and keeps a decoded slash in the segment") {
    assert(UrlPath.decodePath("/a%20b/c%3Fd.html").contains("/a b/c?d.html"))
    assert(UrlPath.decodePath("/a%2Fb").contains("/a%2Fb"))
    assert(UrlPath.decodePath("/100%25.html").contains("/100%.html"))
    assert(UrlPath.decodePath("/bad%2").isEmpty)
    assert(UrlPath.decodePath("/bad%GG").isEmpty)
  }
