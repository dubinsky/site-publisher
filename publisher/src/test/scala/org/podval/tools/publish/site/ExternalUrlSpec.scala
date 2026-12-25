package org.podval.tools.publish.site

import org.scalatest.funsuite.AnyFunSuite
import java.net.URI

final class ExternalUrlSpec extends AnyFunSuite:
  private def normalized(raw: String): String =
    ExternalUrl.normalize(raw).get.fold(reason => fail(reason), _.toString)

  private def failure(raw: String): String =
    ExternalUrl.normalize(raw).get.fold(identity, uri => fail(uri.toString))

  test("only http and https are external urls") {
    assert(ExternalUrl.normalize("mailto:a@b.test").isEmpty)
    assert(ExternalUrl.normalize("ftp://a.test/x").isEmpty)
    assert(ExternalUrl.normalize("//a.test/x").isEmpty)
    assert(ExternalUrl.normalize("page.md").isEmpty)
    assert(ExternalUrl.isHttp(" HTTPS://a.test/x "))
    assert(!ExternalUrl.isHttp("httpx://a.test/x"))
  }

  test("an ASCII url stays as written, with the scheme and host in lower case and no fragment") {
    assert(normalized("HTTP://Example.ORG:8080/a/B?q=1&r=2#frag") == "http://example.org:8080/a/B?q=1&r=2")
    assert(normalized("https://example.org") == "https://example.org")
    assert(normalized("https://user:pw@example.org/x") == "https://user:pw@example.org/x")
  }

  test("a non-ASCII host becomes punycode") {
    val uri: URI = ExternalUrl.normalize("http://пример.рф/x").get.toOption.get
    assert(uri.getHost == "xn--e1afmkfd.xn--p1ai")
    assert(uri.toString == "http://xn--e1afmkfd.xn--p1ai/x")
  }

  test("a non-ASCII path, query, and user info are percent-encoded as UTF-8") {
    assert(normalized("https://he.wikipedia.org/wiki/תורה?q=ö") ==
      "https://he.wikipedia.org/wiki/%D7%AA%D7%95%D7%A8%D7%94?q=%C3%B6")
    assert(normalized("http://ü@a.test/") == "http://%C3%BC@a.test/")
  }

  test("a space and the other characters URI rejects are encoded") {
    assert(normalized("http://a.test/a b|c[1]\"") == "http://a.test/a%20b%7Cc%5B1%5D%22")
  }

  test("an existing escape is kept and a bare percent is escaped") {
    assert(normalized("http://a.test/%D7%AA%e2") == "http://a.test/%D7%AA%e2")
    assert(normalized("http://a.test/50%") == "http://a.test/50%25")
    assert(normalized("http://a.test/%zz") == "http://a.test/%25zz")
  }

  test("an escaped and a raw spelling of one url normalize to the same text") {
    assert(normalized("http://a.test/é") == normalized("http://a.test/%C3%A9"))
  }

  test("an IPv6 literal and a port parse") {
    assert(normalized("http://[::1]:8080/x") == "http://[::1]:8080/x")
  }

  test("unusable hosts and ports are reasons, not exceptions") {
    assert(failure("http://exa mple.org/x").nonEmpty)
    assert(failure("http://my_host.test/x") == "no valid host")
    assert(failure("http:///x") == "no host")
    assert(failure("http://a.test:80x/") == "invalid port")
  }

