package org.podval.tools.publish.site

import org.scalatest.funsuite.AnyFunSuite
import java.io.IOException
import java.net.UnknownHostException
import java.net.http.HttpTimeoutException
import java.nio.channels.UnresolvedAddressException

final class ExternalLinksOutcomeSpec extends AnyFunSuite:
  import ExternalLinks.Outcome

  test("2xx and 3xx are live") {
    Seq(200, 204, 301, 304).foreach(status => assert(ExternalLinks.outcome(status, None) == Outcome.Live, status))
  }

  test("408, 429, and 5xx are inconclusive and carry Retry-After") {
    Seq(408, 429, 500, 502, 503, 504).foreach: status =>
      assert(
        ExternalLinks.outcome(status, Some("7")) == Outcome.Inconclusive(status.toString, None, Some("7")),
        status
      )
  }

  test("the other 4xx are broken") {
    Seq(400, 401, 403, 404, 410, 451).foreach: status =>
      assert(ExternalLinks.outcome(status, None) == Outcome.Broken(status.toString, None), status)
  }

  test("a transport failure is inconclusive and names its message, or its class") {
    val timeout: HttpTimeoutException = HttpTimeoutException("request timed out")
    assert(ExternalLinks.outcome(timeout) == Outcome.Inconclusive("request timed out", Some(timeout), None))
    val silent: IOException = IOException()
    assert(ExternalLinks.outcome(silent) == Outcome.Inconclusive("IOException", Some(silent), None))
  }

  test("an unresolved host is recognized through wrapping causes") {
    assert(ExternalLinks.unresolvedHost(UnknownHostException("a.test")))
    assert(ExternalLinks.unresolvedHost(IOException("wrapped", UnresolvedAddressException())))
    assert(!ExternalLinks.unresolvedHost(HttpTimeoutException("slow")))
  }

  test("backoff doubles from a second and Retry-After replaces it, capped at 30 seconds") {
    assert(ExternalLinks.backoff(1, None).toMillis == 1000L)
    assert(ExternalLinks.backoff(2, None).toMillis == 2000L)
    assert(ExternalLinks.backoff(1, Some("5")).toMillis == 5000L)
    assert(ExternalLinks.backoff(1, Some(" 0 ")).toMillis == 0L)
    assert(ExternalLinks.backoff(1, Some("3600")).toMillis == 30000L)
    assert(ExternalLinks.backoff(2, Some("Wed, 21 Oct 2026 07:28:00 GMT")).toMillis == 2000L)
    assert(ExternalLinks.backoff(1, Some("-1")).toMillis == 1000L)
  }
