package org.podval.tools.publish.markup

import org.scalatest.funsuite.AnyFunSuite

final class SearchQuerySpec extends AnyFunSuite:
  private def parsed(query: String): SearchQuery.Parsed =
    SearchQuery.parse(query) match
      case Right(result) => result
      case Left(error) => fail(s"$query → $error")

  test("the shared query table accepts and rejects the same pages") {
    SearchQueryCases.matches.foreach: row =>
      val matched: Boolean = SearchQuery.matches(parsed(row.query).node, row.page.hit)
      assert(matched == row.accepts, s"${row.query} / ${row.page.text}")
  }

  test("the shared query table parses words and rejects a broken query") {
    SearchQueryCases.parses.foreach: row =>
      SearchQuery.parse(row.query) match
        case Right(result) =>
          assert(row.ok, row.query)
          assert(result.words == row.words, s"${row.query} → ${result.words}")
        case Left(_) =>
          assert(!row.ok, row.query)
  }

  test("combining marks stay in the word and the match key drops them") {
    assert(SearchQuery.tokens(SearchQueryCases.pointed) == Seq(SearchQueryCases.plain))
    assert(SearchQuery.tokens(SearchQueryCases.plain) == Seq(SearchQueryCases.plain))
  }
