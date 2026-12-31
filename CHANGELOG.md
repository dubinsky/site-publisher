# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/), and this project adheres to
[Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

- HTML parse uses jsoup 1.24.1 instead of TagSoup 1.2.1.

- Collector pages now emit an `<h1>` (`.store-current` when titled, or the current breadcrumb `.store-path-current` on untitled collection documents and their facsimile viewers) with no visual change, and `<title>` includes the archive breadcrumb path on collection documents and their facsimile viewers.

- Cleaned up stale Obsidian comments in `LinkContext`, switched `body` `min-height` to `100dvh`, rendered `[…]` for any empty TEI `<gap>` (with or without `@reason`), and scoped Russian guillemets for `TEI tei-title[level=a]:lang(ru)`.

- `PlaceMap` generates a deterministic per-map `clipPath` id (`place-map-frame-<hash>`) instead of a hard-coded id, and `graph.js` passes `"noopener"` when `d.target === "_blank"` without breaking named-window reuse.

- Document utility links (`.document-links`) are now unboxed icon+label controls separated by flex gap (no middots) in the order `Facsimile`, `Cite` (with `quote-right` icon), `GitHub` (with visible `GitHub` label).
- Document-header footnotes emitted by `PageHeader.collectorHeaderXml` use the `_header` id prefix so their link, tooltip, and body ids do not collide with document-body footnotes on the same page.
- Layout tables are wrapped in `div.table-scroll` (skipping collection indexes, document headers, pre-wrapped tables, and tables inside tips) so mobile scrolling preserves table semantics, `Icon.html` sets `aria-hidden="true"` by default (removing the `html(ariaHidden)` overload), and local videos and video embeds emit a print-only sibling `p.video-link` using watch URLs for YouTube and Vimeo.
- Embedded video iframes receive a localized default `title` when none is authored, wiki image embeds use a non-size label or file name instead of `"Image: <path>"`, TEI `<gap>` and `<unclear>` localize common `reason`/`cert`/`unit` tokens (including `implied` and `torn`) and include `quantity`/`unit` on `<gap>`, and tips without link ids (gap, unclear, hand, date) receive unique generated `id`, `role="tooltip"`, and matching `aria-describedby` attributes across fragments, transclusions, and copied footnote bodies.
- DocBook tables resolve CALS `colspec`/`spanspec` spans into `colspan` (reporting unknown names as invalid attributes), empty `xref` links use target titles before falling back to raw ids, and `glossary` preserves `glossdiv` titles and separate lists. TEI `row[@role=label]` and `cell[@role=label]` emit `<th scope="col|row">` (CSS selectors extended), and `<graphic>` sets `alt` from `<desc>`, `<figure><figDesc>` (when `<head>` is the caption), or `""`.
- Inline `$…$` math is rewritten server-side to `\(…\)` using Pandoc's delimiter rule (skipping `code`, `pre`, `script`, `style`, `textarea`, and `$$…$$`), and MathJax no longer enables single-dollar inline delimiters so prose dollar amounts like `$5 and $10` or `($4.15)` stay plain text.
- Google Fonts load from `<link rel="preconnect">` and `<link rel="stylesheet">` in the page head instead of a CSS `@import` in `tokens.css`, so font discovery no longer waits for the `style.css` import chain.
- The graph keeps edge direction: up to 400 vertices each edge has an arrowhead and opposite links stay two edges; above that, edges have no arrowhead and opposite edges of one kind are drawn as one. An edge in `graph.json` that names a missing vertex is skipped and logged instead of blanking the graph.
- Where the facsimile pane is not shown (under 1312px, a translation, or the pane turned off), the document header has a labelled facsimile button that opens the viewer, and the page-break mark is at least 24px tall.
- The search page has a heading and always shows the number of results. Each hit starts with its link, then the date and kind, then the snippet. The filters are styled (`search.css`). `search.js` null-checks the status element everywhere, and the language filter hides records with no language like the year and archive filters do.
- `ProsePrettyPrint` accepts `--include-drafts` (default false), so a directory walk can reflow `_drafts` as site pretty-print does.
- A resolved internal page link keeps its query string (`notes.html?v=1#alpha` becomes `/notes.html?v=1#alpha`), as a rewritten asset URL does. A page name that contains `?` still resolves first.
- The Markdown `%%comment%%` and `^[inline footnote]` scanners share one backslash-escape test.
- A long AsciiDoc paragraph no longer overflows the stack in the prose scanner. Prose layout, `break="no"` joining, and place-map labels no longer rescan their input on every step. A generated link id is set only on an internal link, the one a backlink needs, so an external link keeps no `_generated_id`.
- A link to an empty section path (`[[#]]`) is unresolved. Facsimile asides, the place map, chunk names, and linked-image figures carry their checked values instead of re-reading them with `.get`, `.head`, or `.last`.
- `check-links` requests up to 8 URLs at once and 2 per host, retries a 408, 429, 5xx, timeout, or connection failure up to 3 times (honoring `Retry-After`), and lists a URL that keeps failing as `inconclusive external link`, which does not fail the build. A host name that does not resolve is still a broken link.
- `check-links` checks `http` and `https` URLs with a non-ASCII host, a non-ASCII or illegal path or query, and reports a URL it cannot parse as `broken external link` instead of skipping it.
- `avif` images, `flac`, `opus`, and `aac` audio, and `mov` video are media files.
- Publisher tests share one temp-site helper, and `search.js` is checked against `SearchQuery` on the same query table.
- CSS breakpoints are documented, publisher spacing uses `--space-*`, tooltips share one rule, sticky offsets use `--sticky-offset`, and direction follows HTML `dir`. PDF folios mirror for a right-to-left document.
- Text direction follows a script subtag when present, otherwise the language default script. `he-Latn` is LTR, and `arc`, `ur`, `ps`, `sd`, `ug`, `dv`, `syr`, and `jrb` are RTL.
- Prose wrap counts grapheme clusters. Search and `break="no"` joining keep combining marks on the word; search matching strips those marks so an unpointed query finds pointed text.
- Shared helpers cover incoming-link sections, header joins, and published enum tokens. JSON and JavaScript string escapes stay distinct.
- Page lookup uses the source index, and generation caches directory children, git dates, raw TEI reads, and font files.
- AsciiDoc rendering keeps `SafeMode.UNSAFE` for relative and parent-directory includes, and `convert` synchronizes on Asciidoctor.
- DocBook `biblioref` reads a locator from `@begin`, `@end`, and `@units`. TEI `note place="bottom"` is a source footnote.
- Diplomatic search text omits `fw`.
- Page lists use the site-language collator and a file-id tie-breaker. Inline-list tags stay on `/tags` only.
- Non-UTF-8 markup is `not UTF-8`. Collection-part `from` mismatches are `invalid attribute`.
- PDF, reading, posts-page, and PDF-embed strings follow the site language. Year-index day headings use Russian genitive months from Messages.
- Collection index titles use visible text. Page-path separators are hidden from screen readers.
- TEI `rend` tokens `underline` and `big` match as words. `caps` is small caps.
- The prose pretty-print directory walk uses the same ignore rules as site pretty-print.
- Hebrew and Yiddish runs are `1.1em`. `<html lang="he">` and `<html lang="yi">` keep the root size.
- Collection indexes stack each document on a phone or tablet, with the document link first.
- Collection index print starts the table on the first page and keeps every column on the page.
- Footnote markers and highlighted backlink snippets meet WCAG AA contrast.
- The phone menu shows text labels, and document-page crumbs and the metadata table are usable at narrow widths.
- Identifier, extension, host, and option comparisons use `Locale.ROOT`.
- A missing bibliography file is reported even when `csl` is absent.
- Wiki audio uses `controls="controls"`.
- Pretty-print decides a doctype internal subset from the parser, not a raw substring search.
- Citation keys accept `.`, `/`, and `+`, and AsciiDoc cite lists validate the first key.
- Invalid TEI `@rows`, DocBook `@morerows`, wiki sizes, and PDF `page`/`height` are `invalid attribute` errors.
- PDF embed height accepts positive digits or digits plus `px`.
- TEI dates parse the W3C grammar, including a BCE year and a time on a full day.
  Unknown `@calendar` and a reversed range are `InvalidDate`.
- Entity-list titles use the site language.
- AsciiDoc `cite` macros can be escaped, and a locator may contain `]`.
- Markdown `\@handle` stays literal text.
- A chunk whose section id is `index` no longer overwrites the chunk TOC.
- `pretty-print` writes through a symlink, keeps the file mode, and a directory walk ignores non-prose files.
- A post file name must put `-` after the date.
- `--serve` 301s collection aliases to the public URL, matching the Worker, and sends `Cache-Control: no-store`.
- In-page links use the same directory form as the canonical URL.
- A post or a dated page is `article` / `BlogPosting`. Configured `home:` is home for SEO. `og:locale` uses a default territory.
- Site `image` and front-matter `image` emit social image tags. Front-matter `noindex` hides a page from search and the sitemap.
- Generate writes `/404.html` when the site does not already have that file. `/errors.html` and a generated `/404.html` are `noindex`.
- `robots.txt` includes `User-agent: *` and `Allow: /`.
- Nested `.gitignore` files apply under their directory. Git `HEAD` is a `generateSite` input.
- Render-time errors fail the build unless `treatErrorsAsWarnings` is true. `/errors.html` is written after PDFs.
  A missing category hub stays non-fatal. The generate action still defaults `treat-errors-as-warnings` to true.
- Alias Worker routes are `/{prefix}`, `/{prefix}/`, and `/{prefix}/*`, and Wrangler TOML strings are escaped.
- The design note lives in `design.md`.
- Direction and script follow `-` and `_` subtags. `he_IL` is right-to-left, and
  `ar-Latn` is left-to-right.
- Splitting a paragraph around a transclusion keeps the paragraph id on the first
  piece only.
- An unresolved link inside a transclusion is marked `unresolved-link` and
  reported on the host page.
- A missing-page facsimile mark drops `aria-current` when the reader moves on.
- `/` on the graph page focuses graph search only when the reader is not typing
- A TEI `handNote` hover tip collapses whitespace. An AsciiDoc footnote body does not keep the space after the leading `.`. A transcluded SVG `url(#id)` reference (`clip-path`, `mask`, `filter`, `fill`, `stroke`, markers) follows the prefixed id, so two transcluded place maps keep separate clip paths.
  in another field.
- The generator rejects a missing source directory, an extra positional argument,
  and an unknown `--` flag.
- A named-window page jumps to a fragment with `getElementById`, including ids
  that contain `?`, `.`, `:`, or a leading digit.
- A rewritten asset URL keeps its query string.
- `/tags.html` keeps the space-to-hyphen slug and suffixes a colliding tag id.
- Heading and glossary ids collapse whitespace and suffix a colliding generated id.
- An unclosed YAML `---` front-matter fence is `unclosed-front-matter`.
- A closed multi-line `%%...%%` comment is omitted, including across lines.
- A Markdown admonition title keeps emphasis, code, and links.
- A reused footnote keeps one body and gives each occurrence its own src id and backlink.
- A wiki `^id` that conflicts with an existing id stays addressable, and duplicate `^id`s are reported.
- An inline footnote keeps a Markdown link in the note, and a lone backtick is
  literal text.
- A href, wiki-link target, alias, or permalink keeps a last-dot suffix in the name
  unless that suffix is a published file type.
  `[[Scala 3.5 notes]]`, a post titled `Scala 3.5 notes`, and permalink `/notes/v1.2b` resolve.
- Page scan walks files and directories in name order, so collisions, duplicate reports,
  and posts with the same date do not depend on filesystem listing order.
- The alias Worker percent-encodes a redirect target per segment, including `%`.
  An encoded slash in a request segment stays inside that segment.
- Playwright browser cache keys include the Playwright version.
  Dependabot checks GitHub Actions in `.github/workflows` and `.github/actions/*`.
- Atom feed and entry titles use `type="text"`.
- The sitemap omits `/errors.html`.
- Short page and post dates use the site language locale.
- `<html lang>` is the site language token. Document language stays on the content.
- A shallow clone omits git modification dates. Pages checkout asks for full history.
- README uses live Maven Central badges and `<version>` in the library coordinate and plugin snippet.
  `check` no longer runs `checkReadmeVersion`.
- HTML, Markdown, and AsciiDoc parse with `XmlParser.parseHtmlFragment`.
  A fragment is wrapped in a `div`. A single `html` document stays that `html` root.
  Citeproc HTML parse failures record `MalformedXml` and leave the cite or list empty.
- Decode `_terms.xml` and entity-list catalogs with `decodeCatalogOrThrow` and `decodeOrThrow`.
  Optional XML attributes use `getNonEmpty`.
- Pages `deploy` runs after a successful `build` when the optional `test` job is skipped.
- Pages deploys use the reusable `publish-pages.yml` composite workflow on `master`.
  `.podval/composites.yml` includeBuilds `opentorah` so `opentorah-core` substitutes from that checkout.
- Pushing a `v*` tag no longer starts Maven Central publication.
  `publish.yaml` (`workflow_dispatch` on `master`) is the publishing entry.
- Task-list checkboxes write `readonly="readonly"`.
  An unchecked box drops `checked` with `remove`.
  Figure captions drop `title` with `remove`.
  Wiki-embed marks drop `data-wiki-embed` with `remove`.
  A Markdown image size with an empty alt drops `alt` with `remove`.
- Pretty-print formats TEI and DocBook that use `xml:space="preserve"`.
  Consecutive spaces, newlines, and tabs in that subtree stay.
- Markdown processing turns FlexMark's literal `&nbsp;` into U+00A0 outside `code` and `pre`.
  Task lists no longer publish `&nbsp;` or `&amp;nbsp;`.
  Entity-shaped code spans stay the characters the author wrote.
- An internal URL percent-encodes each path segment when it is written.
  Space is `%20`, `?` is `%3F`, `#` is `%23`, and `%` is `%25`.
  Controls and the characters `"`, `<`, `>`, `\`, backtick, `{`, `}`, `|`, and `^` are encoded too.
  A `#fragment` stays raw.
  Letters, digits, `-._~`, sub-delimiters, `@`, and non-ASCII characters stay raw.
  The written path (`Path.toString`, `Path.publicPath`) is unchanged.
  The sitemap omits an alias refresh page and HTML under `/assets/`.
  The Cloudflare Worker matches an alias prefix after decoding each segment of the request path once.
- chore: dependency updates
- Apply plugin id `org.podval.tools.scala` 2.5.0.
- Pin org.podval.tools.scalajs 2.5.0.
- Task-list checkboxes no longer write the no-op `readonly` attribute. CDN links for Cytoscape, Font Awesome, highlight.js, and MathJax come from cdnjs only, since `preferCloudFlare` was always on. `AwtUtil.parseColor` reads `rgb()` and `oklab()`, the forms a computed style has. A tree index without a selector label has no empty `<li><em>`. `main` is no longer set to `display: block`.

## [0.13.0] - 2026-12-13

- AsciiDoc emphasis around a link keeps its marks.
  A `_` inside the link is not the closer, and a following span or bare link stays outside.
- A Markdown link or HTML `<a href>` whose path ends in `.md` or `.markdown` is that source file; `%20` is a space; `./`
  and `../` are relative to the file that contains the link; a bare name that is not in that folder or at the site root
  is the shortest source path.
- Body type falls back through DejaVu Serif, Liberation Serif, Georgia, and Times New Roman to `serif`.
  A missing webfont no longer continues into the system sans stack.
- A Markdown `query` fence is published as the pages that match.
  `/search` understands phrases, `OR`, exclusion, and `tag`, `path`, `file`, `task`, `task-todo`, and `task-done`.
  A `tasks` fence publishes the matching checkboxes for `done`, `not done`, `sort by due`, and `sort by priority`.
  An unknown instruction stays code and is an unknown query error.
- Pretty-print leaves a Unicode box-drawing table as written, and a Kramdown block IAL on its own line.
  A Markdown task item stays on one physical line.
  A sentence that starts with a wiki link starts on its own line.
  A lowercase letter and a period ends a sentence (`82 g.`).
  An initial (`Jonas E. Smith`) does not.
  `л.` and `«л. 72»` are not sentence ends.
  An HTML `<a>` anchor is one atom, including the label.
- A TEI `store` or `collection` `@alias` is one file name.
  A slash, `.`, `..`, or a dotted suffix such as `col.v2` is `file name: alias '…' is not a file name`.
  The collection still publishes, and no prefix is installed.
  `file.1` stays the whole prefix.
  A blank or whitespace-only `@alias` installs no prefix and records no error.
  The attribute stays in the file as written.
- `paginate-posts` below 1 is a configuration error.
  Omitting the key still turns paging off.
- A pull-request build uses `GITHUB_HEAD_REF` for the GitHub icon when HEAD is detached.
- Obsidian inline footnotes `^[…]` are footnotes.
  They number in source order with `[^id]`.
  A block id is only `[A-Za-z0-9-]+`.
- Obsidian `|WIDTH` and `|WIDTHxHEIGHT` in a Markdown image alt set `img` `width` and `height`, including on a linked
  image.
  `![250](url)` stays alt text.
  `|0` and `|320x0` stay in the alt.
- HTML conversion leaves an `xi:include` in the tree.
  Store membership is `<file>` text.
  The publisher does not expand XInclude.
- A well-formed store or entity-lists file that the codec rejects is a `malformed XML` page error.
  Generation continues instead of the build throwing on that file.
- A bad `ref` / `plural` pair is `IndexLabel.Rejected`.
  The `bad label` error is unchanged, and an entity-list title stays the authored title.
  A match on `IndexLabel` must name `Rejected`.
- `FileName` is only `FileName(stem)`.
  The constructor is private.
- `direction` and `scriptFamily` follow the authored language token.
  `he_IL` is left-to-right, and catalog `he` is right-to-left.
  `LanguageCode.direction(String)` and `LanguageCode.scriptFamily(String)` are gone.
- The alias Worker 301s an alias's own index to its directory.
  `/name` and `/name/index.html` go to `/name/`.
  A short alias such as `/niab57` goes to the long directory.
  A nested `index.html` under that same prefix stays the written file, and so does its canonical URL.
  A request that is already the public URL is not redirected.
  Other pages still 301 to the written `.html` file.
- Canonical URLs and sitemap locations drop a trailing `index.html` when that directory will not redirect.
  `/index.html` is `/`, and `/notes/index.html` is `/notes/`.
  A file such as `archive-index.html` is unchanged.
  In-page links and Atom ids stay on the written path.
- MathJax loads on every HTML page.
  There is no `math` flag in `_site_config.yml` or in front matter.
  A `math` key in `_site_config.yml` is an unknown key.
  A `math` key left in front matter is kept as an extra key.
  `$...$` is inline math.

## [0.12.0] - 2026-12-04

- `domain` replaces `url`.
  It is a hostname.
  Public links are `https`.
  Existing site configs break.
- `pretty-print` keeps walking a directory after it skips a file.
  A bad sidecar no longer leaves the later notes unchanged.
- The alias Worker deploy copies `language-codes.js` with `rewrite.js`.

## [0.11.0] - 2026-12-02

- A two-letter filename suffix is a translation only for a known language code (`en`, `ru`, `pl`, `fr`, `de`, `lt`, `he`,
  `la`, `sv`, `yi`).
  Any other pair stays part of the stem.
  Prev/next skip translations in every directory, and a translation keeps the original's neighbors.
- A store membership cycle is an error, including a store that lists its own index.
  The build fails, and the tree walks stop on re-entry.
  With `treatErrorsAsWarnings`, the site still publishes `/errors.html` and a truncated tree.
- A same-year range whose later month is before the earlier month is undated, with the same-year label.
  An inverted day in the same month is undated the same way.
- Pin xml 0.9.1.
- chore: Playwright 1.65.2.
- A store `<file>` is a file name.
  Inside `<by>`, the directory is the selector, unless the store directory already ends with that selector.
- Store membership is only `<file>`.
- A Markdown or AsciiDoc file with the same stem as a store or collection is that page's prose, above the list, and its
  title replaces the heading.
  A relative asset or link in that prose is resolved from the published page.
  Sidecar `lang`, `author`, and `tags` do not apply to the store page.
- A markup note under a store uses the ordinary page header.
  Stores, collections, entity lists, entities, and TEI documents keep the catalog header.
- A gap reason, an unclear certainty or reason, a hand note, and a date table use the site language when the document
  language differs.
  A glossary or citation tip uses the defining page's language when that differs from the page that shows it.
- A footnote hover uses the note's language.
  A note without one uses the site language when the document language differs.
  A Russian note on a Hebrew page keeps its period at the end of the line.
- The first line in a document-header cell lines up with its label.
  The paragraph margin stays between the paragraphs.
- The table of contents heading follows the site language.
  A Russian site says «Оглавление».
- `serve()` leaves a published `.xml` file as that file.
  A store path does not turn it into the HTML page.
- A footnote is its own bidirectional paragraph.
  Hebrew in one note does not move the next note's number.
- In a collection index, more than one language is listed on separate lines.
  One language stays on one line.
  The language column is only as wide as the longest name.
- On a person, place, or org page, a line under the name spellings separates them from the biography and the links.
  A page that is only spellings has no line.
- TEI `rend="upside-down"` turns that element upside down.
- TEI `rend="center"` centers that element on its line.
- A letter written against a TEI abbreviation stays against it.
  The page does not break `choice` onto its own lines.
- TEI `rend="rule-above"` draws a horizontal line above that element.

## [0.10.0] - 2026-11-28

- A failed generate leaves the previous target directory in place.
  The new tree replaces it only after every page, including PDFs, has been written.
- The facsimile viewer does not request every scan JPEG when the page opens.
- A malformed `_site_config.yml` names the publisher version that rejected it.
- `attribution.url` is a site address in the same form as `url`.
  The copied citation and the stamped TEI `authority` pointer use that string as written.
- The copied citation names the edition with the site URL and the attribution party with its site address.
  The page URL stays the address of the cited page.
  The Highwire publisher tag stays the two names, without those URLs.
- There is no site footer.
  `author` is still the page author and the Atom author name when a page sets none.
  `email` is still the Atom author email.
  `attribution` is still the copied citation and the stamped TEI `authority`.
  `license` is still the head link, the copied citation, and the stamped TEI `availability`.
  A site that wants those lines visible puts them on its entrance page.
- A page that copies a citation also emits Highwire `citation_*` tags.
  A TEI document is item type `document` and keeps the archive path.
  A name page and a note are web pages and do not, including a note that has a YAML `date`.
  On those pages `meta name="author"` and the JSON-LD author are that same list, and both are omitted when it is empty.
- A name page and a site note copy a citation with the same button.
  The sentence is the title, the canonical URL, and, when set, the license name and the attribution party.
  A note adds the YAML author when the file has one.
  Neither copies an archive path.
  Posts, collection documents, indexes, and the configured home page stay without the button.
  `citation: false` turns it off on a note.
- A TEI document's copied citation names the translator after the transcriber and before the credit.
  The source link shows the GitHub icon, keeps the blob URL, and uses the same tooltip as its accessible name.
- `attribution` (`name`, `url`) is the party to credit.
  It is independent of `license`.
  The copied citation and the stamped TEI `authority` use it when `license` is absent.
  `license.holder` and `license.holder-link` are removed.
- A site file `assets/css/theme.css` is linked after `style.css` when the scan published it; a missing file is not
  requested.
- Absorbed authored prose (year, store indexes, map, entity lists, one-list catalog prose) now contributes backlinks,
  transclusion edges, categories, and tags.
  Generated index links still do not.
  Inline front matter does not become chips or graph node tags.
  A `takeAuthored` store or entity-lists file does not newly count front matter.
- Pin xml 0.9.0.
- Page breaks with no transcription between them, including a gap `fw`, are one interface-direction block.
  A break inside a line stays in the line.
- Editorial document-header rows inherit the store header.
  Unmarked Кто and Кому keep the document language when the name is in that script.
  A name in another script inherits the store header.
  A discarded wrapper keeps its own `lang` and `dir`.
- Document language stays on `text`, not on `div.page-body`.
  TEI footnote lists use the interface language.
  A note with `xml:lang` keeps `lang` and `dir` on its body.
- A bad `ref` and `plural="yes"` on a store or an `entityLists` catalog is a `bad label` error (`/errors.html#bad-label`).
  The messages are `plural without ref`, `ref without plural`, `ref with names`, and `Unknown term: …`.
  Scanning continues, and the lexicon name is not used.
  An authored name is kept, and so is an `entityLists` `<title>`.
  A known term that has no plural in the site language still stops generation (`No plural for term …`).
- fix: crash is a null description in AsciiDoc description list during pretty-printing.

## [0.9.0] - 2026-10-22

- Fenced mermaid diagrams render with Pele 1.8.0 and take their colors from the site tokens.
- A gear row is on every page when the site uses it, and on none otherwise, and `apparatus` is no longer a config key.
- The expansions checkbox hides a regularization (`choice`/`reg`) the same way it hides an expansion.
  Print and PDF still show it.
- The gear groups term definitions and expansions under an In the text heading, and the marked apparatus choice is
  labeled Marked.
- The collection count line uses the cardinal of `document` (`Document: 1.`, `Документа 22.`, `Документов 11.`).
  The graph status keeps `{n}`, `{e}`, `{nodes}`, and `{edges}` and picks the node and edge forms in the browser.
  A missing form uses the one form and warns.
- One terms catalog replaces `Selector.xml` and `Messages.xml`.
  Built-in axes are `document`, `name`, and `note`.
  A site `_terms.xml` adds axes.
  `ref` and `plural="yes"` on a store or an `entityLists` catalog name it from the lexicon plural.
  The heading is that plural in sentence case.
  An authored name stays as written.
  Pin xml 0.7.0.
- The tree index is titled Tree, or «Дерево» when `lang` is Russian.
  It no longer uses the root store’s `by/@selector` plural.
- The place map is `/map.html`, with leaf alias `/map`, when any place has a `geo`.
  It is not drawn on the place list.
  The list does not link to it.
- A markup file at a name-list path, or at `map`, is rendered above that generated page.
  An `h1` or front-matter title replaces that page's heading.
  The catalog TOC stays the list `<head>`.
  A catalog with one non-empty list takes the file on the catalog page and still does not publish `{n}.html`.
- A file named `{root}-collections` or `{root}-index` is rendered above that generated list, as `{root}-years` already
  is.
  A title in the file replaces the page title.
- The flat index is titled Collections, or «Коллекции» when `lang` is Russian.
- One root store does not install `/collections` or `/years`.
  That store stays off the path text of its descendants.
- The collection count line states how many documents there are.
  Missing photographs, split into empty leaves and leaves with text, and the scanned leaves of a document that has no
  transcription, stay on that line.
  Each non-zero leaf count opens one link per leaf.
  A zero count is left off.
- The page-break icon and folio label stay on one line.
  If they do not fit at the end of a line, both move to the next line.
- A Markdown `<date>` with `@when`, `@from`, `@to`, `@notBefore`, or `@notAfter` gets the same calendar hover as a TEI
  date.
  The words on the page stay as written.
  A `<date>` in code stays as written.
  A hover tip inside a heading is not part of the section id or the table-of-contents title.

## [0.8.0] - 2026-10-15

- Pin xml 0.6.0.
- A name-list page heading is the list title.
  The `name` selector word and the axis line (`имя:`) are not shown.
- A `{base}+reg` file is a regularized reading of `{base}`, not a language.
  It keeps the same `xml:lang`, is not a collection row, and is left out of prev/next and search.
  It shares the original's facsimile.
  The original's header links `[reg]`.
- A `{base}-{xx}` suffix and a site-root language directory (`en/notes/about.md`) are two readings of one page.
  The header links them by autonym, both ways, including outside a collection.
  The collection Язык cell stays the code.
  `html lang` is `text/@xml:lang`, then the suffix, then that directory, then front matter, then the site language.
  Disagreeing signals on the file are one `Wrong language` error.
  A cluster emits `hreflang` for every member, including itself, and `x-default` for the unsuffixed page.
  Canonical stays the page itself.
  There is no redirect.
- Generated chrome follows the site language in `_site_config.yml`.
  English is the fallback.
  The gear, the collection table, and the search page use that language.
  Scripts read the sentence from the page.
- The gear checkbox that shows abbreviation expansions also shows corrections in the text.
  Off, the correction is a hover tip and the source word keeps its underline.
  Print and PDF still show the correction.
- Search keeps a `break="no"` line-break hyphen and stores the joined spelling as the next word.
  The joined spelling is letters and numbers only, so punctuation stays on the hyphenated word.
  Consecutive `break="no"` hyphens are one word.
  An ordinary hyphen, a hyphen before a normal line break, and a maqaf are not joined.
- `dir`, alignment, and `data-interface-lang` follow the site language.
  When the document language and the site language differ, chrome uses the interface language and the page body uses the
  document language.
  A content `xml:lang` is copied to HTML `lang`.
  `<code lang>` stays the highlight language.
  A citeproc locale that is missing falls back to `en-US`.
- A page break shows the images icon and the leaf name.
  The name is smaller than the transcription.
  Hovering a scan shows the leaf name and «Факсимиле.».
  A missing photograph keeps its own line, with that icon faded, the leaf name, and «Нет фотографии.».
  The line is not a link.
  Hovering it shows the same sentence.
  An empty leaf still adds «Пустая.».
- Markdown `@key` inside inline code or a fenced block stays as written.
  A citation in the surrounding prose is unchanged.
- A collection index states how many documents there are, how many have a transcription, and how many have a scan.
  A missing photograph, split into empty leaves and leaves with text, and the scanned leaves of a document that has no
  transcription, are counts above the table.
  Each non-zero count opens a list of links.
  A zero count is left off.
- A missing photograph is a line in the transcription: the leaf name, then «Нет фотографии.».
  An empty leaf adds «Пустая.».
  The line is not a link.
  While the facsimile pane is open, that line hides the scan and shows «Нет фотографии.».
- A place list draws a map of places that have a coordinate.
  The area of a circle is the number of cases that name the place.
  A place with a coordinate and no such case is a ring.
  A place far from the others stays in the table.
  The coordinate is TEI `geo`: latitude, then longitude.
  Rivers and the coast come from `_place-map-base.txt` at the site root.
  Without that file, the map has no such lines.
- A file at the year page's path is rendered above the generated list.
  The page title stays the year-page title when that file has none.
- A link to a generated page keeps its fragment.
  The page has no authored ids to check the fragment against.
  The year index keeps such a fragment when a file is rendered above the list.
  Those ids are on the list.
  A fragment that an authored page does not contain is still left off.
- Markdown pretty-print leaves a table as written, including one that shares a paragraph with the text above it.
  A hard break in a blockquote keeps that quote's marker.
- A facsimile page with no transcribed text stays in the side-by-side pane.
  While the pane is open, that page is a screen tall, so scrolling reaches its scan.
  A missing photo does not grow.
- Archive paths use `/`, in the spelling of the document breadcrumb.
  That spelling is the backlink group, the flat index, search hits, the year index, the citation, and published
  `sourceDesc`.
  A backlink group stays one link to the collection.
- The current step on the path is the same weight as the steps before it.
- Entity lists sort by the heading, the first name element, in the site language.
  The same heading keeps file-id order.
- `@stable="true"` on a `person`, `place`, or `org` keeps that file's id when the heading differs.
  That file is left off the misnamed-entity report.
- TEI `cell/@rows` greater than 1 becomes HTML `rowspan` of the same integer.
  `rows="1"`, `rows="0"`, and a non-numeric value do not set `rowspan`.
- TEI `unclear` with `@cert` or `@reason` shows that text in a hover tip.
  `@cert` is lowercased onto `data-cert`.
  `medium` and `low` gain a dotted underline.
  `unknown` gains a dashed outline.
  `high` keeps the highlight only.
  Print hides the tip.
  The Errors page still lists every `unclear`, and the line names the cert and the reason when they are present.
  A `@hand` on that reading keeps its own tip inside the unclear tip.
- A link that contains a facsimile page break is split around that icon.
  Both halves keep the link.
  The icon stays between them.
  A name without `@ref` is not split.
  `id` and `xml:id` stay on the first half.
  Both halves are listed on the entity page.

## [0.7.0] - 2026-10-13

- A site with one root store leaves that store off the path of its descendants.
  A collection document with no title keeps its number on that path, not on a separate line.
- Each TEI document is also published as XML beside the HTML, with a generated header (publication, source, language,
  calendar, revision).
  The document header links to that file.
- A TEI document's breadcrumb line has the TEI link, a GitHub link, and a Cite button that copies the citation.
  Those three have tooltips.
  The citation is not shown.
  The copied text names the build's HEAD commit as `Git hash` and includes the file URL.
  Other authored pages link to the file on GitHub when `origin` is a GitHub repository.
  There is no `repository` config key.
- On a wide window the transcription shows the current scan to the right of the text.
  The text column stays the same width.
  The gear item "Show the facsimile beside the text" hides it.
  It is on unless the reader turns it off.
  A page-break icon selects that scan while the pane is open.
  It opens the viewer when the pane is closed.
  The header facsimile icon always opens the viewer.
  Print and PDF do not include the pane.
- The year index is a closed outline: a year line with a count, then a month line with a count.
  A day line appears when three or more documents share that exact day.
  Undated documents are grouped by archive.
  A same-year range that crosses months is listed under each of those months.
- The `/search` alias rewrites `/search` and `/search.html` to the search page, and leaves `/search.json` as the index
  file.
- Opt-in search is off unless `search.enabled` is set.
  It writes `/search.json` over the diplomatic text and puts a search form in the header.
  The header field carries a magnifying-glass button.
  The search page does not describe stemming or server search.
  Dates are not converted between calendars, and there is no 4 MB size limit.
- The generator writes `{root}-years.html` for each root TEI store that has original documents, and `/years` when there
  is exactly one such root.
  The row date is the source-calendar label and is not a calendar conversion.
- `TeiDate.filingYears` buckets a date by the years written on its attributes and does not convert calendars.
- A TEI abbreviation expansion is italic inside roman parentheses.
  The gear can hide it.
  The abbreviation then keeps a dotted underline, or its titlo, and the expansion is a hover tip.
  Print always shows the expansion.
- An AsciiDoc deletion is struck through.
  Parentheses stay the abbreviation mark.
- A TEI document header has a Перевод line from `editor` with `role="translator"`.

## [0.6.0] - 2026-10-08

- Every in-page jump lands below the site header.
  A footnote and the mark it points at clear it the same way a section does.
- A collection column title stays in its row, and sticks just under the site header when the page scrolls.
  The title bar covers a date or a name scrolling under it.
- The gear menu no longer wraps Additions, Deletions, and Sources in the apparatus marks.
- A document-header line is omitted when its value has no text.
- A generated table of contents is a sticky rail beside the text when the window is at least 1100px wide.
  On a narrower window it stays at the top.
  An in-page jump lands below the site header.
- Source footnote numbers stay the text color and roman.
  Encoder footnote numbers are italic and violet.
  Danger red stays for a missing name, an unresolved citation, and a deletion.
- The gear menu groups color scheme, reading, and apparatus.
  A rule sits only between groups.
  Apparatus order is Additions, Deletions, then Sources.
  Distinct is labeled with the marks: `[Distinct]`, `(Distinct)`, `<Distinct>`.
- The feed icon sits at the end of the description.
  The license is the line under that.
- The site header stays on screen.
  Collection column titles clear it.
- An archive path is one line of short names.
  The current node keeps its long title.
  A document axis does not add a trailing label.
- A collection index scrolls sideways on a narrow screen instead of squeezing its columns.
  Part titles are section dividers.
- A name in the text uses the text color and a light underline, and the link color on hover.
- do not break a prose sentence on a title, an initial, a dotted abbreviation, or a following parenthetical label
- The footer drops its heading, lines the description up with the other columns, and shows the feed as an icon.
- Breaking config: scalar `license` and top-level `license-link` are gone.
  `license` is a nested record (`name`, `link`, `holder`, `holder-link`).
- fix: do not break up AsciiDoc macros when pretty-printing

## [0.5.0] - 2026-10-08

- The gear menu sets the color scheme: System, Light, or Dark.
  Nothing saved, and System, follow the operating system.
  Light and Dark stay as chosen.
  The choice is stored in the browser and applied before paint.
  Dark overrides the CSS tokens.
  Print and PDF stay on the light palette.
  Highlight.js, Mermaid, and the page graph follow the resolved scheme.
- CSS is split into tokens, base, chrome, prose, TEI, and print.
  The facsimile column is a separate sheet on the viewer page.
  TEI styles stay on every page because transclusion copies those elements into the host.
  Page chrome is `article.page` / `page-header` / `page-body`.
  Microformats and schema.org microdata are gone; JSON-LD stays.
  The header is a flex bar with grouped links and a menu button.
- fix: MathJax delimiter;
- TEI `correspAction type="received"` supplies the addressee.
  `persName role="addressee"` still does when no action is `received`.
- TEI `note place="foot"` is a source-footnote series, separate from `place="end"`.
- A TEI entity-list heading may be `head` or `title`.
  It is written as `head`.
- An endnote in `teiHeader` is not an article footnote.
  A `note` on the header date, abstract, or addressee is a footnote on that header cell.
- Pin xml 0.5.0.
- A TEI titlo (`abbr[rend~="titlo"]`) is an overline.
  `abbr` and `expan` cling in the authored TEI writer.
- TEI `@hand="#id"` copies that `handNote` text into a hover tip and `@medium` (`pencil` or `ink`) onto `data-medium`.
  An unresolved pointer is one page error (`/errors.html#unresolved-hand`) and the element stays unwrapped.
- An empty TEI `gap` with a non-empty `@reason` shows one `[…]` mark.
  The lost and illegible bracket rules are gone, so they do not append a second mark.
- Backlink rows open the first mention in the document text.
  A mention that exists only in `teiHeader` leaves the row on the document.
- feat: prose formatting: `--pretty-print` and `prettyPrintSite` also reflow Markdown and AsciiDoc.
  `--width=N` defaults to 120.
  `--width=0` does not wrap.
  `--sentence-per-line` defaults to true.
  `bin/pretty-print` formats those files without a site.
  File extensions come from the `Markup` instances.
- cleanup: removed JS interpolator;
- chore: dependency updates;
- cleanup: YAML parsing;

## [0.4.0] - 2026-09-24

- `categories` are wiki links to authored pages (`[[Books]]`, `[[Books|label]]`, or a bare name).
  The hub keeps its prose and lists the pages that name it, by title.
  A missing hub is an unresolved link and does not abort generation.
  `![[Note.base]]` and `![[Note.base#View]]` are omitted.
  No synthetic category pages.
- Pin xml 0.4.0.
- `check-links` (default off) requests author-written `http` and `https` URLs and lists failures on the Errors page.
- permalinks cleanup;
- TEI `note/@n` and DocBook `footnote/@label`, when non-blank, are the footnote marker.
  Series order and fragment ids are unchanged.
  The same marker may be used more than once.
- `--pretty-print` and Gradle `prettyPrintSite` rewrite authored TEI and DocBook in place.
  `generateSite` and `serveSite` pass `--pretty-print=false`.
  Unchanged files are not opened for write.
- TEI and DocBook writer configs self-close empty elements.
  Published HTML stays on `HtmlXmlWriterConfig`.

## [0.3.0] - 2026-09-23

- `<date>` accepts `@from`, `@to`, `@notBefore`, and `@notAfter`.
- The hover table's columns match the ends present.
  Uncertainty headers are `Not before` and `Not after`.
- `..` in a temporal attribute is `InvalidDate`.
- Attribute numbers stay in the source calendar (`@calendar="#julian"` or `tei-default-calendar`), not
  Gregorian-normalized.
- Minima chrome and `MarkupPage` wrap are `Xml.Element` via `org.podval.xml.dsl` (inspired by ZIO Blocks HTML).
  Drop wrap-time `.toHtml` and `zio-blocks-html`.
  Pin xml 0.3.0.
- Table-cell footnotes are a per-table lowercase letter series (`a`, `b`, …, `z`, `aa`) with the list under that table (`div.table-with-notes`).
  Markdown still defines those bodies at file end; the published page moves them.
  AsciiDoc `footnote:[…]` stays at the call site.
  Collector `collection-index` and `document-header` stay in the page arabic series.
- A footnote inside another footnote is one level of letters `a`, `b` at the end of the parent note.
  There is no nested hover tip: the outer tooltip shows inner letter markers, not a nested list.
  TEI `note place="end"` inside another `place="end"` does this.
  Markdown and AsciiDoc only if the processor emits an inner stub.
- fix: footnote harvest no longer throws on a marker that lives only inside another note (`Map.apply`).
  Repeated markers emit one body.
  Unknown, orphan, scope-conflict, nesting, and cycle cases are Errors-page kinds.
- Fixture `mermaid.md`: generated HTML keeps the Mermaid module script (newlines, no `&lt;` / `&amp;`).
- xml 0.2.0: HTML `<script>` / `<style>` are raw-text (no wrap, no `&lt;` / `&amp;`).
  Cytoscape module import is multiline; drop the head-JS `<` / `&&` / `//` constraint.
- Opt-in site graph: `graph.enabled` writes `/graph.json` and `/graph.html` (Cytoscape on that page only;
  pan/zoom/click-to-open).
- fix: graph init is `/assets/js/graph.js`, not inline, so HTML escaping of `<` / `&&` cannot empty the canvas.
- Markdown `![[note]]` / `![[note#heading]]` / `![[note#^block]]` transclude authored pages (boxed embed; Settings
  **Seamless transclusions**).
  Missing fragments error; transclusion loops are reported.
  Media `![[file]]` is unchanged.
- Errors page: TOC of kinds when more than one kind is present.
- `entityLists`: members are site-wide (kind + role); catalog with 2+ non-empty lists is TOC only; one list is that
  list; several catalogs are independent.
  Dropped synthetic `/name.html` and the `name`→`names` inbound remap; catalog directory is an identity Worker prefix.
- TEI names without `@ref`, `unclear`, and misnamed entity files are page errors on first parse (Errors page).
  No `/report` harvest, pages, or inbound Worker prefixes.
  Entity-file name elements are not `name without @ref`.
  Each kind on `/errors.html` has a fragment id (`#no-ref`, `#unclear`, …).
- fix: `deploy-alias-worker` copies Worker JS from `publisher/` (empty Gradle root).

## [0.2.0] - 2026-09-16

- Empty Gradle root with sibling `publisher/` (library) and `plugin/` subprojects.
  Maven coordinates unchanged.
  Dogfood: `pluginManagement { includeBuild }` for the plugin id plus settings-body `includeBuild` of the same directory
  for the library child.
- Podval Gradle convention plugins.
- Gradle plugin `org.podval.tools.site-publisher`: `generateSite` / `serveSite` as `JavaExec` on a detached
  `sitePublisher` configuration (Java subproject; publisher stays off the Gradle daemon).
  Dogfood with `pluginManagement { includeBuild }`, not `mavenLocal()`.
  README **Gradle plugin**; design note subsection.
- Backlinks from TEI collections group under the collection path header; snippet text skips `*-tip` subtrees.
- Report harvest: names without `@ref`, TEI `unclear`, entity file id vs underscored main name.
- Inbound `/name` (all entities) and `/name/{id}`; `/report` routes.
  Worker table includes those prefixes.
- Opt-in named windows (`named-windows`): four collector `window.name`s; default off.
- Facsimile viewer: photos scroll in a viewport-filling pane under the header (not a 1060×1586 `resize: both` box).
- Entity page `<h1>` / `<title>` use the first TEI name, not the file name.
- TEI `gap@reason` gets a hover tip (`span.gap-ref` / `span.gap-tip`), same family as date tips.

## [0.1.0] - 2026-09-10

- First Maven Central publication (`org.podval.tools:org.podval.tools.publisher`).
- CLI: `--serve`; default `--log-level` is `INFO` (was `DEBUG`).
- Playwright Chromium cache: `PLAYWRIGHT_BROWSERS_PATH` or `~/.gradle/ms-playwright` (`$GRADLE_USER_HOME/ms-playwright`
  from Gradle).
- GitHub `generate` action resolves the published JAR from Maven Central (does not compile the action checkout); caches
  Playwright browsers.
- README: Maven coordinates, dogfooding `includeBuild`; Gradle plugin plan in `gradle-plugin-plan.md` (not implemented).
- fix: empty-href store/collection scan lists the directory (nested TEI documents were dropped as `NotInStore`)
- TEI `date/@when` (and `..` ranges) get Julian/Gregorian/Jewish hover tables via `org.opentorah:opentorah-core`; site
  config `tei-default-calendar` (`julian`/`gregorian`, default gregorian)
- xml: 0.1.0
- Store index titles use `Selector.pluralOrNames` (singular when there is no plural).
- `Selector.xml` lives here (`page.Selectors`); xml `By(name)` needs that catalog in scope.
- xml: `Named` is `HasNames`
- Stop pre-escaping text into the XML tree (`Feed`, malformed markup).
  Atom `content`/`summary` HTML is CDATA so undeclared `&nbsp;` stays well-formed.
- use `org.podval.store.Selector` for collector `by/@selector` labels; drop the publisher copy of the type and
  `Selector.xml`
- xml: TagSoup is `compileOnly` in the library; declare it here for HTML parse.
  HTML parse now uses jsoup 1.24.1.
- xml: extracted to https://github.com/dubinsky/xml (`org.podval:org.podval.xml`); optional `includeBuild` of sibling
  `../xml`
- xml: folded `Pure` into `Stores` (`storesPure` → `stores`, `Stores.With`)
- xml: `org.podval.store` and `org.podval.metadata` (from OpenTorah `core`); store walks and `HasName.bind` are
  synchronous
- xml: `loadCatalog(this, codec)` derives `Foo.xml` / `<Foo>` from the caller's class; `XmlDecode` holds the hand-codec
  helpers
- xml: ignore comments, PIs, and text outside the document element (catalog files with a prologue comment)
- xml: `XmlCodec.decodeCatalog` / `XmlParser.parseCatalog` load a named wrapper and decode each child (Selector catalog
  uses it)
- xml: `XmlParser` loads from URL, file, and classpath; `xi:include` is not expanded (store `xi:include` stays a page
  ref)
- xml: `XmlParserSax` accepts `InputSource` / stream / reader (HTML `parseHtml` from URL or file)
- xml: Gradle subproject `org.podval.xml` with a Schema-derived document binder (`XmlCodec`) over any `XmlAst`
  (unwrapped sequences, leaf-record attributes, `Xml.Element` identity)
- xml: removed `RawXml` / `WithRawXml` / `XmlNode` / `XmlExtras`; leftover parent content is an error
- xml: `XmlCodec` lives in `org.podval.xml`; Selector, collection parts, and entity-lists decode with it
- xml: `XmlTag` binds a field from the element name; `EntityList` uses `kind: EntityKind`
- xml: drop unused `Entity` / `EntityName` / `EntityReference` codecs; collection `part` titles are `Xml.Element`

## [0.0.1] - 2026-

- chore: initial check-in
