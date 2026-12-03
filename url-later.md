# Replace `url` with `domain`

Do this work.
Leave every repository uncommitted and unpushed.
Leave Maven Central alone.

The publisher, the docs below, and six site checkouts change together.
On this machine the site checkouts already composite-build this repo.
Their CI resolves the plugin from Maven Central, so the new configs fail there until a release.
That failure is expected.
Do not publish to clear it.

## Publisher

`_site_config.yml` stores `domain`, the site hostname, such as `www.alter-rebbe.org` or `alter-rebbe.org`.
`attribution.domain` is the same kind of value, and it is optional.
`domain` is required.
The written labels stay, including `www`.
The site is that host's root.
The field has no scheme and no path.

`license.link` stays a full link.
`facsimiles-url` stays a base URL with a scheme.

`url`, `attribution.url`, and `attribution.link` are unknown keys.
There is no compatibility alias.

The value is a hostname, kept as written.
Surrounding space is an error.
A blank value is an error.
So is a scheme, a port, a user, a path, a query, a fragment, or a name with no dot.
Parsing `https://` plus the value must yield that host and nothing else.
The parsed host is lowercase, so the check compares in lowercase.
A non-ASCII name fails, because that host comes back as punycode.

`domain` on the configuration is `domain` on the site.
Remove `Site.uri`.
One builder prefixes `https://` and appends a path that already starts with `/`.
A link to the site itself is `https://` plus the domain plus `/`.

The copied citation prints `domain` in parentheses after the site title, and `attribution.domain` after the party.
Highwire `citation_publisher` stays the two names, without those domains.
The page address in the citation is the canonical URL, the same string as Highwire `citation_public_url`.

These are absolute `https` URLs.
The scheme is `https` even when an old config said `http`.

- The TEI publisher `ptr` is `https://` plus `domain` plus `/`.
  `@target` is a URI.
- The TEI authority `ptr` is `https://` plus `attribution.domain` plus `/`.
- `<link rel="canonical">`, Open Graph `og:url`, JSON-LD `url` and `@id`, and `hreflang`.
- The sitemap `loc`.
- Atom feed links, ids, and `xml:base`.
- The `robots.txt` Sitemap line.
- The mentions JSON href and `url` fields.

A link whose host equals `domain` is a self-link, for `http` and for `https`.
`check-links` skips it.
`mailto:` has no host, so it stays out of that check.
`www.alter-rebbe.org` and `alter-rebbe.org` are different hosts.

Update the tests and `publisher/src/test/site/_site_config.yml`.
A fixture that used `http://fixture.test` stores `fixture.test` and publishes `https://fixture.test`.
Do not point tests at a real site.
Run `./gradlew test`.

## Documentation

Update `README.adoc` so the author syntax matches.

- `[#attribution]` uses `attribution.domain`.
  Its example drops `link`.
- The directories section: the publisher `ptr` is the site link, `authority` is `name` and `domain`, the citation credit
  uses the bare domain, and the canonical URL is `https://` plus `domain` plus the public path.
  Remove the sentence that a `url` with no scheme is left unchanged.
- `[#seo]` lists `domain`.
- `[#external-links]` compares the host to `domain`.
  The unchecked list keeps the license link and the facsimile JPEGs.
- `license.link` and `facsimiles-url` stay as they are.
- Quote blocks, figures, and other uses of the word attribution stay untouched.

Add an entry under `CHANGELOG.md` `[Unreleased]`.
`domain` replaces `url`.
It is a hostname.
Public links are `https`.
Existing site configs break.
Leave the released `0.10.0` bullets as history.

In `/home/dub/Podval/dub.podval.org/notes/Publishing/Site Publisher.md`, section **Site domain** already states this
design.
Remove the two sentences that say generation still reads `url` and the README still says `attribution.link`.
Leave author syntax in the README.

## Site configs

In each file, replace `url` with `domain` and keep only the host.
On alter-rebbe.org, `attribution.url` becomes `attribution.domain`.

- `/home/dub/Podval/dub.podval.org/_site_config.yml` — `dub.podval.org`
- `/home/dub/Podval/www.podval.org/_site_config.yml` — `www.podval.org`
- `/home/dub/OpenTorah/chumashquestions.org/_site_config.yml` — `www.chumashquestions.org`
- `/home/dub/OpenTorah/alter-rebbe.org/_site_config.yml` — `www.alter-rebbe.org`, attribution `www.opentorah.org`
- `/home/dub/OpenTorah/opentorah.org/docs/_site_config.yml` — `www.opentorah.org`
- `/home/dub/CognoMath/mathworlds-site/_site_config.yml` — `www.mathworlds.org`

Podval checkouts include this repo as `../site-publisher`.
OpenTorah and MathWorlds include it as `../../Podval/site-publisher`.
Leave those `settings.gradle` files alone.

When the other edits are done, delete this file.
