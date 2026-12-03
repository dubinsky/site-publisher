# Later: site address and the public URL

Deferred.
One `url` string is doing two jobs, and the jobs may want different forms.
The address next to a name is settled.
The public URL is not.
Do not split them, and do not rewrite the sites, until the public URL is chosen.

## Decided

The address next to the site name, and `attribution.url`, are scheme-less.
No `http://` and no `https://`.
The copied citation writes each one as stored, in parentheses after that name.
The stamped TEI publisher `ptr` and the authority `ptr` use those same strings.
alter-rebbe.org already stores both that way: `www.alter-rebbe.org`, and `www.opentorah.org` for the attribution.

The page URL in the copied citation is the canonical URL.
It belongs with the public URL below.
`license.link` stays a full link.
`facsimiles-url` stays a base URL with a scheme.

## Open

Canonical, Open Graph `og:url`, JSON-LD, `hreflang`, the sitemap `loc`, the Atom feed links and ids, the `robots.txt`
Sitemap line, and the mentions JSON href are `site.uri` plus the path.
`site.uri` is `URI(config.url)`.
A missing scheme is left missing, so a scheme-less `url` publishes `www.alter-rebbe.org/index.html`.
`URI.getHost` is then null.
An absolute `http` or `https` link to that same host is not a self-link, and with `check-links` on it is fetched.
`mailto:` also has a null host.
Both hosts have to be present, or every `mailto:` was reported as a self-link.

A Google Analytics audit says those public URLs must have a scheme, and the scheme must be `https`.

The name and the attribution can stay scheme-less while those public URLs are `https`.
That is two flavours of one site.
How they are stored is open: a second config field, or `https://` prefixed onto the scheme-less address when a public
URL is built.
Sites that already store `http://…` in `url` have not been assigned to either flavour.

## Today

`PageHeader.creditClause` puts `site.uri` next to the site title and `attribution.url` next to the party.
`TeiStamp` puts `config.url` on the publisher `ptr` and `attribution.url` on the authority `ptr`.
`Seo.canonical` is what the page head, the copied page URL, and Highwire `citation_public_url` use.
README still documents `attribution.link`, with a scheme.
The 0.10.0 changelog says `attribution.url` is a site address in the same form as `url`, used as written.
