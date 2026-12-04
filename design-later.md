# Later: the entrance

Deferred.
The source is [opentorah/alter-rebbe.org#3529](https://github.com/opentorah/alter-rebbe.org/issues/3529) and the
entrance saved with it, `Архив раннего Хабада.html`.
The instruction on the issue was to use that page's colors on the other pages.
The palette is already the site theme.
This note is the layout that file also contains, and what a generator can carry of a page that was designed once.

## Decided

The light palette is paper `#f6f1e6`, ink `#1c1916`, muted brown `#5f574d`, navy `#1e3f66`, brick `#8a3d2f`, and field
`#fffdf8`, with the borders in `assets/css/theme.css`.
The dark palette is paper `#1c1916`, ink `#f3eee4`, muted `#b7ae9f`, navy `#9ec0e4`, and brick `#e2a898`.
The page, the header, and the footer are the paper color.
Print uses the light values.

The language switcher, the door grid, and the example-document list in that file are not part of the palette change.

Noto Serif, Noto Serif Hebrew, and Roboto Mono are already the publisher faces.
The mock uses the same faces.
Its titles are weight 600.
The font import is 400 and 700, so a semibold title needs the 600 face added before it will load.

Brick currently shows on quotation marks.
The mock's `01`, `02`, and file numbers are not in the indexes.

## The desk

Discarded.
The page, the header, and the footer stay the paper color.
There is no second ground behind them.

It was looked at on the entrance, a transcription, a case index, an open facsimile, and a notes page.
The letter was the only shape that was not ugly.
On a reading page the paper stopped at the text column, so the page was cropped.
A wider sheet was the same idea with a smaller margin, and it still had no point.
The case index and an open facsimile are already as wide as the window, so a desk does not show there.

## The entrance is written

`entrance.md` is a list of links.
The mock is a way in, and the sentences are the design.

Search comes first, with example queries: Залман, Лиозно, Лопухин, каролины.

Three doors: by archive, by name, by year.
Each door has one sentence saying what the reader gets there.

Eight chosen documents.
A person writes the title, the date in three calendars, the shelfmark, and one related document.
The generator can draw the row.
Choosing the eight, and writing titles such as «Донос, подписанный именем Гирша Давидовича», stays edited text.

The archives are a short code, the full name, and the city, in place of one link.

## Brick on marks the pages already have

Shelfmarks, leaf numbers, and fund codes use the brick and Roboto Mono.
That is the mock's `020` and `059`, on marks the publisher already emits.

## Restraint on every page

Square corners.
Hover is a darker border and a wash of about 4% ink.
Prose stays near 42rem.
The focus ring is the navy.
Selection is `#e4d3b8`, and `#3d4f66` in the dark scheme.
The header search is still a small rounded field with an icon.
These rules belong in the generator.
They are what keep a filled page in the same family as the mock.

## Left in the file

The entrance title, about 4rem and 16 characters wide, stays on that file.
A document title stays inside the publisher scale.
The largest step is 2.5rem.

A RU / EN / עב switcher in the bar stays out.
It would promise three languages of the corpus.
A translation link already appears where a sibling exists.
Doors are `language-later.md`.

The document row does not replace case tables.
Those tables hold counts and scan status across the leaves.
The row is for a short list that a person curates.

A sticky bar with a blur is not a separate change.
The publisher header is already sticky.
Blur on solid paper does nothing visible.

## A page, and a generator of pages

Grok Build can make a beautiful page.
The issue file is one: one screen, the content written to the layout, and a named point of view (paper, desk, seal,
brick).

Nothing installed is a skill for that look.
`/design` writes an architecture document.
`imagine` makes pictures.
A prompt that only says to make it beautiful produces the kit: a neutral sans, indigo, rounded cards, a soft shadow, and
three feature tiles.

A page like the mock comes from four habits.

One reference page is the spec.
A mood board of several sites is not.

The same prompt names the bans: no rounded cards, no gradient, no hero illustration, no second typeface added for
personality.

The result is looked at.
The entrance, a long transcription, a wide case table, the dark scheme, and print.
CSS written from a description drifts.

One layout is ported at a time.
Tokens first, then the entrance, then a document, then an index.

The generator carries the system: the colors, the serif, the mono, square corners, and where the brick number goes.
It does not carry the choices a person makes once: which eight documents, the sentence under a door, a title set to 16
characters.

A generated site looks like that page when a few layouts were designed once and the curated text is written by hand.
The generator fills those layouts.
It does not design each URL.
Asking it to restyle the site in one pass produces the kit, or a coat of the palette on the old lists.
