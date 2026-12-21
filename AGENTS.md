# Site Publisher Agent Guidelines

## Documentation

Design (pipeline, IR, why) goes in the Obsidian note `dub.podval.org/notes/Publishing/Site Publisher.md` under
**Design**, with a per-feature subsection when a feature has IR or non-obvious architecture.

User documentation (how to run the generator; syntax of each construct in each markup) stays in this repo’s
`README.adoc`.

Some overlap is expected (IR HTML shape in the note vs HTML/author syntax in the README).
Do not put design essays in the README or author syntax in the Design section.

## When working on the code

- Prefer making changes that keep the core small and plugin-free.
- Do not point tests at a real site.
- This repo's gate is `./gradlew check`.
  It runs the tests and `checkReadmeVersion`.
- A change to publisher code is not done until each checked-out site has run the gate in that site's `AGENTS.md`.
  The checkouts are listed under Local checkouts.
  Skip a directory that is not checked out.
- Publisher tests are `:org.podval.tools.publisher:test`.
  The project directory is `publisher/`.
  A root `--tests` filter also selects the plugin project and reports that no tests match.
- A publisher `:test` `EOFException` while reading previous failed classes comes from a corrupt
  `publisher/build/test-results/test/binary/results-generic.bin`.
  Delete that `test-results/test` directory and rerun.
  That is not a test failure.

## Where Gradle runs

Run `./gradlew` from the checkout of this repository that sits next to the `xml`, `podval-gradle`, and `opentorah`
checkouts.
`settings.gradle` includeBuilds `../podval-gradle` unless `podvalGradleDir` is set.
The composite manifest includeBuilds `../xml` and `opentorah` from this checkout's directory when those checkouts
are present (`xmlDir`, `opentorahDir`).
A checkout that is not next to those directories tests a different classpath.

## Local checkouts

`./gradlew run --args="<source>"` generates a site.
`--serve` generates and leaves the HTTP server running.

- `/home/dub/Podval/dub.podval.org` — https://dub.podval.org
- `/home/dub/Podval/www.podval.org` — https://www.podval.org
- `/home/dub/OpenTorah/chumashquestions.org` — https://www.chumashquestions.org
- `/home/dub/OpenTorah/alter-rebbe.org` — https://www.alter-rebbe.org
- `/home/dub/OpenTorah/opentorah.org/docs` — https://www.opentorah.org
- `/home/dub/CognoMath/mathworlds-site` — https://www.mathworlds.org (`cognomath/mathworlds-site`).

CI and site composites includeBuild `origin/master` of `podval-gradle`, `xml`, and `opentorah` when those
checkouts are present.
They do not use the published coordinates for those includes, and they do not use the local sibling checkout.
A library push does not start this CI.
