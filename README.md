# foothill-planner

Plans a Foothill College course schedule from your own record: your Degree Works audit, your transcripts,
Foothill's published schedule and Foothill's transfer-equivalency list. Written in Haskell, with the tests
that pin its behaviour.

- `tabulate/`: the planner, the ingesters and the printable pages. Executables: `ingest`, `plan`, `river`, `roadmap`, `brief`, `viz`.
- `animate/`: renders a layout from `river`/`viz` as video (reanimate). Separate package because reanimate-svg is slow to build.
- `data/`: public inputs only: Foothill schedules, the programme catalogue and the UCSC equivalency list.

## Private inputs

Everything personal stays out of this repository, in `~/Documents/diary/Study/Transcripts`: the transcripts
(`foothill.pesc.xml`, `ucsc.pesc.xml`), the audit and its PDFs, `requirements.json`, `preferences.toml` and
`ucsc-assumptions.toml`. The planner reads the last three from the folder that holds the transcripts. The
tests that use your real record read that folder from `$PLANNER_PRIVATE`, which `mise` sets in
`tabulate/mise.toml`.

## Tests

`cabal test` runs without any private input: a fictional student (Pat Example, `tabulate/test/fixtures/pat`)
drives the end-to-end tests, and the rest use small hand-built cases. Where `$PLANNER_PRIVATE` holds the real
transcripts and audit, about eighty more tests also run against them; where it does not they are skipped.

## Use

```
cd tabulate
mise run test
P=$(mise exec -- cabal list-bin exe:plan)
$P ../data "$PLANNER_PRIVATE/foothill.pesc.xml" "$PLANNER_PRIVATE/ucsc.pesc.xml" --quarters 11 --program engineering
R=$(mise exec -- cabal list-bin exe:roadmap)
$R ../data "$PLANNER_PRIVATE/foothill.pesc.xml" "$PLANNER_PRIVATE/ucsc.pesc.xml" road.pdf
```

The units a quarter come from your record (heaviest quarter that went well in the last five years) unless
`max_units_per_term` is set in `data/preferences.toml`.

Later quarters have no published schedule; the planner assumes Foothill offers what it offered in the same
quarter of an earlier year (see `horizonTermsFor`).

## The programme catalogue

`data/programs/` is the whole Foothill catalogue, one file per programme, and `data/catalog-index.json`
records the index page it came from. No programme is named in source: a programme is a file.

Refresh it from the catalog:

```
cd tabulate
I=$(mise exec -- cabal list-bin exe:ingest)
cd ..
$I catalog --all data                 # every programme the index lists, from catalog.foothill.edu
$I catalog --all data --from PAGES    # the same, replayed from a directory of saved pages
$I catalog --list                     # slug<TAB>title, without writing anything
$I catalog SLUG                       # one programme, into data/programs/SLUG.json
```

The refresh reads <https://catalog.foothill.edu/degrees-certificates/>, takes the programmes from its A-Z
sitemap (the by-type landing pages the same page links are not programmes), and fetches each programme's
page a quarter of a second apart. `--from DIR` reads `DIR/index.html` and `DIR/<slug>.html` instead, so a
refresh can be repeated with no network.

Every programme on the index gets a file, whether or not the parser can read its page:

- `"readable": true` — the page's own course list parsed, **and** the units the parse comes to are exactly
  the total the page declares. Only these have requirements to plan from; `plan --program SLUG` and the
  MCP's `get_requirements` serve these.
- `"readable": false` with a `"reason"` — listed, never dropped. The reason is one of: the page has no
  course-list table; the table held no courses; the parse accounts for only part of the units the page
  declares; or the page declares no unit total at all, so there is nothing to check the parse against. The
  slots the parse did yield are kept in the file, so the gap is visible to whoever closes it.

The page's own declared total is the only check there is on a parse, so a programme it does not vouch for is
flagged rather than half-served. As of the 2026-2027 catalogue that is 122 programmes, 36 readable.
`tabulate/test/fixtures/catalog/index.html` is the index page as saved, and the test suite pins its
programme count, so a catalogue that grows or shrinks fails a test rather than passing unnoticed.
