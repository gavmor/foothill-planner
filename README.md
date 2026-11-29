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
