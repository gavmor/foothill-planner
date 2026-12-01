# Fictional student fixtures

Eight invented students, each with a Degree Works audit in both shapes the
planner has to cope with, a PESC transcript, the audit-derived configuration the
planner reads, and an expected plan derived from the program's rules.

**Every file in this tree is fictional.** The names, student ids, grades, dates
and audit dates are invented; no real student record, and nothing identifying a
real person, appears anywhere. Most course codes, titles, units and
prerequisites are Foothill's own public catalog and schedule data, which is what
makes the fixtures useful; the handful of titles the two web-paste students
needed are invented outright and say so in `generate.py`.

These exist so the planner can be tested across majors without private data, and
so "adding a major needs no Haskell change" has something to be true *of*.

## Discovering them

A fixture is **any directory under `tabulate/test/fixtures/students/` that
contains a `fixture.json`**. Adding a student needs no test code change: drop in
a directory with the eight files below and the suite picks it up.

Discovery cannot tell a fixture that was never written from one that was
deleted, so `InvariantSpec.registeredFixtures` also calls the roll by name and
records which shape each student's `audit-web.txt` is in. Adding a student means
adding a line there too, and the suite says so if you forget.

```
tabulate/test/fixtures/students/
  generate.py                  <- regenerates everything here (not part of the build)
  <slug>/
    fixture.json               <- manifest: student, program, edge cases, parser baseline
    audit-layout.txt           <- Degree Works audit, `pdftotext -layout` shape
    audit-web.txt              <- the same audit as the web worksheet gives it up
    requirements.json          <- the slots the audit still lists as needed
    preferences.toml           <- planning weights; no max_units_per_term
    ucsc-assumptions.toml      <- UCSC equivalencies to assume (often `assumptions = []`)
    foothill.pesc.xml          <- the Foothill transcript
    ucsc.pesc.xml              <- the UCSC transcript (often empty)
    expected-plan.json         <- what the rules require of any correct plan
```

`loadWorld (dir ++ "/foothill.pesc.xml") (dir ++ "/ucsc.pesc.xml") (horizonTermsFor n "../data")`
reads `requirements.json`, `preferences.toml` and `ucsc-assumptions.toml` out of
the same directory, so a fixture directory is a complete world on its own.

The older `tabulate/test/fixtures/pat/` is **not** part of this set: it has no
`fixture.json`, and `PatSpec` and `AuditFormatSpec` address it by path. It stays
as it is.

## The students

| Directory | Program | What it covers |
|---|---|---|
| `sam-ortega-stem` | `engineering` | STEM transfer: a long prerequisite chain and 6-unit physics against a 14-unit cap |
| `mina-okafor-media` | `film-television-electronic-media-ast` | Media/film: a required major course **no schedule offers**, and List A/B/C choice blocks |
| `rafa-delacroix-theatre` | `theatre-arts-ast` | Theatre: the one audit today's parser reads in full, a withdrawal, audition-gated sections |
| `jules-nakamura-undeclared` | `undeclared-ge-only` | Undeclared: **no major slots at all**, and the lowest unit cap (10) |
| `priya-raman-inprogress` | `engineering` | In-progress work plus UCSC transfer credit and equivalency assumptions |
| `terrence-ngo-nearly-done` | `film-television-electronic-media-ast` | Nearly complete: one slot left, requirements met before the 90 units are |
| `noor-velasco-webpaste` | `film-television-electronic-media-ast` | The **web paste** in full: every quirk of the browser-copied worksheet |
| `wren-castellanos-truncated` | `film-television-electronic-media-ast` | The same paste **cut off partway through a course record**, with no major block |

Each `fixture.json` lists that student's edge cases in full; the table is a
summary. The ones worth knowing before writing a test:

**`sam-ortega-stem`** — 37 units earned, cap 14. MATH 48C is held, so the
calculus chain can start at once: `MATH 1A -> 1B -> 1C -> 1D`, with `MATH 2A` and
`PHYS 4C` both waiting on `MATH 1C`. PHYS 4A/4B/4C are 6 units each, so at most
two major classes fit in a quarter. The degree's 90 units are *not* the binding
constraint here; the chain and the slot count are. `CHEM 1A`'s prerequisite is a
placement test, which `Prereq` reports as `PrCheck`, not `PrOK`.

**`mina-okafor-media`** — 38 units earned, cap 15. The major slot `mdia52` wants
`MDIA 52`, which appears in **none** of `data/schedule-2027W.json`,
`schedule-2027S.json` or `schedule-2025F.json`. The slot is therefore provably
unfillable inside the horizon and must be *reported open*, not silently dropped
and not silently filled. `MDIA 1` fills the Area 3 Arts slot and the `mdia1`
major slot at the same time (`double_count_ge_and_major = true`, and
`Planner.allowed` permits one GE class slot plus one major slot). Fall 2025
earned every unit it attempted but averaged 2.44, so `Capacity.wentWell` rejects
it and it does not set the cap.

**`rafa-delacroix-theatre`** — 27 units earned, cap 14. Nothing on the record
fills a Cal-GETC slot (the ART 4x classes are art history, not the `ART 1` /
`ART 2A` the Area 3 Arts list names; MATH 48A and 48B are below the Area 2 line),
so all ten GE slots and all four major slots are still needed. That is what makes
this the **regression anchor**: it is the only fixture whose `audit-layout.txt`
today's `Ingest.Audit.requirementSlots` parses in full, returning all fourteen
slots of `Ingest.Audit.slotTable`. The refactor must keep that passing. The
student withdrew from `THTR 1`, the major's first requirement, so it is still
open and may be planned again. `THTR 27` is in the support-course list and is in
no schedule snapshot, so the slot's four classes must come from the four codes
that are. `THTR 47A` and `THTR 49A` need a pre-arranged audition (`PrCheck`);
`THTR 45A` has no prerequisite at all.

This is also the fixture where **the same major is expressed twice**: as
`group = "theatre"` slots in `requirements.json` (the path
`PlanReport.programSlots` takes when the target is literally named `theatre`) and
as `data/programs/theatre-arts-ast.json`. The two must produce the same
requirement set. When the hardcoded `theatre` branch goes, this fixture is how
you show nothing changed.

**`jules-nakamura-undeclared`** — 19 units earned, cap 10. The program
contributes **zero slots**, so only the Cal-GETC pattern and the degree's 90
units remain: nothing in the planner may assume a major exists. Exactly two
quarters went well, which is the minimum `Capacity.defaultRules` will state a cap
from. Every open slot is GE, so `Planner.options`' six-option GE beam is the only
search path this fixture exercises. The witness plan closes every slot and still
leaves the student 29 units short of the degree.

**`priya-raman-inprogress`** — 33 units earned at Foothill, cap 14, plus 15 UCSC
units awaiting a ruling. The audit has a **non-empty In-progress block**:
`MATH 1B` and `PHYS 4A` carry grade `IP`. `PlanReport.passingCodes` takes C or
better, so in-progress work is **not held**, and the plan schedules both again.
That is what the rules say today; the fixture pins it so a change to the rule is
a visible change rather than a silent one. The in-progress quarter attempts 16
units and earns 5, so `Capacity.wentWell` rejects it. `buildRiver` and
`buildRiverAccepting` differ here by 15 units and by the `1B` and `3-hum` slots.
One assumption (`MATH 19A` ≡ `MATH 1A`) grants no slot and changes nothing,
because `MATH 1A` is already held at Foothill.

**`terrence-ngo-nearly-done`** — 79 units earned, cap 15, one slot left
(`select-3`, List C). The plan is a single class in the first planned quarter and
every later quarter is empty: `River` must not pad them with filler. Requirements
finish before the units do — 79 earned plus 4 planned is 83 — so the remaining 7
units are free electives (`River.scOther`), not a named class. `MDIA 52` is on
the record but in no schedule snapshot: a held course the schedule cannot
confirm, which must still count as held. `requirements.json` here has an **empty
slot list**, because the audit prints no Cal-GETC block as still needed; loading
it must not fail.

**`noor-velasco-webpaste`** — 26 units earned, cap 13. The planning side is
ordinary; the point of this student is `audit-web.txt`, which is in the **paste
shape** described below and carries every one of its quirks at once. Spring 2025
is entirely in progress (`MDIA 11` and `BIOL 14` both `IP`), which puts a
parenthesised-units record in the file and leaves the List C slot and Area 5
Biological Sciences open, because in-progress work is not held.

**`wren-castellanos-truncated`** — 24 units earned, cap 14. The same paste shape,
**cut off partway through a course record**: the grade line survives, the units
and term lines do not, nothing closes the block, there is no trailing newline and
there is no major block at all. The audit therefore shows General Education only
while the fixture's programme still contributes six major slots — what a paste
does not say is not evidence that a requirement is gone. A parser must emit the
half-record as a partial rather than drop it or refuse the document.

## The two shapes of `audit-web.txt`

`InvariantSpec.registeredFixtures` records which one each student is in.

**`cells`** (the first six students) is a tidy one-cell-per-line export: the
printed worksheet's words with the page geometry removed. It was written before
anyone had looked at a real browser paste, and what it pins is the absence of a
fixed-width gutter and of any line where a label and its status sit together.

**`paste`** (`noor-velasco-webpaste`, `wren-castellanos-truncated`) is what the
Degree Works web worksheet actually yields when a student selects it in a browser
and pastes it into a chat box. It is a different document, and every difference
has cost the parser a bug:

- a bracketed preamble on line 0, then the fixed
  `All Courses must be completed with a Grade of 'C' or better`;
- **every requirement heading printed twice** — either glued onto the end of its
  own status line with no separator at all
  (`Arts Not completeArts`), or repeated alone on the next line;
- three exact status phrases: `Not complete`, `Requirement is complete`, and
  `When the in-progress classes are completed this requirement should be
  complete` (the modal is *should*, not *will*);
- ALL-CAPS area headings with **inconsistent hyphen spacing** (`AREA 5 - …`
  beside `AREA 6- …`), and Title-case sub-block headings, one with a colon and no
  space after it (`Critical Thinking:Composition`) and one containing ` or `
  (`Laboratory Activity or Field Study`), which is also what separates the
  alternatives of a course list — the only way to tell them apart is whether the
  line holds a course code;
- `Still needed:` alone on its line, one blank line, then exactly one payload;
- alternation lists with **sticky departments**, where a bare code inherits the
  last department printed (`ANTH F001. or BIOL F001A or F010. or F014.`), in all
  three code shapes: `F` plus three digits and a letter, `F` plus three digits
  and the `.` that stands for "no letter suffix", and the two-digit two-letter
  short form (`MATH F01AH`). That `.` is a sentinel, never punctuation: it sits
  mid-line in front of ` or ` and must not be read as the end of a sentence;
- the tab-separated header `Course⇥Title⇥Grade⇥Units⇥Term⇥Repeated`, which
  survives the copy while the table under it does not — **no tab-separated data
  row ever follows one**;
- course records flattened to **one field per line** — code, title, grade, units,
  term, with a blank line between each — and units in parentheses exactly when
  the grade is `IP`;
- a term line of `<YYYY> <Season> <Institution>`: three tokens, the third the
  campus rather than a term-type word, so nothing may match on "Quarter";
- `Unmet conditions for this set of requirements:` in both its wordings, the
  credits range (`60-90 credits are required. You currently have …`) and the
  units form, plus the GPA sentence with its semicolon and no full stop;
- long runs of blank lines where the page had a collapsed table.

Both files are generated, and `generate.py` refuses to write one that has lost a
quirk: `classify_paste` runs the same four-phase recognition the parser needs
(context-free line kinds, then the positional slots of a course record, then the
heading repeat, then a catch-all) and `paste_problems` fails the run if a single
line goes unaccounted for.

**Nothing in either file was copied from a real audit.** The shape comes from a
written description of one; the student, the figures and the titles the generator
adds are invented. Unlike the other audit files these two carry no explanatory
header, because the preamble has to be line 0 for the fixture to be worth
anything — the notice lives here and in each `fixture.json` instead.

## Programs added as data

Two program files are new, and both are hand-authored rather than ingested from
the live catalog. Each says so in its own `source` field.

- `data/programs/theatre-arts-ast.json` — the Theatre Arts AA-T, in the shape
  `Ingest.Catalog.programDocument` writes: four slots, 28 declared units
  (4 + 4 + 4 + 16), `unit_check` consistent with `parsed_units`.
- `data/programs/undeclared-ge-only.json` — a program with an empty `slots`
  array, for a student who has not declared a major. `Requirements.loadSlots`
  reads it as zero slots; nothing downstream may assume otherwise.

`engineering.json` and `film-television-electronic-media-ast.json` already
existed and are untouched.

## Expected plans

`expected-plan.json` is written from the **program's rules**, not from a planner
run. The file says so in its own `not_derived_from` field, and the derivation is
listed in `derived_from`: the program's slots and counts, the Cal-GETC slots the
audit still lists, the schedule's offerings/units/prerequisites, and
`Capacity.estimateCapacity` over the transcript.

What a test should assert, in rough order of strength:

- `slots_open` — the requirement set, with `offered_in_horizon` and
  `never_offered_in_horizon` computed per slot from the three schedule snapshots.
- `slots_unfillable_in_horizon` — slots no offered course can fill. These must be
  reported open after the last quarter.
- `courses_that_must_appear` — a single-count slot with exactly one offered
  option. Any correct plan contains that course.
- `prerequisite_order_required` — `{before, after}` pairs. Each pair is checked
  against the schedule's own prerequisite text when the fixtures are generated,
  so the edge is Foothill's claim, not the fixture's.
- `units` — `degree_units`, `earned`, `remaining`, `cap_per_term` with the
  quarters the cap came from, and `min_terms_by_units`.
- `witness_plan` — **one** assignment of courses to quarters that satisfies every
  rule above. It is not the only correct plan and should not be asserted
  course-for-course; it is there to prove the requirement set is satisfiable
  inside the horizon, and to give a worked example to read. The generator refuses
  to write a fixture whose witness plan puts a course in a quarter that does not
  offer it, goes over the cap, repeats a course, plans something already held, or
  takes a course before its prerequisite.

## What the parser does with these today

`fixture.json` carries an `ingest_audit_today` block recording what *this
commit's* `Ingest.Audit` does with both audit files. It is a before-picture, so
the refactor has something to move rather than a surprise to discover:

- `audit-layout.txt`: the course history parses everywhere (`parseRows`), and
  `reconcile` finds no discrepancy — block unit totals, class counts, total units
  applied and the Area 1 GPA all agree with what the audit prints. `foothillDoc`
  builds a PESC document with one session per quarter.
- `requirementSlots` succeeds on **`rafa-delacroix-theatre` only**. Everywhere
  else it refuses, naming the first label in `Ingest.Audit.slotTable` the audit
  does not print — either a theatre-only requirement on a non-theatre audit, or a
  Cal-GETC requirement this student has already met (met requirements are not
  printed as still needed, so the layout-anchored lookup misses them).
- `terrence-ngo-nearly-done` refuses earlier still: this student has finished
  Area 1, so the block prints `COMPLETE`, and both `requirementSlots` and
  `reconcile`'s Area 1 GPA check are anchored on an `INCOMPLETE` Area 1 header.
  Everything else in that audit still reconciles.
- `audit-web.txt`: in the `cells` shape, `requirementSlots` never starts (no
  block header and status share a line) and `parseRows` recovers nothing (one
  cell per line, so there are no two-space field separators). In the `paste`
  shape it refuses for the same reasons and more. This is foothill-planner issue
  #2, and these files are what a fix has to read.

Treat every "refused" above as a limitation of the parser, not of a fixture.

### The handoff to the parser work

A fixture that *claims* the parser cannot read it is worth nothing; the claim
has to be executable, or it rots the moment the parser improves. So each paste
fixture carries a `web_paste` block in its `fixture.json`, derived by the
generator from the paste it just wrote:

- `parser_reads_it` — false today. While it is false,
  `InvariantSpec.parserBaselineTests` asserts that `Ingest.Audit.requirementSlots`
  really does return `Left` on this file and that `parseRows` recovers no rows.
  **That is the sense in which these fixtures fail against today's parser**, and
  it is checked on every run rather than asserted in prose.
- everything else — line count, requirement blocks, heading repeats, tab
  headers, the course records field by field, the alternation lists and the
  cross-references — is what a parser that *could* read the file would have to
  find.

The change that teaches `tabulate/src/Ingest/Audit.hs` the paste shape sets
`parser_reads_it` to `true` in both fixtures, and the same tests then hold the
parser to every figure in the block. Nothing else needs editing to make the
handoff: the two sides meet at
`tabulate/test/fixtures/students/*/fixture.json`.

## Conventions the audits follow

The audits are modelled on the real `pdftotext -layout` output, with three
deliberate simplifications. Any new fixture must follow them or
`Ingest.Audit.reconcile` has nothing true to check:

1. **Whole units only.** `Ingest.Audit.unitsField` accepts digits, so a 4.5-unit
   class cannot appear in a course row. That is why no fixture uses `ART 1` or a
   `C S` class on its transcript — and `C S` would fail `courseCode` anyway,
   since the audit prints the subject as `C_S`.
2. **Only Area 1 shows met requirements.** Rows printed inside the AREA 1 blocks
   are the ones `parseRows` labels `Area 1C`; the block's printed "Units applied"
   and GPA are computed from exactly those rows, which is what `reconcile`
   cross-checks. Requirements met outside Area 1 are not reprinted as met; their
   courses appear under Electives. The degree block's "Units applied" is
   therefore Area 1 rows plus Electives rows, i.e. every unit earned.
3. **`Units required: 90` and `Units required: 12`.** `reconcile` matches both
   literally, so the degree block and the AREA 1 block keep those figures.

The conventions above describe `audit-layout.txt`. For `audit-web.txt` see
"The two shapes of `audit-web.txt`" above: the `cells` shape is the same audit
with the page geometry removed, and the `paste` shape is a different document
with its own rules.

## What asserts all this

`tabulate/test/InvariantSpec.hs` discovers every directory here that holds a
`fixture.json`, and every `data/programs/*.json`, and plans each one. It asserts
only what must hold of *any* correct plan — picks are open sections of courses
that term offers, prerequisites are held strictly earlier, per-term units are the
picks' own and inside the cap the record states, no two classes in a term collide
(with online-asynchronous and TBA sections handled as their own cases and
reported in the rendered plan), fills are legal, and the slots this file declares
unfillable are reported open. It never names a major: the slugs, titles, caps and
edges all come out of these files.

It also calls the roll (`registeredFixtures`: every fixture on disk is
registered, every registered fixture is on disk, and each one's `audit-web.txt`
is in the shape it was registered under), checks that shape line by line, and
records what `Ingest.Audit` does with a paste today.

`tabulate/test/SlugGuardSpec.hs` is the other half: it derives a vocabulary from
`data/programs/*.json` (file names, `program` ids, `title` words) and fails if any
of it appears under `tabulate/src` or `tabulate/app` — comments included.

## Regenerating

```
python3 tabulate/test/fixtures/students/generate.py
```

Run from the repository root. The script is not part of the cabal build and the
test suite does not call it; it exists so the column-aligned audits, the web
audits, the transcripts and the expected plans cannot drift apart. Every number
an audit prints is computed from the same course model that writes the
transcript, and the script exits non-zero without writing a thing if a fixture is
internally inconsistent.

To add a student, add a `Fixture(...)` to `build()` in that script and re-run it.
