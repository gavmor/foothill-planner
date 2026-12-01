# Audit: hardcoded major/program assumptions

Written before any code change. Nothing in this branch touches source.

**Revisions audited**

| Repo | Revision | Note |
|---|---|---|
| `gavmor/foothill-planner` | `84cb9f8` (`master`) | line numbers below are **as of `84cb9f8`**, not the dirty working tree. `tabulate/src/PlanReport.hs` has an uncommitted +2-line change after `:62`; references here use the committed file. |
| `gavmor/foothill-planner-mcp` | `d3f61f9` (`main`) | |

**Scope** — `tabulate/src`, `tabulate/app`, and the MCP server's `src`/`app`. Tests and fixtures are out of scope except where they pin a limit (noted in §7).

**The shape of the problem.** Two different things are hardcoded and they are easy to conflate:

1. **Pat's major is Theatre.** The Degree Works audit parser only knows Theatre requirement labels, and the group string it stamps on them (`"theatre"`) is then used across the planner, the renderers and the MCP server as if it were a *kind* of slot rather than *this student's* major. Catalog-ingested programs already use the neutral group `"major"` (verified: `data/programs/*.json` contain group `major` only).
2. **Pat compares two programs, Theatre and Engineering.** Four of the five tabulate executables hardcode the same two-element list and the same two display names, so a program ingested by `ingest catalog` (e.g. `film-television-electronic-media-ast`) is invisible to `river`, `roadmap`, `brief` and `viz` even though `plan` accepts it.

A third axis, "the other school is UCSC", is adjacent and recorded in §6 because it is the same class of mistake and will be hit by the same refactor.

---

## 1. The audit slot table — the root of everything else

| # | Location | What is assumed | How it should become data |
|---|---|---|---|
| A1 | `tabulate/src/Ingest/Audit.hs:43-60` | `slotTable` is 14 fixed `(id, label, group, regex)` tuples: 10 CSU GE-Breadth areas plus `major-intro`, `major-acting`, `major-prod`, `major-support` — Theatre Arts for Transfer, by name. Every audit is assumed to be a Theatre AA-T audit on CSU GE-Breadth. | Split it. The GE rows are a *catalog-year* fact, not a student fact: ship them as `data/ge/csu-ge-breadth.json` (and eventually an IGETC sibling) in the same `{id,label,group,count,distinct_subjects,codes}` shape `Requirements.toSlotValue` already writes. The major rows should not be named ahead of time at all: discover the audit's own major blocks structurally, and take the authoritative major requirements from `data/programs/<slug>.json` via `Ingest.Catalog` (`PlanReport.programSlots` already loads exactly that file). |
| A2 | `tabulate/src/Ingest/Audit.hs:132` | `mapM (slotFrom body) slotTable` — the parse is all-or-nothing. A single label the audit does not print aborts the whole document with `Left "slot major-intro: label not found"`, discarding the ten GE slots that *did* parse. | Partition instead of `mapM`: return the slots found plus a list of table entries not found. A GE area absent from the audit is "already satisfied", not a parse error. Only "no requirement blocks at all" should be `Left`. |
| A3 | `tabulate/src/Ingest/Audit.hs:63-67` | `labelsRe`, the regex that decides where one requirement's course list ends, embeds `Theatre Arts for Transfer`, `Core Courses`, `Intro to Theatre`, `Acting I`, `Performance/Technical`, `Support Courses`. Even if A1 were fixed, a non-Theatre audit's requirement blocks would run into each other. | Terminate on *structure*, not on known titles: a line at the left margin (`:147` already tests `replicate 40 ' '`) that carries no course code and is followed by `Still needed:`/`Units required:`. Any extra terminators should come from the labels in the slot data loaded in A1, never from a literal in source. |
| A4 | `tabulate/src/Ingest/Audit.hs:56-59` | The four major rows carry group `"theatre"`. `slGroup` is the planner's only handle on "is this a major slot", so the student's major name has become a type tag. | Emit `"major"` — the string `Ingest.Catalog` already writes (`src/Ingest/Catalog.hs:141`, `:148`). This one change removes B1, B3, and the MCP's duplicate preference weight (G4). |
| A5 | `tabulate/src/Ingest/Audit.hs:122-123` | `rightColumn = 40`: continuation lines are read by dropping exactly 40 characters, i.e. the `pdftotext -layout` geometry of the **printed** worksheet. Text copied out of the Degree Works web worksheet has no columns and loses its wrapped course codes. | Detect the layout (does any line have ≥2 runs of 2+ spaces with a course code to the right of column 40?) and run a column-free reader otherwise. This is blocker 2 of issue #2. |
| A6 | `tabulate/src/Ingest/Audit.hs:129-130` | The parse *starts* by requiring `^AREA 1 - ENGLISH COMMUNICATION[[:space:]]+INCOMPLETE`. A student who has finished Area 1, or whose audit is IGETC rather than CSU GE-Breadth, has no such line and gets `Left "no ... header"`. | Start at the first requirement block of any kind; "Area 1 missing" is information, not a failure. |
| A7 | `tabulate/src/Ingest/Audit.hs:247` | `"Units required: 90[[:space:]]+Units applied: ([0-9]+)"` — the 90-unit associate-degree total is baked into the reconciliation regex. | Capture both numbers (`Units required: ([0-9]+)[[:space:]]+Units applied: ([0-9]+)`) and compare against what the audit printed. |
| A8 | `tabulate/src/Ingest/Audit.hs:256` | `Units required: 12` likewise baked into the Area-1 GPA cross-check regex. | Same fix as A7. |
| A9 | `tabulate/src/Ingest/Audit.hs:142` | `(sid == "4")` hardwires the "must come from distinct subjects" rule to Area 4 alone. | `distinct_subjects` is already a field on `Slot` and in the JSON shape — it should come from the slot data of A1, not from a slot-id comparison. |

## 2. Program identity leaking into the planner and the report layer

| # | Location | What is assumed | How it should become data |
|---|---|---|---|
| B1 | `tabulate/src/PlanReport.hs:93` (comment at `:82`) | `geSlots = filter ((/= "theatre") . slGroup) (wSlots w)` — "general education is everything that is not Theatre". Any audit whose major slots carry some other group name is silently planned as if the major were GE. | Invert the test: GE is everything *not* a major slot, i.e. `not . isMajor` once A4 makes `isMajor` mean `slGroup == "major"`. |
| B2 | `tabulate/src/PlanReport.hs:101-104` | `programSlots`: `name == "theatre"` is a magic slug meaning "use the audit's own major slots"; any other name is `DATA/programs/NAME.json`. The literal is spelled again, independently, in the MCP server (G1-G3). | Make the reserved slug one named constant exported from `Requirements` (or, better, a `ProgramTarget = FromAudit \| FromCatalog Slug` sum), so a slug called `theatre` in `data/programs/` cannot ever shadow it and the MCP does not re-spell it. |
| B3 | `tabulate/src/Planner.hs:104` | `isMajor s = slGroup s \`elem\` ["theatre", "major"]` — a hardcoded union of the catalog's group and the one group the audit parser happens to emit. | Collapses to `slGroup s == "major"` after A4. |
| B4 | `tabulate/src/PlanReport.hs:46-49` | `horizonTermsFor` hardcodes the Winter/Spring/Fall rotation *and* the three snapshot files `2027W`, `2027S`, `2025F`. The horizon cannot move without a recompile, and a deployment that bundles `2028W` cannot use it. | Enumerate `DATA/schedule-*.json` and derive the rotation from the codes. The MCP already has exactly this code — `Planner.Mcp.Terms.listSnapshots` / `labelOf` (`mcp src/Planner/Mcp/Terms.hs:70-79`, `:130-136`) — so the enumeration should move down into `tabulate` and the MCP should call it. |

## 3. The hardcoded two-program list (`theatre` + `engineering`)

Four executables repeat the same literal. Only `plan` accepts arbitrary slugs.

| # | Location | What is assumed |
|---|---|---|
| C1 | `tabulate/app/MakeRoadmap.hs:21` (and the usage string at `:18`, which names the output files `OUT-theatre.svg` and `OUT-engineering.svg`) | `programs = [("theatre","Theatre AA-T"),("engineering","Engineering AS")]` — the roadmap renders exactly two pages, for exactly these two programs. |
| C2 | `tabulate/app/MakeRiver.hs:25`, usage at `:18` | Same pair; `:34` dispatches on `lookup prog programs`, so `river ... film-television-electronic-media-ast ...` prints usage and exits 1 even though the program's JSON is present in `data/programs/`. |
| C3 | `tabulate/app/MakeBrief.hs:26` | Same pair, inline in the `buildBrief` call. `:25` also hardcodes the two term snapshots (see B4). |
| C4 | `tabulate/app/Viz.hs:56` | Same pair, inline in the `programPlans` call. |
| C5 | `tabulate/app/Plan.hs:26` (usage text at `:20-21`) | `theatre` is the default when `--program` is not given, and the usage text teaches it as the name of "the audit's AA-T major". |

**How it should become data.** One resolver, used by all five: list `DATA/programs/*.json`, read each file's own title (`Ingest.Catalog.programDocument` already writes `title` and `source`), and prepend the audit's major under the reserved slug from B2. Display names then come from the program files instead of being spelled in five places. `--program` repeated (as `plan` already supports) selects a subset; no argument means all.

## 4. Rendering keyed on the major

| # | Location | What is assumed | How it should become data |
|---|---|---|---|
| D1 | `tabulate/src/SankeyPlan.hs:38`, `:48-54` | `data Kind = … \| KTheatre \| …` and `kindOf` maps subject `THTR` to it (with `MATH\|STAT`, `ENGL`, `CHEM\|PHYS\|BIOL\|ASTR\|GEOL` as the other fixed subject→kind buckets). A Media or Engineering plan colours every major course `KOther`. | The planner already knows which slot each pick fills (`plFills`, `Fill`/`SlotInst`). Colour by the filled slot's **group** — `major`/`writing`/`math`/`ge`/`growth` — which is the thing the legend actually means. The subject table then disappears rather than growing a constructor per major. |
| D2 | `tabulate/app/Viz.hs:40` | `KTheatre -> Color 180 35 90 1`, the palette entry for D1. | Falls out with D1. |
| D3 | `tabulate/src/RoadPage.hs:42-46` | `colours r \| "Theatre" \`isPrefixOf\` rvProgram r = (orange) \| otherwise = (blue)` — a two-colour palette selected by testing a **display name** for a prefix. A second non-Theatre program is indistinguishable from the first. | Index a palette by the program's position in the resolved program list (§3), passed in alongside the river, not sniffed from its title. |
| D4 | `tabulate/src/River.hs:230` | `(sr,sg,sb) = if "Theatre" \`isPrefixOf\` rvProgram r then (194,89,43) else (43,94,167)` — the same prefix test and the same two colours, duplicated. | Same fix as D3; the two sites should share one function. |

## 5. Pat-shaped prose baked into the artwork

These are hand-written strings about one student's record, in code that will happily render someone else's plan around them.

| # | Location | What is hardcoded |
|---|---|---|
| E1 | `tabulate/app/Viz.hs:82-83` | The legend is four literal bands: `"Theatre AA-T · audit as is"`, `"Theatre AA-T · if UCSC counts"`, `"Engineering AS · audit as is"`, `"Engineering AS · if UCSC counts"`, at four fixed x-offsets. Changing the program list silently mislabels the diagram. Should be generated from the `PathPlan` list, which already carries `ppName`/`ppSub`. |
| E2 | `tabulate/app/Viz.hs:89-90` | Body copy naming this student's courses: *"MATH 48C feeds all four paths, so register for it first"*, *"…assume Foothill accepts Kresge 80A as ENGL 1A and WRIT 2 as ENGL 1C"*. The first is derivable (the course common to every path); the second is literally the content of `ucsc-assumptions.toml` and should be rendered from `wAssumptions`. |
| E3 | `tabulate/app/Viz.hs:91` | *"seats are from Foothill's schedule page, Nov 27; MATH 48C is the only Winter section. Reading ENGL 1A/1C as today's C1000/C1001 is my inference."* Snapshot date belongs in the schedule JSON's provenance; the "only section" claim is a count over `ofSections`. |
| E4 | `tabulate/app/Viz.hs:92` | *"Courses missing from the equivalency table (THEA 20, ASTR 16, EART 7 …) are unreviewed"* — three of this student's course codes, inline. Derivable from `Tes.lookupTransfer` over the UCSC transcript. |
| E5 | `tabulate/app/Viz.hs:93` | *"Sources: Foothill audit (Oct 24, 2026), UCSC transcript, Foothill schedule 2027W/2027S, Foothill TES (saved Nov 27, 2026)"* — four dates, none of them read from the files they describe (`requirements.json` carries `audit_date`; the schedule and TES files carry `fetched`). |
| E6 | `tabulate/app/Viz.hs:78` | *"Winter 2027 (Jan 4 – Mar 26), Spring 2027 (Apr 5 – Jun 25), 12-unit cap per quarter"* — term dates are in `secDates` and the cap is `pMaxUnits`. |
| E7 | `tabulate/src/BriefSvg.hs:314` | Colophon: *"Degree Works audit (Oct 24, 41 of 90 units)"* — this student's audit date, applied units and degree total, in the shared brief renderer. |
| E8 | `tabulate/src/BriefSvg.hs:315` | *"23 UCSC courses Foothill's Transfer Equivalency System has matched"* — this student's TES match count. `length` of the loaded `TesFile`. |
| E9 | `tabulate/src/BriefSvg.hs:177` | Axis label *"FOOTHILL'S UCSC RULING · up to 45 days to arrive · decides which branch you are on"* — the 45 days is an unsourced constant and the axis is named for one institution (see §6). |

`Brief` already carries `briefCap` and is rendered from data everywhere else in `BriefSvg`; the colophon is the one place that stopped.

## 6. Adjacent: "the other school is UCSC"

Not a *major* assumption, but the same mistake on a different axis, and the §2 refactor will touch the same call sites. Recorded so it is not rediscovered later.

| # | Location | What is assumed |
|---|---|---|
| F1 | `tabulate/src/PlanReport.hs:30`, `:59` | `World` has a single `wUcsc :: Transcript` field and loads exactly one `ucsc-assumptions.toml`. A student with credit from two other colleges cannot be represented. Should be `wOutside :: [(String, Transcript)]` with per-institution assumption files. |
| F2 | `tabulate/src/River.hs:53` | `data Origin = Foothill \| Ucsc \| Ahead` — the diagram's lane is named for the institution. Should be `Home \| Outside String \| Ahead`. |
| F3 | `tabulate/src/Requirements.hs:88` | `Assumption.asUcsc`, read from the TOML key `ucsc` (`:102`). Should be an institution-qualified course reference. |
| F4 | `tabulate/src/Ingest/Ucsc.hs` (whole module; document id literal at `:135`), exposed as `ingest ucsc-pesc` at `tabulate/app/Ingest.hs:45` | A PDF-text parser written against UCSC's unofficial-transcript layout, with `"UCSC-" ++ sid ++ "-unofficial"` as the PESC document id. Fine as a per-institution reader; the problem is that it is the *only* one and the rest of the system is named after it. |
| F5 | `mcp src/Planner/Mcp/Tools/Planning.hs:47-48` | `defaultUcscXml` — the empty-transcript stub the MCP writes when no outside transcript is supplied names `UCSC` as the organization. Should be a neutral placeholder. |

## 7. foothill-planner-mcp

The MCP server never re-implements the parser (`mcp src/Planner/Mcp/Audit.hs:1-7` is explicit about this and is correct). What it does do is **re-spell the `theatre` literal and the "Theatre AA-T" title in nine places**, so fixing §1-§2 in `tabulate` will leave the MCP describing a world that no longer exists.

| # | Location | What is assumed | How it should become data |
|---|---|---|---|
| G1 | `mcp src/Planner/Mcp/Programs.hs:47-56` | `auditMajor` is a hardcoded `Program` with `pgSlug = "theatre"` and `pgTitle = "Theatre AA-T (from the student's own degree audit)"`, prepended to **every** `list_programs` response regardless of what audit (if any) arrives. | `parse_audit` already returns the audit's slots; the major's label is in them. Either derive the entry from a parsed audit, or declare the reserved slug once (B2) and give it a program-neutral title such as *"the major described by the student's own degree audit"*. |
| G2 | `mcp src/Planner/Mcp/Tools/Planning.hs:347` | `resolveProgram`: when the slug matches `auditMajor`, the display name is the literal `"Theatre AA-T"` — a second, independent spelling that will not track G1. | Return `pgTitle auditMajor`. |
| G3 | `mcp src/Planner/Mcp/Tools/Planning.hs:366` | `briefPrograms` prepends the tuple `("theatre", "Theatre AA-T")` — a third spelling, in the no-`program` path of `build_brief`. | Same. |
| G4 | `mcp src/Planner/Mcp/Tools/Planning.hs:56-62` | `defaultPreferencesToml` carries both `major = 6` and `theatre = 6`. The duplicate exists only because `Ingest.Audit` emits group `theatre`. | Delete the `theatre` line when A4 lands. |
| G5 | `mcp src/Planner/Mcp/Tools/Planning.hs:463-464` and `:622-623` | Both planning tools default to the literal pair `schedule-2027W.json` / `schedule-2027S.json`. `plan_schedule` can escape via `quarters` (→ `horizonTermsFor`, itself hardcoded per B4); **`build_brief` has no `quarters` argument at all**, so it can never plan anything but Winter/Spring 2027. | Take the first two snapshots `Planner.Mcp.Terms.listSnapshots` finds (`mcp src/Planner/Mcp/Terms.hs:70-79`) and give `build_brief` the same `quarters` argument `plan_schedule` has. |
| G6 | `mcp src/Planner/Mcp/Route.hs:142-152`, `:162` | The server `instructions` route map uses `program="theatre"` as the worked example in both the `plan_schedule` and `build_brief` steps, and states *"The audit parser reads the printed Theatre AA-T layout today."* | Accurate today (issue #2) but it is prose duplicating a source constraint. The caveat should be generated from one exported capability value, not restated in Route, Prompts, Discovery and Planning independently. |
| G7 | `mcp src/Planner/Mcp/Prompts.hs:121-123` | `plan_from_audit`, no program named: *"'theatre' means the major slots the student's own audit still marks as needed, which is the right choice when the audit is a Theatre AA-T audit."* | Reword around the reserved slug, not the major. |
| G8 | `mcp src/Planner/Mcp/Prompts.hs:159` | Argument description: `Program slug from list_programs, e.g. "theatre" or "engineering".` — the §3 two-program pair again. | Name no example, or name the first slug `list_programs` actually returns. |
| G9 | `mcp src/Planner/Mcp/Prompts.hs:229-231`, `:276-278` | `build_brief` and `explore_programs` prompt copy both single out `'theatre'`. | Same. |
| G10 | `mcp src/Planner/Mcp/Tools/Discovery.hs:56`, `:77` | `list_programs`' own description and the footer of its text output both hardcode the sentence about `'theatre'`. `:77` already computes `firstCatalog` dynamically from the bundled programs — the theatre half did not get the same treatment. | Generate both halves from `auditMajor` + the listing. |
| G11 | `mcp src/Planner/Mcp/Tools/Discovery.hs:116` | `get_requirements`' `program` description: `e.g. "engineering"`. | As G8. |
| G12 | `mcp src/Planner/Mcp/Tools/Discovery.hs:136` | Next-step hint names `plan_schedule with program="theatre"`. | As G8. |
| G13 | `mcp src/Planner/Mcp/Tools/Discovery.hs:237-241` | The `parse_audit` failure message is the only user-facing explanation of A1/A2: *"paste the complete audit text … keeping the original column layout; if this student's program is not the Theatre AA-T, call list_programs and get_requirements…"*. It is honest, and it is also the thing issue #2 removes. | Keep until A1/A2/A5 land, then replace with the actual reason the parse failed (which slot labels were not found), now that A2 makes partial success representable. |
| G14 | `mcp src/Planner/Mcp/Tools/Planning.hs:330`, `:420` | `plan_schedule` description repeats the Theatre-layout caveat and documents `program`'s default as `"theatre"`. | As G6/G2. |
| G15 | `mcp app/Main.hs:19` | `DATA_DIR` defaults to the container path `/app/data`. Not a major assumption; noted because every program and schedule lookup hangs off it, so a non-container run that forgets the env var gets an empty `list_programs` rather than an error. | Fail loudly, or default to a repo-relative path outside the container. |

## 8. Catalog ingest — how a program *becomes* `data/programs/*.json`

This is the path every fix above routes through, so its own assumptions matter.

| # | Location | What is assumed | How it should become data |
|---|---|---|---|
| H1 | `tabulate/src/Ingest/Catalog.hs:94-96` | `classesFor u = max 1 (ceiling (u / 5))` — a units-denominated choice block is converted to a class count at **5 units per class**. | Not yet wrong for either bundled program (`engineering.json`'s `select-1` is "Select 15 units" → 3, correct for 5-unit ENGR/MATH/PHYS courses; the media degree's List A/B/C blocks are course-denominated so the divisor is never used). It will be wrong for media-shaped programs: of the 38 `MDIA`/`FILM`/`COMM`/`MTEC` sections in `data/schedule-2027W.json`, 27 are 4-unit and 11 are 5-unit, so "Select 15 units" there is 4 classes, not 3. Use the per-course units the catalog page prints in its own Units column — `parseCatalog` already reads them (`acUnits`) and only uses them for the total check. |
| H2 | `tabulate/src/Ingest/Catalog.hs:101-106` | `courseBlock` keys on the literal headings `"Course List"` and `"Total Units"`; any page that labels its table differently yields `Left "no 'Course List' table on the page"`. | Accept a small set of known headings, or fall back to "the longest run of lines that `isCode` matches". |
| H3 | `tabulate/src/Ingest/Catalog.hs:43-44` | `pageUrl` fixed to `https://catalog.foothill.edu/degrees-certificates/<slug>/`. | Correct for this project, but it is the one place a non-Foothill catalog would have to be parameterised; worth a `newtype CatalogBase` rather than a bare literal. |
| H4 | `tabulate/src/Ingest/Catalog.hs:68-83` (`selectLine`), consumed at `:138-140` | `Complete one course from each area of List A:` ended up as `count = 2` in `film-television-electronic-media-ast.json` only because the page's Units column disambiguated it (`:138-139`); `selectLine` itself reads only the number word — "one course from **each area**" is a quantifier the parser does not see. | Noted, not a major assumption: the Units-column cross-check (`declaredTotal`) is what caught it. Keep that check mandatory for any new program. |

## 9. Open follow-ups — current state

Both are **open** as of this audit.

### foothill-planner#2 — *Ingest.Audit only reads the printed theatre worksheet: make the slot table data and the layout optional* — OPEN

Two independent blockers, both confirmed by this audit:

1. **Theatre-only requirement table** — findings A1, A2, A3 above. A Media audit *in the same printed layout* fails with `Left "slot major-intro: label not found"`.
2. **Printed-layout-only reader** — finding A5. Web-copied Degree Works text has no 40-column geometry.

Groundwork already merged (PR #1): fictional fixtures `tabulate/test/fixtures/pat/audit-theatre-layout.txt`, `audit-media-layout.txt`, `audit-media-web.txt`, and `tabulate/test/AuditFormatSpec.hs`, which pins exactly where the parser stops (the module header at `:1-6` states the two limits). The extension work therefore already has a failing-to-passing target; no new fixtures are needed to start.

Not yet covered by that issue and surfaced here: A6 (the `AREA 1 … INCOMPLETE` start anchor), A7/A8 (the 90-unit and 12-unit literals), A9 (`sid == "4"`). These should be folded in — they are the same "the audit's own printed numbers are authoritative" fix.

### foothill-planner#5 — *Planner cannot avoid time conflicts for TBA/online sections (52% of 2027W)* — OPEN

Confirmed at source:

| # | Location | Detail |
|---|---|---|
| I1 | `tabulate/src/Schedule.hs:146-155` | `sectionsConflict`'s `meetClash` pattern-matches `(Just …, Just …)` and returns `False` for every other case. A meeting with no parsed time therefore conflicts with nothing. |
| I2 | `tabulate/src/Schedule.hs:123-131` | `parseMeeting` sets `days = []` when the day token is `TBA` and `mTime = Nothing` when the time half does not parse — which is where the `Nothing` in I1 comes from. |
| I3 | `tabulate/src/Planner.hs:160-175` | `assignTerm` rejects a section **only** when `sectionsConflict` says so (`:173`), so a plan may contain two overlapping synchronous sections that merely did not publish a time. |
| I4 | `tabulate/src/Schedule.hs:97-102` | The sibling case is handled the *safe* way: an unparseable date range becomes `(0, 99999999)`, so `datesOverlap` defaults to `True`. I1 defaults the opposite way. Whatever is decided for TBA times should match this convention. |
| I5 | `tabulate/src/SankeyPlan.hs:118-120` | `pickFacts` renders a `"TBA TBA"` meeting as the lowercased modality string. The rendered plan therefore does not distinguish "online, no conflict possible" from "synchronous, time unknown, unchecked". |

The issue records the counts (575/1200 = 48% of 2027W sections are timed; 24/82 = 29% for `MDIA`/`COMM`/`MTEC`/`HUMN`) and states the decision needed: treat TBA as *unknown* and flag the pick, or ingest times where the catalog publishes them. Note this lands hardest on exactly the programs §3 cannot currently render — the Media degree is both the worst-covered program for times and the one invisible to four of five executables.

The MCP already discloses the limit to clients (`mcp src/Planner/Mcp/Route.hs:158-160`, and the `plan_schedule`/`build_brief` descriptions), so whatever is decided must update that copy too — one more instance of G6's duplicated-prose problem.

---

## 10. Suggested order

1. **A4** (`"theatre"` → `"major"` in `slotTable`) — one-line change that unblocks B1, B3, G4 and removes the group-as-major-name confusion.
2. **A1 + A2 + A3** (slot table to data, partial parse, structural terminators) — closes blocker 1 of #2, with `AuditFormatSpec` as the target.
3. **A5** (layout detection) — closes blocker 2 of #2.
4. **A6 - A9** (the audit's own printed numbers) — small, independent, same spirit.
5. **§3 program resolver** — one function, five call sites; makes the Media degree visible to `river`/`roadmap`/`brief`/`viz`.
6. **§4 palette by slot group / list position** — depends on 5.
7. **§5 colophon and legend from data** — depends on 5 and 6.
8. **§7 MCP** — must follow 1-5 or it will re-describe the old behaviour; G5 (`build_brief quarters`) is independent and can go any time.
9. **#5 TBA conflicts** — independent of all the above; needs the product decision in the issue before any code.
10. **§6 outside-institution generalisation** — largest, lowest urgency, and should wait until §2 has settled the `World` shape.
