# Minimum-quarter degree planner: design

Status: design only. Nothing below is implemented, and no diagnostic or optimum listed here has been observed from running code.

## 1. Problem

Find the fewest quarters in which a student can complete a degree, then the lightest such plan, and say how many plans tie.

The existing `Planner` cannot answer this. It maximizes weighted slot progress over a short horizon (`plan`, `planRolling`), keeps one winner on ties (`b >= acc`, `b >= total`), prunes branches whose bound equals the incumbent (`bound … <= b`), and keeps six candidates per GE slot (`geBeam = 6`). A weighted, finite-horizon objective can also take a heavily weighted elective ahead of a low-unit prerequisite on the critical path. The new planner sits beside `Planner`; it does not replace or change it.

### Objective

Two passes, each an exact optimization:

1. Minimize $T_{\text{end}}$, the last quarter in which anything is taken. Empty quarters before $T_{\text{end}}$ are allowed, so a plan may wait for a seasonal course.
2. Fix $T_{\text{end}} = T^*$ and minimize total attempted units.

Contiguous-quarter constraints (`active_t ≥ active_{t+1}`) are rejected: they exclude plans that must skip a quarter.

### Ties

After pass 2, enumerate every optimal plan by adding a no-good cut per solution. Count ties at three levels, reported separately:

| Level | Two plans are the same when they share |
|---|---|
| Course set | the set of courses taken |
| Course schedule | each course's quarter |
| Section schedule | each course's quarter and CRN |

Which level the student cares about is an open decision (§12); the engine reports all three.

### Non-goals

- Deciding official transfer credit. Credit the college has not confirmed enters only as a named scenario assumption.
- Treating a transcript-derived unit cap as a college limit.
- Changing `Planner`, `River`, `Brief` or their output.

## 2. Layers and modules

Each layer narrows uncertainty without changing the one below it. Every fact that was inferred, projected or assumed carries a `Provenance`.

```mermaid
flowchart TD
  R["Raw sources: PESC XML, audit text, programs/*.json, schedule-*.json, assumptions TOML"] --> A["Plan.Adapt"]
  A --> F["Plan.Facts: normalized facts + diagnostics"]
  F --> C["Plan.Compile"]
  S["Plan.Scenario: explicit assumptions and policies"] --> C
  C --> P["Plan.IR.Problem"]
  P --> B["SolverBackend: oracle now, MIP later"]
  B --> V["Plan.Validate"]
  V --> O["SolveResult"]
```

| Module | Role | Depends on |
|---|---|---|
| `Plan.Facts` | normalized course, section, requirement and unit facts | `base`, `containers`, `text` |
| `Plan.Scenario` | assumptions and policies chosen per run | `Plan.Facts`, `Capacity` |
| `Plan.IR` | closed, solver-independent `Problem` and results | `Plan.Facts` |
| `Plan.Compile` | `compileProblem`, `verifyRelaxes`, mutex compilation | the above |
| `Plan.Validate` | independent feasibility check of a returned plan | `Plan.Facts`, `Plan.IR` only |
| `Plan.Adapt` | existing `Schedule`, `Requirements`, `Programs`, `Transcript` types → `Plan.Facts` | the above + existing modules |
| `test/PlanOracle` | brute-force reference solver for small problems | `Plan.IR` |

No new library dependency. `vector` stays test-only; the IR uses lists, `Map` and `Set`. Tests use the suite's existing Tasty/HUnit.

## 3. Facts (`Plan.Facts`)

### Identifiers and units

```haskell
newtype CourseId = CourseId Text; newtype Subject = Subject Text
newtype TermId = TermId Text;     newtype SlotId = SlotId Text
newtype Crn = Crn Text;           newtype ClearanceKey = ClearanceKey Text
newtype HalfUnits = HalfUnits Int  -- exact 0.5-unit ticks; 90 units = 180

data Provenance
  = FromSource         FilePath Text
  | FromAlias          Text CourseId Provenance
  | FromHistoricalTerm TermId TermId Provenance   -- source term, target term
  | FromScenario       Text Text                  -- rule, note
```

`subjectOf` drops the trailing course number, so multi-word subjects (`C S`, `D A`, `L A`) stay whole.

### Units and applicability

Transferability and degree applicability are different classifications. `transferability: "None"` does not mean zero degree units, and one degree-floor figure does not decide what counts toward a particular unit-based slot.

```haskell
data Transferability = TransferBoth | TransferCSU | TransferNone | TransferPending
                     | TransferMissing | TransferOther Text

data UnitScope = ScopeDegreeFloor Text | ScopeSlot SlotId

data ApplicabilityEvidence
  = KnownApplicable HalfUnits Provenance
  | KnownNotApplicable Provenance
  | UnknownApplicability Text        -- never coerced to 0

data CourseUnitRecord = CourseUnitRecord
  { curAttempted :: HalfUnits, curEarned :: HalfUnits
  , curTransferability :: Transferability
  , curScopedUnits :: Map UnitScope ApplicabilityEvidence }
```

A course with zero earned units is trivially `KnownApplicable 0`. Anything else needs an authoritative source or stays unknown.

### Sections and meetings

A section can mix timed meetings, corroborated asynchronous work and unresolved components, so its schedule is a product, not a sum:

```haskell
data SectionSchedule = SectionSchedule
  { ssModality      :: Modality
  , ssTimedMeetings :: [MeetingBlock]        -- date range, weekdays, minute interval
  , ssVerifiedAsync :: Bool
  , ssUnresolved    :: [UnresolvedMeeting] } -- cannot be proved conflict-free

data SectionEligibility = OpenSection | WaitlistSection | ClosedSection | DualEnrollmentHS
```

Classification rules:

- An `Online` + `TBA TBA` row is asynchronous only when the section's modality corroborates it (`Fully Online asynchronous`, the async part of `Fully Online synch and async`, `IN-PERSON some wkly online`, `ONLINE some wkly in person`). Under `Fully Online synchronous` it stays unresolved.
- `ONLINE in person exams` adds an unresolved exam component.
- A non-online TBA row, a timed row without parsed weekdays, and an empty meeting list under any modality but fully asynchronous are unresolved.
- Two sections conflict only when some pair of timed blocks overlaps in date range, weekday and time. Half-quarter sections in different halves do not conflict.
- High-school dual-enrollment sections (`-…D` section suffix, or a meeting in a configured high-school room) are always dropped. Nothing else marks a section as dual enrollment.
- A section whose seats read `0 of 0 seats` (and is not dual enrollment) is closed, with a zero-capacity diagnostic: it has no enrollable seats, which says nothing about high school.

### Prerequisites, corequisites and exclusions

Prerequisites are CNF: a list of clauses, each satisfied by any one alternative.

```haskell
data PrereqClause
  = AnyCourseOf (NonEmpty CourseId)
  | RequiresClearance ClearanceKey Text (Maybe (NonEmpty CourseId))  -- placement, audition, consent, prose

data CoreqRule
  = PriorOrConcurrent   (NonEmpty CourseId)   -- "completion of or concurrent enrollment in"
  | RequireSameTerm     (NonEmpty CourseId)   -- only from an authoritative source
  | UnverifiedBareCoreq (NonEmpty CourseId) Text
  | ConditionalSupport  ClearanceKey (NonEmpty CourseId) Text  -- only when the prerequisite is unmet

data ExclusionScope = EnrollmentBar | LegacyCodeAlias | UnverifiedAdvisory Text
data CreditExclusion = CreditExclusion
  { exclSubject :: CourseId, exclTarget :: CourseId, exclScope :: ExclusionScope, exclProvenance :: Provenance }
```

- Every corequisite rule is one-way: it constrains only the course it is attached to. A genuinely symmetric pairing is two rules, and only when a source establishes it.
- A bare course code in the corequisite field, reciprocal or not, is pairing evidence, not proof of a same-term rule. It stays `UnverifiedBareCoreq` until a catalog source or the scenario's `BareCoreqPolicy` resolves it.
- "Not open to students with credit in X" is directed evidence: it may be an honors pair, a renumbering or a sequence cap. It is never assumed to be a symmetric clique.

### Requirements

```haskell
data SlotGroup = GE | LabGE | Major
data RequirementSlot = RequirementSlot
  { slotId :: SlotId, slotLabel :: Text, slotGroup :: SlotGroup
  , slotCodes :: Set CourseId
  , slotMinCourses :: Maybe Int
  , slotMinUnits :: Maybe HalfUnits          -- "Select 15 units"
  , slotDistinctSubjects :: Bool
  , slotExcludedSubjects :: Set Subject      -- subjects already used in a partly met slot
  , slotProvenance :: Provenance }
```

Major slots come from `data/programs/<slug>.json`, GE slots from `requirements.json`; both share the `Requirements.Slot` shape. Goal slots (`pGoalSlots`) belong to the weighted planner and are excluded unless a run opts in.

### Offerings

```haskell
data TermOfferingFact
  = ExactTermSchedule  TermId (Map CourseId [SectionFact]) Provenance
  | HistoricalSnapshot TermId Season (Set CourseId) Provenance
```

A historical snapshot is evidence about which courses run in a season, not a section timetable for a future term.

## 4. Scenario (`Plan.Scenario`)

```haskell
data Scenario = Scenario
  { scenHorizon               :: [(TermId, Season)]
  , scenHeldCourses           :: Map CourseId HeldCourse
  , scenSlotGrants            :: [SlotGrant]           -- e.g. assumptions' grants_slots
  , scenQualifyingEarnedUnits :: (HalfUnits, Provenance)
  , scenDegreeUnitFloor       :: Maybe HalfUnits
  , scenTermCaps              :: Map TermId TermCapSource
  , scenClearedChecks         :: Map ClearanceKey Provenance
  , scenAllowedStatuses       :: Set SectionEligibility  -- never DualEnrollmentHS
  , scenTBAPolicy             :: TBAPolicy
  , scenOfferingProjection    :: OfferingProjection
  , scenDoubleCount           :: DoubleCountPolicy
  , scenElectives             :: ElectivePolicy
  , scenBareCoreqs            :: BareCoreqPolicy
  , scenApplicability         :: ApplicabilityPolicy
  , scenGradePolicy           :: GradePolicy }

data HeldCourse = HeldCourse { hcUnits :: Maybe CourseUnitRecord, hcProvenance :: Provenance }
data SlotGrant  = SlotGrant { sgSlot :: SlotId, sgCount :: Int, sgUnits :: Maybe HalfUnits, sgProvenance :: Provenance
                            , sgStatedBy :: Text }   -- the assumption's outside course, e.g. "WRIT 2"

data TermCapSource = ExplicitTermCap HalfUnits Provenance | FromCapacityHeuristic Rules Capacity
data TBAPolicy = RejectUnresolvedMeetings | IgnoreUnresolvedMeetingsAsRelaxation
data OfferingProjection = ExactSchedulesOnly | ProjectBySeason (Map Season SeasonProjection)
data SeasonProjection = ProjectFrom TermId | NothingOffered   -- no snapshot of the season: the term runs nothing
data DoubleCountPolicy = DoubleCountPolicy
  { allowGeAndMajor :: Bool, labExemptSlotIds :: Set SlotId, extraMutexSets :: [Set SlotId] }
data ElectiveReference = RefConcretePool (Set CourseId) Provenance | RefAnyNonSlotCourse
data ElectivePolicy = NoExtraElectives | ConcreteElectives (Set CourseId) Provenance
                    | RelaxedElectiveSlack ElectiveReference
data BareCoreqPolicy = RejectUnverifiedBareCoreq | AssumeSameTerm | AssumePriorOrConcurrent
data ApplicabilityPolicy = FailOnUnknown | ApplicabilityOverrides (Map (CourseId, UnitScope) (HalfUnits, Provenance))
data GradePolicy = GradePolicy { countPassCredit :: Bool, countInProgress :: Bool, countDGrades :: Bool }
```

- **Transfer credit.** UCSC (or other) credit the college has not confirmed is a scenario: held courses and slot grants, each with a `FromScenario` note. Run with and without it.
- **Grants for another program's slots.** One assumptions file is written once and used for every program a student compares, so it can grant a slot the chosen requirements do not have. `Plan.Session`'s `GrantScopePolicy` decides: `RejectUnknownGrantSlots` fails the compile (`UnknownGrantSlot`), `SkipUnknownGrantSlots` leaves the grant out of the scenario and lists it in `sessionGrants`, with its slot and `sgStatedBy`, so its credit reaches no slot, no assumption list and no claim. Only grants are scoped: the same assumption's `equivalent_to` names courses and stays held.
- **Horizon.** `Plan.Horizon.layoutHorizon` lays consecutive calendar quarters, summer included, over the snapshots that exist. A quarter is published when exactly one snapshot carries its own term code. `PublishedOnly` refuses any other quarter by name. `ProjectUnpublished` gives a quarter without a snapshot the course list of the latest snapshot of its season, which must be from an earlier year, and a season with no snapshot at all `NothingOffered`. The layout yields the horizon terms, the snapshots to load (one snapshot can be both a published quarter and a projection source) and the scenario's `OfferingProjection`.
- **Unit cap.** `Capacity.estimateCapacity` is a heuristic from the student's own record. `FromCapacityHeuristic` resolves it from the exact `Rational` in `capWell`, not the rounded `capUnits :: Maybe Double`, and labels it "not a college limit". An explicit cap, such as a 13-unit planning preference, overrides it.
- **Defaults** are the conservative ones: `RejectUnresolvedMeetings`, `ExactSchedulesOnly`, `RejectUnverifiedBareCoreq`, `FailOnUnknown`, only `OpenSection` (waitlist by opt-in).

## 5. Problem IR (`Plan.IR`)

```haskell
data CompiledCoreq
  = CqPriorOrConcurrent (NonEmpty CourseId)
  | CqRequireSameTerm   (NonEmpty CourseId)

data TermOfferingMode
  = SectionConstrained (Map CourseId [SectionFact]) (Set (Crn, Crn))  -- canonical (min, max) conflict pairs
  | CourseProjected    (Map CourseId Provenance)

data Problem = Problem
  { probTerms            :: [TermId]
  , probPlannable        :: Set CourseId                  -- disjoint from probHeld
  , probHeld             :: Map CourseId HeldCourse
  , probSlotGrants       :: [SlotGrant]
  , probAttemptedUnits   :: Map CourseId HalfUnits        -- term caps, pass-2 objective
  , probEarnedUnits      :: Map CourseId HalfUnits
  , probDegreeFloorUnits :: Map CourseId HalfUnits        -- resolved for the degree's scope
  , probSlotUnits        :: Map (SlotId, CourseId) HalfUnits  -- resolved per unit-based slot
  , probSlots            :: [RequirementSlot]
  , probMutexGroups      :: [Set SlotId]
  , probPrereqs          :: Map CourseId [NonEmpty CourseId]  -- after clearances
  , probCoreqs           :: Map CourseId [CompiledCoreq]
  , probEnrollmentBars   :: Map CourseId (Set CourseId)
  , probOfferings        :: Map TermId TermOfferingMode
  , probTermCaps         :: Map TermId HalfUnits
  , probDegreeUnitFloor  :: Maybe (HalfUnits, HalfUnits)  -- (floor, qualifying already earned)
  , probAllowSlack       :: Bool
  , probModelKind        :: ModelKind
  , probAssumptions      :: [Provenance] }
```

### Assumptions versus relaxations

These are different things and are reported separately.

- An **assumption** (a projected offering, a clearance, an alias, unconfirmed transfer credit) can make the model looser or stricter than reality. A result is "optimal under these assumptions", never a bound on reality.
- A **relaxation** provably enlarges the feasible set of a named reference problem, so its optimum is a lower bound on that reference problem only.

```haskell
data Relaxation
  = RelaxedUnnamedElectiveUnits (Map TermId HalfUnits)
  | RelaxedUnresolvedMeetings   [TermId]
  | RelaxedSectionConflicts     [TermId]   -- projected terms have no CRNs to check

data BoundReference = RefExactSameScenario | RefWithElectiveUniverse ElectiveReference
data ModelKind = ExactModel | RelaxedModel BoundReference (NonEmpty Relaxation)
```

A projected future term is both: the offering is an assumption (`FromHistoricalTerm`), and the missing timetable is a relaxation (`RelaxedSectionConflicts`).

A model whose only departure from exact is its projected terms is therefore claimed as neither exact nor a bound. `boundClaim` gives it `UnderProjectedOfferings`, worded "optimal under projected offerings": the minimum for the scenario if the projected terms offer the course lists projected for them. Every such claim says that a projected term has no sections, seats or meeting times, that the result is not a verified schedule, and that a projection can be stricter or looser than what the college runs. A model that also ignores unresolved meetings stays an unverified relaxation.

### Why nothing fits

`ProvenInfeasible` says only that no plan fits the horizon. `sessionUnfillable` adds what the compiled problem shows without solving: a slot that needs more than its plannable and held courses supply, with each listed course that is not plannable and the uncleared prose-only clearance keys that keep it out. More quarters over the same loaded snapshots cannot fill such a slot; a snapshot that was not loaded may still offer its courses. `sessionCompletion` reduces an outcome to how soon the scenario completes: proven, bracketed by a plan and a proven lower bound, never within the horizon, or unknown.

### Results

```haskell
data PlannedCourse = PlannedCourse { pcCourse :: CourseId, pcCrn :: Maybe Crn }
data PlannedTerm   = PlannedTerm { ptTerm :: TermId, ptCourses :: [PlannedCourse], ptElectiveSlack :: HalfUnits }

data PlanSolution = PlanSolution
  { solCompletionQuarter :: Int
  , solAttemptedUnits, solEarnedUnits, solDegreeFloorUnits :: HalfUnits
  , solTerms :: [PlannedTerm]
  , solSlotAssignments :: Map SlotId [CourseId] }

data SolveOutcome
  = ProvenOptimal            PlanSolution [PlanSolution]   -- one optimum + the other ties
  | FeasibleNotProvenOptimal PlanSolution OptimalityBounds -- stopped early
  | ProvenInfeasible         [Text]
  | Unknown                  Text                          -- stopped with no incumbent

data SolveResult = SolveResult { srModelKind :: ModelKind, srAssumptions :: [Provenance], srOutcome :: SolveOutcome }
data SolverBackend = SolverBackend { backendName :: Text, solveTwoPass :: Problem -> IO SolveResult }
```

A solver that stops early can never report `ProvenOptimal`. Unit figures are looked up in the `Problem`; a plan carries no unit data of its own that could disagree.

## 6. Constraint model

Indices: quarters $t = 1..T$; plannable courses $c$; slots $r$; sections $s$. $H_c \in \{0,1\}$ is a held course. Units are half-units: $a_c$ attempted, $q_c$ degree-floor, $q_{r,c}$ slot.

| Variable | Meaning |
|---|---|
| $x_{c,t} \in \{0,1\}$ | take $c$ in quarter $t$ |
| $y_{s,t} \in \{0,1\}$ | take section $s$ in a section-constrained quarter |
| $z_{c,r} \in \{0,1\}$ | apply $c$ to slot $r$ (only for $c \in r$'s codes) |
| $e_t \ge 0$ | unnamed elective slack (relaxed runs only) |
| $T_{\text{end}}$ | completion quarter |

Constraints:

- **Take once:** $H_c + \sum_t x_{c,t} \le 1$ (repeatable courses need a per-course bound; see §12).
- **Offered:** $x_{c,t} = 0$ when $c$ is not offered in $t$. In section-constrained quarters $\sum_{s \in c} y_{s,t} = x_{c,t}$, and $y_{s_1,t} + y_{s_2,t} \le 1$ for each conflict pair.
- **Prerequisite clause $k$ of $b$:** $x_{b,t} \le \sum_{a \in C_{b,k}} \big(H_a + \sum_{\tau < t} x_{a,\tau}\big)$.
- **Corequisites:** prior-or-concurrent uses $\tau \le t$; same-term uses $x_{b,t} \le \sum_{a} x_{a,t}$.
- **Enrollment bar** ($b$ barred by $a$): $x_{b,t} \le 1 - H_a - \sum_{\tau \le t} x_{a,\tau}$.
- **Unit cap:** $\sum_c a_c x_{c,t} + e_t \le \text{cap}_t$.
- **Slots:** $z_{c,r} \le H_c + \sum_t x_{c,t}$; $\sum_c z_{c,r} \ge \text{slotMinCourses}_r$; $\sum_c q_{r,c} z_{c,r} \ge \text{slotMinUnits}_r$; at most one course per subject in a distinct-subject slot; no excluded subject. `compileProblem` applies each slot's grants once, reducing `slotMinCourses`/`slotMinUnits` before the `Problem` exists; the solver, validator and oracle read only those reduced minima, and `probSlotGrants` is provenance.
- **Mutex group $G$:** $\sum_{r \in G} z_{c,r} \le 1$ for each $c$.
- **Degree floor:** $\text{earned} + \sum_{c,t} q_c x_{c,t} + \sum_t e_t \ge \text{floor}$.
- **Completion:** $T_{\text{end}} \ge t \cdot x_{c,t}$ and $T_{\text{end}} \ge t$ whenever $e_t > 0$.

### Mutex compilation

| `allowGeAndMajor` | Groups |
|---|---|
| `True` | GE slots except lab-exempt; major slots |
| `False` | (GE except lab-exempt) ∪ major; lab-exempt ∪ major |

The second `False` group stops one lab course counting for both a major slot and the lab slot, while a lab science can still fill a physical-science slot and the lab slot together. `extraMutexSets` are appended; singleton groups are dropped.

## 7. Compiler (`Plan.Compile`)

`compileProblem :: CatalogFacts -> [RequirementSlot] -> Scenario -> Either CompileError Problem`:

1. Validate the horizon (non-empty, unique), caps and floor.
2. Resolve held courses' units. A held course in a unit-based slot without known units is an error, not a silent zero.
3. Seed the plannable universe with slot codes, the concrete elective pool, and any elective-reference course that is a slot or dependency target; remove held courses.
4. Close the universe under prerequisites and corequisites. Resolve `RequiresClearance` with `scenClearedChecks` (an uncleared clause with no course alternatives makes the course unplannable, not the whole plan), `ConditionalSupport` against the cleared check, and `UnverifiedBareCoreq` with `scenBareCoreqs` (rejecting it makes the course unplannable).
5. Resolve every plannable course's units under `scenApplicability`. `FailOnUnknown` fails compilation when an unknown value would enter the floor or a unit slot.
6. Build each term's offering mode and record relaxations and assumptions separately. With no exact schedule and `ExactSchedulesOnly`, compilation fails.
7. Compile enrollment bars (only `EnrollmentBar`; advisories stay out until verified), mutex groups and the model kind.

### `verifyRelaxes ref rel`

A structural check that `rel` admits every feasible plan of `ref` without raising $T_{\text{end}}$ or attempted units. It is necessary, not a formal proof, and it is deliberately conservative:

- Both problems well formed: plannable and held disjoint; no duplicate terms, slots or CRNs; no negative or missing units; every term has a cap and an offering mode.
- Same horizon, slots, degree floor, held course IDs **and held units**.
- Mutex groups, caps, enrollment bars and conflict edges (compared as canonical pairs) no tighter in `rel`.
- Each retained course has identical units and prerequisites and corequisites that are **identical or removed**; no rule may be weakened in any other way until that rule is proved.
- Slack cannot be disabled in `rel` if `ref` has it.
- A course may be dropped from `rel` only if slack is on, it is in no slot and is no dependency target, and its degree-floor units do not exceed its attempted units. Then replacing it with that much slack keeps the floor and uses no more capacity.

## 8. Independent validation (`Plan.Validate`)

`validateSolution :: Problem -> PlanSolution -> Either (NonEmpty ValidationError) ()` re-checks every constraint with its own code, never the oracle's: horizon order; plannable, not held, taken once; offered in its quarter; a CRN exactly where the term is section-constrained; no conflict pair; slack non-negative and allowed; caps; prerequisites against earlier quarters; corequisites; enrollment bars; every slot assigned with eligible, completed, distinct-subject, non-excluded courses meeting its count and units; mutex groups; degree floor; and that the summary fields match what the terms imply.

Every plan a backend returns, including each tie, must pass it.

## 9. Adapting existing data (`Plan.Adapt`)

### Lossless schedule ingestion

`Schedule` currently loses evidence the model needs:

| Lost today | Consequence | Change |
|---|---|---|
| meeting `room` | cannot tell online TBA from in-person TBA, or spot high-school rooms | add `mRoom` to `Meeting` |
| raw `units` text | `parseUnits` maps `"1-3 units"` to 1 and failures to 0, so `0 units` is indistinguishable from a parse error | add `ofUnitsRaw` to `Offering` |
| `transferability` | applicability evidence lost | add `ofTransferability` |

Existing fields and functions keep their behavior; `parseMeeting` keeps its signature and a new `parseMeetingInRoom` serves the JSON instance. Before editing, list `Meeting`/`Offering` constructor uses and pattern matches with HLS after loading every source and test module (see `AGENTS.md`); the last check found constructor applications only in `Schedule.hs` and positional `Offering` calls in `test/PlannerSpec.hs` and `test/RouteSpec.hs`.

### Normalization rules

- **Prerequisites:** split clauses on `;` as well as `and`; inherit the subject after `and`, `or` and commas (`ART 45A and 45B`, `BIOL 40A, 40B and 40C`); do not split prose such as "Reading and Writing". "Or equivalent" never assumes equivalence; hedges (placement, audition, consent, proficiency, algebra) become clearances.
- **Units:** parse the raw text to `FixedHalfUnits` or `VariableHalfUnits`; diagnose anything else.
- **Aliases:** canonicalize course codes only through an explicit `AliasTable` with provenance. A slot code that no schedule offers but that appears in a C-numbered course's exclusion advisory is reported as `SuspectedUnmappedAlias` (for example a slot's `ECON 1A` against a scheduled `ECON C2002`), not rewritten.
- **Transcripts:** read rows from `Transcript` directly, classify grades (passing letter, P/CR, IP, D, non-passing, unrecognized) and apply `GradePolicy`; do not filter through `isCreditworthy`, which drops P and IP. Held courses absent from every schedule snapshot still count.
- **Assumptions:** `equivalent_to` becomes held courses and `grants_slots` becomes slot grants, both `FromScenario`.

Every adapter function returns facts plus `[AdaptDiagnostic]`; nothing is guessed silently.

### Catalog ingestion

The program files themselves lose structure. Reported from an inspection of `Ingest/Catalog.hs`, and fixed there:

- `isCode` required a leading digit, so C-numbered codes (`ENGL C1000`, `STAT C1000`) were dropped; it now accepts a `C` before the number, with the honours suffix.
- A choice block's count became `ceiling (units / 5)`, so "Select 15 units" was stored as `count: 3` with no unit floor; a 4-, 4.5- and 4.5-unit selection then passed at 13 units. The block now also records the units it asks for as `min_units`, exactly (the lower bound of a range such as "16-18 units"). `count` keeps its old meaning for the weighted planner.
- Sub-areas inside a choice block were merged into one slot ("one course from each area of List A" became one `count: 2` slot); a block that lists its courses under "Area 1: ..." headings is now one slot per area, unless a course sits outside an area or the areas are otherwise ambiguous.
- Per-slot printed units and variable-unit ranges are still discarded.
- The choice state never reset: it now ends at the next choice block or at a course the catalog does not indent (the parser keeps that indentation, `pageRows`, which `pageLines` drops).

`excluded_subjects` is not written. The adapter reads `min_units` into `slotMinUnits` and drops `slotMinCourses` for such a slot; `SuspectedUnitSlotEncodedAsCount` remains for a label that speaks of units with no `min_units`, and `SuspectedFlattenedMultiAreaSlot` for an "each area" slot asking for more than one course (hand-authored programme files still carry that shape).

## 10. Testing

Tests use Tasty/HUnit and run in the existing `spec` suite.

### Reference oracle

`test/PlanOracle.hs` enumerates every plan of a small problem (≤ 8 courses, ≤ 4 terms), runs both passes, returns all ties, and takes an optional step limit so `FeasibleNotProvenOptimal` and `Unknown` are testable. It is trusted only after its outputs pass `validateSolution` and match the hand-proved fixtures below.

### Synthetic fixtures

All offered every term and asynchronous unless stated.

| Fixture | Setup | Expected |
|---|---|---|
| `syn-01` critical path | cap 10; chain A→B→C, standalone D, all 5u | $T^*=3$, 20u; A starts in quarter 1 |
| `syn-02` seasonal gap | cap 10; A→B, 5u each; A in T1, B in T1 and T3 | $T^*=3$, 10u, empty T2 |
| `syn-03a` double count allowed | see below, `allowGeAndMajor = True` | $T^*=2$, 14u, 3 courses |
| `syn-03b` double count disallowed | same, `False` | $T^*=3$, 19u, 4 courses |
| `syn-04` unit slot | one slot needing 15u; three 4u and three 5u options; cap 10 | $T^*=2$, 15u |
| `syn-05` sections and TBA | X (MW 10–12, full term), Y1 (MW 10–12, first half), Y2 (TTh 10–12, second half), Z only in-person TBA | X+Y2 feasible; Z rejected by default and a `RelaxedUnresolvedMeetings` bound when ignored |
| `syn-06a` floor, no electives | earned 82, floor 90, cap 10; slot M (4u) | infeasible |
| `syn-06b` concrete electives | plus EL1 (3u), EL2 (5u) | $T^*=1$, 9u (M + EL2) |
| `syn-06c` elective slack | slack referencing {EL1, EL2} | $T^*=1$, 8u, a lower bound on 6b, not on 6a |

`syn-03`: cap 9. Courses CHEM 1A 5, ENGR 10 5, ECON 1 5, ASTR 10A 4, ANTH 2A 4, ANTH 2B 4, SOC 2 3, ANTH 1L 1.5. Slots `ge-soc` (2 courses, distinct subjects, SOC excluded; SOC 2, ANTH 2A, ANTH 2B, ECON 1), `ge-phys` (CHEM 1A, ASTR 10A), `ge-lab` (lab-exempt; CHEM 1A, ANTH 1L), `major-1` (CHEM 1A, ENGR 10). `ge-soc` forces ECON 1 plus one ANTH 2 course (9u). With double counting, CHEM 1A covers the other three slots. Without it, the cheapest cover is ENGR 10 for the major and CHEM 1A for physics and lab, 19u, which exceeds two quarters' 18u. Dropping any one rule must change the answer (each fixture names which).

### Further tests

- **Validator mutations:** one valid baseline exercising every constraint; each test breaks exactly one property and expects its exact `ValidationError`.
- **`verifyRelaxes`:** accepts 6c against 6b and removed corequisites; rejects an added or altered corequisite, changed held units, slack disabled, a dropped dependency target, a dropped course whose floor units exceed its attempted units, and a new conflict edge given in reversed order.
- **Adapter:** semicolon and inherited-subject prerequisites, room-aware TBA classification, `0 units` versus unparseable units, held courses missing from schedules, `grants_slots`.
- **Integration:** run the adapter on the fictional `sam-ortega-stem` and `terrence-ngo-nearly-done` fixtures and record the diagnostics actually observed. Their optima are not known answers: Sam's placement clearance, Fall offerings and the "Select 15 units" rule are unresolved, and a unit-packing argument only gives a lower bound.

## 11. Solver backend

Implement against the oracle first. A production backend is chosen after the model, fixtures and validator agree. The leading candidate is the `MIP` package with the HiGHS command-line solver (all constraints are linear over binaries and small integers); check its license, GHC and dependency bounds and HiGHS version compatibility before adding it. Alternatives: Z3 through `sbv`, or CP-SAT as a subprocess.

## 12. Open decisions

- Which tie level matters (§1).
- Authoritative sources for degree applicability and CCN aliases; until then `FailOnUnknown` and an empty alias table.
- Same-term rules for bare corequisites, and repeatable courses (per-course repeat limits; theatre performance courses are likely candidates).
- Whether in-progress, P/CR and D grades count as held under the student's program.
- Whether projected seasons should be filtered by more than one historical term.

## 13. Implementation order

1. Lossless `Schedule` fields, existing tests green.
2. `Plan.Facts`, `Plan.Scenario`, `Plan.IR`, `Plan.Validate`, `PlanOracle`, synthetic fixtures and validator mutations.
3. `Plan.Compile` with `verifyRelaxes` tests.
4. `Plan.Adapt`; run it on the fictional fixtures and review observed diagnostics.
5. Catalog-ingestion fixes the diagnostics justify.
6. Solver backend, cross-checked against the oracle and the validator.
