{-# LANGUAGE OverloadedStrings #-}
-- | One planning run: adapted facts plus an explicit 'SessionConfig' become a 'Scenario', a 'Problem',
-- a 'SolveResult' and an independent validation of every plan the solver returned
-- (docs/degree-planner-design.md §4–§5).
--
-- Nothing here guesses. Held courses come from the transcript under the scenario's 'GradePolicy'; slot
-- grants and equivalences come from the adapted assumptions; term caps go through 'resolveTermCap'. A fact
-- the scenario cannot derive is a 'Left', never a default.
module Plan.Session
  ( HorizonTerm (..)
  , SessionConfig (..)
  , SessionResult (..), PlanCheck (..)
  , SlotUnitBasis (..), SlotUnitAssumption (..)
  , GrantScopePolicy (..), GrantScope (..), IgnoredGrant (..), scopeGrants
  , UnfillableSlot (..), BlockedCourse (..), unfillableSlots, renderUnfillableSlot
  , Completion (..), sessionCompletion
  , sessionCommitments, sessionCommittedLoads, CommittedLoad (..), committedLoads, renderCommitmentNote
  , BoundClaim (..)
  , buildScenario
  , runSession
  , runSessionIterative
  , planSummary
    -- * Helpers shared with the executable and the tests
  , transferableCountsPolicy
  , listedSlotUnits
  , exercisedSlotUnits
  , boundClaim
  , claimText
  , enumerationWarning
  , renderUnits, renderModelKind, renderProvenance, renderSlotUnit
  ) where

import Data.List (nub)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (isJust)
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T

import Plan.Adapt
  ( AdaptDiagnostic (..), Adapted (..), AdaptedAssumptions (..), SnapshotField (..), TranscriptRow (..)
  , gradeCounts, heldFromTranscript )
import Plan.Commitments (renderHoldError)
import Plan.Compile (CompileError (..), compileProblem, unitRecordFor, verifyRelaxes)
import Plan.DegreeFigures (Figure (..), basisNote)
import Plan.Facts
import Plan.IR
import Plan.Scenario
import Plan.Solve (LpSolveConfig, SolverEngine, solveIterativeWithBudget, solveProblemWith)
import Plan.Validate (ValidationError, validateSolution)

-- | One horizon term, and whether its offerings are an exact published schedule or a season projection.
data HorizonTerm = HorizonTerm
  { htTerm :: TermId
  , htSeason :: Season
  , htExact :: Bool
  } deriving (Eq, Show)

-- | Everything one run has decided before it looks at a student's record.
data SessionConfig = SessionConfig
  { scHorizon :: [HorizonTerm]
  , scDegreeUnitFloor :: Maybe (HalfUnits, UnitScope)   -- ^ the floor, and whose units count toward it
  , scQualifyingEarnedUnits :: Figure
    -- ^ earned units that already count toward the floor, and whether the request stated them or the
    -- audit's degree line printed them; the result's assumption list repeats which
  , scTermCapSource :: TermCapSource                    -- ^ the same source for every term in the horizon
  , scClearedChecks :: M.Map ClearanceKey Provenance    -- ^ clearance keys the user explicitly states
  , scCommitments :: [SectionHold]                      -- ^ sections the student already holds; see "Commitment"
  , scDoubleCount :: DoubleCountPolicy
  , scElectives :: ElectivePolicy
  , scBareCoreqs :: BareCoreqPolicy
  , scApplicability :: ApplicabilityPolicy
  , scGrantScope :: GrantScopePolicy
  , scAssumeListedSlotUnits :: Bool                  -- ^ @--assume-listed-slot-units@; see 'listedSlotUnits'
  , scGradePolicy :: GradePolicy
  , scAllowedStatuses :: Set SectionEligibility
  , scTBAPolicy :: TBAPolicy
  , scOfferingProjection :: OfferingProjection
  , scSolverConfig :: LpSolveConfig  -- ^ full-horizon 'runSession' only; 'runSessionIterative' takes its engine explicitly
  } deriving (Eq, Show)

-- | The validator's verdict on one returned plan.
data PlanCheck = PlanCheck
  { checkLabel :: Text
  , checkPlan :: PlanSolution
  , checkVerdict :: Either (NonEmpty ValidationError) ()
  } deriving (Eq, Show)

-- | Everything one run produced. A compile (or scenario) failure is 'Left', with no solve result and no
-- plans; it is never reported as an empty plan.
data SessionResult = SessionResult
  { sessionDiagnostics :: [AdaptDiagnostic]
  , sessionSetupErrors :: [Text]
  , sessionProblem :: Either CompileError Problem
  , sessionSolve :: Maybe SolveResult
  , sessionChecks :: [PlanCheck]
  , sessionAssumptions :: [Provenance]
  , sessionSlotUnitAssumptions :: [SlotUnitAssumption]
    -- ^ the listed-slot figures the compiled model relied on (no source settled them); every one shapes the
    -- feasible set behind the claim, whether or not a returned plan assigns it
  , sessionGrants :: GrantScope
    -- ^ the stated grants the model counts, and the ones it left out under 'SkipUnknownGrantSlots'
  , sessionUnfillable :: [UnfillableSlot]   -- ^ slots the loaded facts cannot fill; empty when nothing compiled
  , sessionClaim :: Maybe BoundClaim   -- ^ 'Nothing' when nothing compiled
  } deriving (Eq, Show)

-- | What to do with a stated grant whose slot the loaded requirements do not have: the slot belongs to
-- another program, or is a typo.
data GrantScopePolicy
  = RejectUnknownGrantSlots   -- ^ the compile fails with 'UnknownGrantSlot'
  | SkipUnknownGrantSlots     -- ^ the grant is left out of the model and listed in 'gsIgnored'
  deriving (Eq, Show)

-- | A stated grant the model does not count: it reaches no slot, no assumption list and no claim.
data IgnoredGrant = IgnoredGrant
  { igSlot :: SlotId
  , igStatedBy :: Text   -- ^ 'sgStatedBy' of the grant
  , igCount :: Int
  } deriving (Eq, Show)

data GrantScope = GrantScope
  { gsApplied :: [SlotGrant]
  , gsIgnored :: [IgnoredGrant]
  } deriving (Eq, Show)

-- | Split the stated grants by whether the loaded requirements have their slot. Only grants are scoped: an
-- assumption's equivalences name courses, not slots, and stay held whatever happens to its grants.
scopeGrants :: GrantScopePolicy -> Adapted -> GrantScope
scopeGrants policy adapted = case policy of
  RejectUnknownGrantSlots -> GrantScope grants []
  SkipUnknownGrantSlots -> GrantScope
    (filter known grants)
    [IgnoredGrant (sgSlot g) (sgStatedBy g) (sgCount g) | g <- grants, not (known g)]
  where
    grants = aaGrants (adAssumptions adapted)
    slotIds = S.fromList (map slotId (adSlots adapted))
    known g = sgSlot g `S.member` slotIds

-- | A requirement slot that needs more than the courses a student could ever take or already holds can
-- supply, so that more quarters over the same loaded snapshots cannot help; a snapshot that was not loaded
-- may still offer its courses. Only prerequisites are followed: a course is out of reach when it is not
-- plannable, or when one of its prerequisites lists no course that is held or itself in reach. Offerings and
-- corequisites are not consulted, so a slot named here is unfillable, and a slot not named may still be.
data UnfillableSlot = UnfillableSlot
  { usSlot :: SlotId
  , usBlocked :: [BlockedCourse]
    -- ^ the slot's listed courses that are out of reach, then the prerequisite courses those wait on
  } deriving (Eq, Show)

-- | Why one course is out of reach. With neither list it is not plannable for another reason: no fixed units
-- in a loaded snapshot, or an unverified corequisite.
data BlockedCourse = BlockedCourse
  { bcCourse :: CourseId
  , bcNeedsClearance :: [ClearanceKey]
    -- ^ prerequisites the catalog states only in prose: each must be stated for the course to be planned
  , bcWaitsOn :: [(Maybe ClearanceKey, [CourseId])]
    -- ^ prerequisites none of whose listed courses is in reach; stating the key, where there is one, waives it
  } deriving (Eq, Show)

unfillableSlots :: CatalogFacts -> M.Map ClearanceKey Provenance -> Problem -> [UnfillableSlot]
unfillableSlots facts cleared prob =
  [ UnfillableSlot (slotId s) (blockers S.empty (S.toList (slotCodes s `S.difference` inReach)))
  | s <- probSlots prob, short s ]
  where
    prereqsOf c = M.findWithDefault [] c (probPrereqs prob)
    -- Least fixed point: held courses, then every plannable course each of whose prerequisites has an
    -- alternative already in reach.
    inReach = grow (M.keysSet (probHeld prob))
    grow reach =
      let next = reach `S.union` S.filter (all (any (`S.member` reach) . NE.toList) . prereqsOf) (probPlannable prob)
      in if next == reach then reach else grow next
    have s = S.toList (slotCodes s `S.intersection` inReach)
    short s = maybe False (> length (have s)) (slotMinCourses s)
      || maybe False (> sum [M.findWithDefault 0 (slotId s, c) (probSlotUnits prob) | c <- have s]) (slotMinUnits s)
    uncleared c = [(k, alts) | RequiresClearance k _ alts <- M.findWithDefault [] c (cfPrereqs facts), not (k `M.member` cleared)]
    blocked c
      | c `S.member` probPlannable prob = BlockedCourse c []
          [ (waiver, NE.toList clause)
          | clause <- prereqsOf c, not (any (`S.member` inReach) (NE.toList clause))
          , let waiver = case [k | (k, Just alts) <- uncleared c, alts == clause] of
                  k : _ -> Just k
                  [] -> Nothing ]
      | otherwise = BlockedCourse c [k | (k, Nothing) <- uncleared c] []
    -- The courses asked about, then whatever they wait on, each once.
    blockers _ [] = []
    blockers seen (c : rest)
      | c `S.member` seen || c `S.member` inReach = blockers seen rest
      | otherwise = let b = blocked c in b : blockers (S.insert c seen) (rest ++ concatMap snd (bcWaitsOn b))

-- | How soon the run's scenario completes, in horizon quarters, as far as the solve established.
data Completion
  = CompletesIn Int                  -- ^ proven: the minimum number of quarters
  | CompletesWithin Int (Maybe Int)  -- ^ a plan finishing in this many; the proven lower bound, if any
  | NeverInHorizon Int               -- ^ proven: no plan in any of the horizon's quarters (their count)
  | CompletionUnknown
  deriving (Eq, Show)

sessionCompletion :: SessionResult -> Completion
sessionCompletion result = case (sessionProblem result, srOutcome <$> sessionSolve result) of
  (Right _, Just (ProvenOptimal sol _)) -> CompletesIn (solCompletionQuarter sol)
  (Right _, Just (FeasibleNotProvenOptimal sol bounds))
    | obLowerBoundQuarters bounds == Just (solCompletionQuarter sol) -> CompletesIn (solCompletionQuarter sol)
    | otherwise -> CompletesWithin (solCompletionQuarter sol) (obLowerBoundQuarters bounds)
  (Right prob, Just (ProvenInfeasible _)) -> NeverInHorizon (length (probTerms prob))
  _ -> CompletionUnknown

-- | The policy the @--assume-transferable-counts@ rule states: a course whose catalog transferability is
-- 'TransferBoth' or 'TransferCSU' counts its earned units toward the given scope. Everything else stays
-- unknown and still fails a 'FailOnUnknown' compile.
transferableCountsPolicy :: Maybe UnitScope -> CatalogFacts -> ApplicabilityPolicy
transferableCountsPolicy Nothing _ = FailOnUnknown
transferableCountsPolicy (Just scope) facts = ApplicabilityOverrides $ M.fromList
  [ ( (c, scope)
    , ( curEarned r
      , FromScenario "transferable-counts"
          ("catalog transferability " <> renderTransferability (curTransferability r)
            <> " counts its " <> renderUnits (curEarned r) <> " earned units toward " <> renderScope scope)
      )
    )
  | (c, r) <- M.toList (cfUnits facts)
  , curTransferability r `elem` [TransferBoth, TransferCSU]
  ]

-- | Where an @--assume-listed-slot-units@ figure comes from.
data SlotUnitBasis
  = FixedCatalogUnits       -- ^ a course still to take: its fixed catalog units
  | TranscriptEarnedUnits   -- ^ a held course: its earned units on the counted transcript row
  deriving (Eq, Show)

-- | One @--assume-listed-slot-units@ figure, keyed by slot and course so a plan's slot assignment can be
-- matched against it after the solve.
data SlotUnitAssumption = SlotUnitAssumption
  { suaSlot :: SlotId
  , suaCourse :: CourseId
  , suaUnits :: HalfUnits
  , suaBasis :: SlotUnitBasis
  , suaProvenance :: Provenance
  } deriving (Eq, Show)

-- | The rule @--assume-listed-slot-units@ states, for every course a unit-counted slot lists: the course's
-- full units count toward that slot. A held course uses its earned units on the transcript (under the grade
-- policy), a course still to take its fixed catalog units. Anything else is a 'Left' naming why: variable,
-- unreadable, missing or conflicting units, disagreeing transcript rows, and a course held only through a
-- stated equivalence, which never borrows the catalog figure. A figure here is used only where no source
-- states the course's applicability to the slot.
listedSlotUnits :: GradePolicy -> Adapted -> M.Map (SlotId, CourseId) (Either Text SlotUnitAssumption)
listedSlotUnits policy adapted = M.fromList
  [ ((slotId s, c), figure (slotId s) c)
  | s <- adSlots adapted, isJust (slotMinUnits s), c <- S.toList (slotCodes s) ]
  where
    held = scenarioHeld policy adapted
    diags = adDiagnostics adapted
    counted c = [rowUnits r | r <- adTranscript adapted, rowCourse r == c, gradeCounts policy (rowGrade r)]
    unitConflict c = or [c' == c | SnapshotConflict c' FieldUnits _ _ _ _ <- diags]
    variable c = [(lo, hi) | VariableUnits c' lo hi _ <- diags, c' == c]
    unparsed c = or [c' == c | UnparsedUnits c' _ _ <- diags]
    figure sid c = case M.lookup c held of
      Just hc -> case (hcUnits hc, nub (map (fmap curEarned) (counted c))) of
        (_, []) -> Left "held only through a stated equivalence, with no earned units of its own; the Foothill catalog figure is not used for it"
        (Just r, [Just _]) -> Right (assume sid c (curEarned r) TranscriptEarnedUnits)
        (_, [Nothing]) -> Left "its counted transcript row has no exact half-unit earned figure"
        _ -> Left "its counted transcript rows disagree on earned units"
      Nothing
        | unitConflict c -> Left "loaded schedule snapshots disagree on its catalog units"
        | (lo, hi) : _ <- variable c ->
            Left ("variable catalog units (" <> renderUnits lo <> "-" <> renderUnits hi <> "); any single figure would be a guess")
        | unparsed c -> Left "its catalog unit text could not be read"
        | otherwise -> case M.lookup c (cfUnits (adCatalog adapted)) of
            Just r -> Right (assume sid c (curEarned r) FixedCatalogUnits)
            Nothing -> Left "no loaded schedule snapshot lists it, so it has no fixed catalog unit figure"
    assume sid c u basis = SlotUnitAssumption sid c u basis $ FromScenario "assume-listed-slot-units" $
      "slot " <> unSlot sid <> ", course " <> unCourse c <> ": the full " <> renderUnits u <> " "
        <> basisText basis <> " assumed to count toward this unit-counted slot, which lists the course; "
        <> "per-course caps, repeat or activity-family limits and equivalency are unverified"

basisText :: SlotUnitBasis -> Text
basisText basis = case basis of
  FixedCatalogUnits -> "fixed catalog units"
  TranscriptEarnedUnits -> "transcript earned units"

-- | The listed-slot figures a plan's slot assignment uses, held courses included.
exercisedSlotUnits :: [SlotUnitAssumption] -> PlanSolution -> [SlotUnitAssumption]
exercisedSlotUnits ambient sol =
  [a | a <- ambient, suaCourse a `elem` M.findWithDefault [] (suaSlot a) (solSlotAssignments sol)]

-- | Build the scenario. The only fact that can fail to resolve is a term cap; those errors name the term.
buildScenario :: SessionConfig -> Adapted -> Either [Text] Scenario
buildScenario cfg adapted = case buildScenarioDetailed cfg adapted (scopeGrants (scGrantScope cfg) adapted) (listedSlotUnits (scGradePolicy cfg) adapted) of
  Right scen -> Right scen
  Left errs -> Left [renderTermCapError t m | (t, m) <- NE.toList errs]

buildScenarioDetailed :: SessionConfig -> Adapted -> GrantScope -> M.Map (SlotId, CourseId) (Either Text SlotUnitAssumption)
                      -> Either (NonEmpty (TermId, Text)) Scenario
buildScenarioDetailed cfg adapted scope listed
  | not (null capErrors) = Left (NE.fromList capErrors)
  | otherwise = Right Scenario
      { scenHorizon = [(htTerm h, htSeason h) | h <- scHorizon cfg]
      , scenHeldCourses = scenarioHeld (scGradePolicy cfg) adapted
      , scenSlotGrants = gsApplied scope
      , scenQualifyingEarnedUnits = (figUnits (scQualifyingEarnedUnits cfg), qualifyingProvenance (scQualifyingEarnedUnits cfg))
      , scenDegreeUnitFloor = scDegreeUnitFloor cfg
      , scenTermCaps = M.fromList resolvedCaps
      , scenClearedChecks = scClearedChecks cfg
      , scenCommitments = scCommitments cfg
      , scenAllowedStatuses = scAllowedStatuses cfg
      , scenTBAPolicy = scTBAPolicy cfg
      , scenOfferingProjection = scOfferingProjection cfg
      , scenDoubleCount = scDoubleCount cfg
      , scenElectives = scElectives cfg
      , scenBareCoreqs = scBareCoreqs cfg
      , scenApplicability = applicability
      , scenGradePolicy = scGradePolicy cfg
      }
  where
    resolved = [(htTerm h, resolveTermCap (scTermCapSource cfg)) | h <- scHorizon cfg]
    capErrors = [(t, msg) | (t, Left msg) <- resolved]
    resolvedCaps = [(t, ExplicitTermCap u p) | (t, Right (u, p)) <- resolved]
    -- The listed-slot rule only adds slot-scoped figures; an override the caller configured wins.
    applicability
      | scAssumeListedSlotUnits cfg = ApplicabilityOverrides (M.union (configuredOverrides cfg)
          (M.fromList [ ((suaCourse a, ScopeSlot (suaSlot a)), (suaUnits a, suaProvenance a))
                      | Right a <- M.elems listed ]))
      | otherwise = scApplicability cfg

configuredOverrides :: SessionConfig -> M.Map (CourseId, UnitScope) (HalfUnits, Provenance)
configuredOverrides cfg = case scApplicability cfg of
  ApplicabilityOverrides m -> m
  FailOnUnknown -> M.empty

-- | Held courses: counted transcript rows, then stated equivalences. A transcript row carries units and a
-- source; an assumption's equivalence has neither. The row wins.
scenarioHeld :: GradePolicy -> Adapted -> M.Map CourseId HeldCourse
scenarioHeld policy adapted =
  M.union (heldFromTranscript policy (adTranscript adapted)) (aaHeld (adAssumptions adapted))

-- | The assumption line for the earned figure. It names the figure's own basis: a figure read off the audit
-- is not one the request stated.
qualifyingProvenance :: Figure -> Provenance
qualifyingProvenance earned = FromScenario "qualifying-earned-units"
  (renderUnits (figUnits earned) <> " earned units qualify toward the degree floor, " <> basisNote (figBasis earned))

-- | Assemble, compile, solve and validate in one go, with the full-horizon lp_solve driver.
runSession :: SessionConfig -> Adapted -> IO SessionResult
runSession cfg = runSessionWithSolver (solveProblemWith (scSolverConfig cfg)) cfg

-- | The iterative-horizon driver with an explicit engine and optional strict wall-clock budget.
runSessionIterative :: SolverEngine -> Maybe Double -> SessionConfig -> Adapted -> IO SessionResult
runSessionIterative engine budget cfg =
  runSessionWithSolver (\prob -> solveIterativeWithBudget budget engine prob) cfg

runSessionWithSolver :: (Problem -> IO SolveResult) -> SessionConfig -> Adapted -> IO SessionResult
runSessionWithSolver solver cfg adapted = case buildScenarioDetailed cfg adapted scope listed of
  Left errs ->
    let (t, msg) NE.:| _ = errs
    in pure (failed (map (uncurry renderTermCapError) (NE.toList errs)) (TermCapUnresolved t msg))
  Right scen -> case compileProblem (adCatalog adapted) (adSlots adapted) scen of
    Left err -> pure (failed [] (explainSlotError cfg listed err))
    Right prob -> do
      -- Clearances are scenario assumptions: put them in the problem's own assumption list so every
      -- consumer (including --json and planSummary) sees them, without changing any constraint.
      let prob' = prob { probAssumptions = nub (M.elems (scClearedChecks cfg) ++ probAssumptions prob) }
          ambient = ambientSlotUnits cfg adapted scen listed prob
      result <- solver prob'
      let checks =
            [ PlanCheck label sol (validateSolution prob' sol)
            | (label, sol) <- outcomePlans (srOutcome result)
            ]
      pure SessionResult
        { sessionDiagnostics = adDiagnostics adapted
        , sessionSetupErrors = []
        , sessionProblem = Right prob'
        , sessionSolve = Just result
        , sessionChecks = checks
        , sessionAssumptions = nub (probAssumptions prob' ++ usedApplicability cfg prob' ++ map suaProvenance ambient)
        , sessionSlotUnitAssumptions = ambient
        , sessionGrants = scope
        , sessionUnfillable = unfillableSlots (adCatalog adapted) (scClearedChecks cfg) prob
        , sessionClaim = Just (boundClaim (adCatalog adapted) (adSlots adapted) scen prob)
        }
  where
    scope = scopeGrants (scGrantScope cfg) adapted
    listed = listedSlotUnits (scGradePolicy cfg) adapted
    failed setup err = SessionResult
      { sessionDiagnostics = adDiagnostics adapted
      , sessionSetupErrors = setup
      , sessionProblem = Left err
      , sessionSolve = Nothing
      , sessionChecks = []
      , sessionAssumptions = []
      , sessionSlotUnitAssumptions = []
      , sessionGrants = scope
      , sessionUnfillable = []
      , sessionClaim = Nothing
      }

-- | The listed-slot figures the compile relied on: the slot's unit table holds the pair, the rule supplied
-- a figure, and neither a configured override nor the course's own record settled it first.
ambientSlotUnits :: SessionConfig -> Adapted -> Scenario -> M.Map (SlotId, CourseId) (Either Text SlotUnitAssumption)
                 -> Problem -> [SlotUnitAssumption]
ambientSlotUnits cfg adapted scen listed prob
  | not (scAssumeListedSlotUnits cfg) = []
  | otherwise =
      [ a | (sid, c) <- M.keys (probSlotUnits prob)
          , Just (Right a) <- [M.lookup (sid, c) listed]
          , not ((c, ScopeSlot sid) `M.member` configuredOverrides cfg)
          , Just r <- [unitRecordFor (adCatalog adapted) (scenHeldCourses scen) c]
          , not (sourced (M.lookup (ScopeSlot sid) (curScopedUnits r))) ]
  where
    sourced evidence = case evidence of
      Just (KnownApplicable _ _) -> True
      Just (KnownNotApplicable _) -> True
      _ -> False

-- | Point an unknown slot figure at the listed-slot rule only where the rule has a figure; otherwise say why
-- it does not apply, so variable or missing units and bare equivalences are never offered a blanket fix.
explainSlotError :: SessionConfig -> M.Map (SlotId, CourseId) (Either Text SlotUnitAssumption) -> CompileError -> CompileError
explainSlotError cfg listed err = case err of
  UnknownSlotApplicability sid c why -> UnknownSlotApplicability sid c (why <> hint sid c)
  other -> other
  where
    hint sid c = case M.lookup (sid, c) listed of
      Just (Right a)
        | not (scAssumeListedSlotUnits cfg) ->
            "; inspect: unit-counted slot " <> unSlot sid <> " lists " <> unCourse c <> " with "
              <> renderUnits (suaUnits a) <> " " <> basisText (suaBasis a)
              <> "; to assume those full units count toward the slot (a stated scenario assumption; caps and "
              <> "equivalency unverified), opt in with --assume-listed-slot-units (see plan-min --help)"
      Just (Left reason) ->
        "; --assume-listed-slot-units does not apply to it: " <> reason
          <> "; only an authoritative unit or applicability source can settle it"
      _ -> ""

-- | What a proven result may be called. A relaxation is a bound only once 'verifyRelaxes' has checked it
-- against a compiled reference; adding scenario assumptions never makes a model a relaxation.
data BoundClaim
  = ExactUnderAssumptions
  | VerifiedRelaxation Text      -- ^ the unrelaxed reference scenario 'verifyRelaxes' checked
  | UnverifiedRelaxation [Text]  -- ^ why no reference was checked
  | UnderProjectedOfferings [TermId]
    -- ^ exact but for these projected terms. A projection is an assumption about which courses run, not a
    -- relaxation: it can be stricter or looser than what the college publishes, so nothing bounds anything
  deriving (Eq, Show)

-- | Only unnamed elective slack over a concrete pool has a compilable reference: the same scenario with
-- electives limited to that pool. Ignored meetings stand for unknown timetables. A model whose only
-- departure from exact is its projected terms is claimed as such, under 'UnderProjectedOfferings'.
boundClaim :: CatalogFacts -> [RequirementSlot] -> Scenario -> Problem -> BoundClaim
boundClaim facts slots scen prob = case probModelKind prob of
  ExactModel -> ExactUnderAssumptions
  RelaxedModel _ rels
    | all electiveOnly (NE.toList rels)
    , RelaxedElectiveSlack (RefConcretePool pool prov) <- scenElectives scen ->
        case compileProblem facts slots scen { scenElectives = ConcreteElectives pool prov } of
          Left err -> UnverifiedRelaxation ["the reference scenario does not compile: " <> tshow err]
          Right ref -> case verifyRelaxes ref prob of
            Right () -> VerifiedRelaxation
              ("the same scenario without unnamed elective slack, electives limited to a concrete pool of "
                 <> tshow (S.size pool) <> " course(s)")
            Left errs -> UnverifiedRelaxation errs
    | all projectedOnly (NE.toList rels) ->
        UnderProjectedOfferings (concat [ts | RelaxedSectionConflicts ts <- NE.toList rels])
    | otherwise -> UnverifiedRelaxation (case concatMap unverifiable (NE.toList rels) of
        [] -> ["no compilable reference scenario"]
        whys -> whys)
  where
    electiveOnly r = case r of
      RelaxedUnnamedElectiveUnits _ -> True
      _ -> False
    projectedOnly r = case r of
      RelaxedSectionConflicts _ -> True
      _ -> False
    unverifiable r = case r of
      RelaxedUnnamedElectiveUnits _ -> []
      RelaxedUnresolvedMeetings ts ->
        ["unresolved meetings ignored in " <> renderTermList ts <> " have unknown real times, so no reference can be compiled"]
      RelaxedSectionConflicts ts ->
        ["projected terms " <> renderTermList ts <> " have no timetable, so no reference can be compiled"]

-- | The one sentence a result may carry. Only a proven optimum of a verified relaxation is a bound, and a
-- returned plan of a relaxation is never itself called a bound or a plan of the reference.
claimText :: BoundClaim -> SolveOutcome -> Text
claimText claim outcome = case (outcome, claim) of
  (ProvenOptimal sol _, ExactUnderAssumptions) ->
    "optimal under the stated assumptions: completion quarter " <> tshow (solCompletionQuarter sol)
      <> " with " <> renderUnits (solAttemptedUnits sol) <> " attempted units is the minimum for this scenario within the horizon"
  (ProvenOptimal sol _, VerifiedRelaxation ref) ->
    "lower bound relative to the unrelaxed scenario under the same stated assumptions (reference: " <> ref
      <> "; checked by verifyRelaxes): no plan of the reference completes before quarter "
      <> tshow (solCompletionQuarter sol) <> ", or in it with fewer than " <> renderUnits (solAttemptedUnits sol)
      <> " attempted units; the returned plan(s) solve the relaxation and are not plans of the reference"
  (ProvenOptimal _ _, UnverifiedRelaxation whys) ->
    "optimum of a modeled relaxation whose reference is not verified (" <> T.intercalate "; " whys
      <> "); no bound on the unrelaxed scenario is claimed"
  (ProvenOptimal sol _, UnderProjectedOfferings ts) ->
    "optimal under projected offerings: completion quarter " <> tshow (solCompletionQuarter sol)
      <> " with " <> renderUnits (solAttemptedUnits sol)
      <> " attempted units is the minimum for this scenario within the horizon, under the stated assumptions and "
      <> projectionCaveat ts
  (FeasibleNotProvenOptimal _ _, UnderProjectedOfferings ts) ->
    "a feasible plan under projected offerings, not proven optimal, under the stated assumptions and "
      <> projectionCaveat ts
  (ProvenInfeasible _, UnderProjectedOfferings ts) ->
    "infeasible within the horizon under projected offerings, under the stated assumptions and "
      <> projectionCaveat ts
  (FeasibleNotProvenOptimal _ _, ExactUnderAssumptions) ->
    "a feasible plan under the stated assumptions, not proven optimal"
  (FeasibleNotProvenOptimal _ _, _) ->
    "a feasible plan of the relaxation only, not proven optimal: neither a lower bound nor a plan of the unrelaxed scenario"
  (ProvenInfeasible _, ExactUnderAssumptions) ->
    "infeasible within the horizon under the stated assumptions"
  (ProvenInfeasible _, VerifiedRelaxation ref) ->
    "the verified relaxation is infeasible within the horizon, so the unrelaxed scenario (" <> ref
      <> ") is too, under the same stated assumptions"
  (ProvenInfeasible _, UnverifiedRelaxation whys) ->
    "the modeled relaxation is infeasible within the horizon; its reference is not verified ("
      <> T.intercalate "; " whys <> "), so nothing is claimed about the unrelaxed scenario"
  (Unknown _, _) -> "none: the solver stopped without a plan or a proof"
  (SolverFailure _, _) -> "none: solver failure"

-- | What every claim about a projected horizon carries: which terms are projected, and what that leaves open.
projectionCaveat :: [TermId] -> Text
projectionCaveat ts =
  "the course lists projected for " <> renderTermList ts
    <> "; a projected term has no sections, seats or meeting times, so this is not a verified schedule, and a "
    <> "projection can be stricter or looser than what the college actually runs"

-- | Only the ambiguities an override actually resolved count as relied-on assumptions.
usedApplicability :: SessionConfig -> Problem -> [Provenance]
usedApplicability cfg prob = case scApplicability cfg of
  ApplicabilityOverrides overrides ->
    [prov | ((c, _), (_, prov)) <- M.toList overrides, c `S.member` probPlannable prob]
  FailOnUnknown -> []

outcomePlans :: SolveOutcome -> [(Text, PlanSolution)]
outcomePlans outcome = case outcome of
  ProvenOptimal sol ties ->
    ("optimum", sol) : [("tie " <> tshow i, tie) | (i, tie) <- zip [1 :: Int ..] ties]
  FeasibleNotProvenOptimal sol _ -> [("incumbent", sol)]
  ProvenInfeasible _ -> []
  Unknown _ -> []
  SolverFailure _ -> []

-- | Compact human-readable text for the CLI.
planSummary :: SessionResult -> Text
planSummary result = T.intercalate "\n" $ case sessionProblem result of
  Left err
    | not (null (sessionSetupErrors result)) ->
        ["scenario setup failed:"] ++ map ("  - " <>) (sessionSetupErrors result) ++ [diagnosticsLine result]
    | otherwise ->
        ["compile error: " <> renderCompileError err, "ties: n/a (no compiled problem)"]
          ++ renderIgnoredGrants result ++ [diagnosticsLine result]
  Right prob -> case sessionSolve result of
    Nothing -> ["compile error: no solve result", diagnosticsLine result]
    Just solved -> case mainSolution (srOutcome solved) of
      Nothing ->
        [ "outcome: " <> renderOutcome (srOutcome solved)
        , "model: " <> renderModelKind (srModelKind solved)
        , claimLine result solved
        , tiesLine (srOutcome solved)
        ] ++ renderCommitments prob Nothing
          ++ renderUnfillable result
          ++ renderAssumptions result
          ++ renderIgnoredGrants result
          ++ renderSlotUnitAssumptions result solved
          ++ [diagnosticsLine result]
      Just sol ->
        [ "outcome: " <> renderOutcome (srOutcome solved)
        , "model: " <> renderModelKind (srModelKind solved)
        , claimLine result solved
        , unitsLine sol
        , tiesLine (srOutcome solved)
        ] ++ renderTerms prob sol
          ++ renderCommitments prob (Just sol)
          ++ renderSlots sol
          ++ renderAssumptions result
          ++ renderIgnoredGrants result
          ++ renderSlotUnitAssumptions result solved
          ++ [validationLine result, diagnosticsLine result]

claimLine :: SessionResult -> SolveResult -> Text
claimLine result solved =
  "claim: " <> maybe "none" (`claimText` srOutcome solved) (sessionClaim result)

-- | The figures the model relied on, then exactly which of them each returned plan assigns.
renderSlotUnitAssumptions :: SessionResult -> SolveResult -> [Text]
renderSlotUnitAssumptions result solved = case sessionSlotUnitAssumptions result of
  [] -> []
  ambient ->
    [ "listed-slot-unit assumptions (--assume-listed-slot-units; stated scenario assumptions, not verified facts):"
    , "  in the model (" <> tshow (length ambient) <> "): each shapes the feasible set the claim covers, "
        <> "whether or not a returned plan assigns it"
    ] ++ map (("    - " <>) . renderSlotUnit) ambient
      ++ [ "  exercised by " <> T.intercalate ", " labels <> ": "
             <> case used of
                  [] -> "none"
                  _ -> T.intercalate "; " (map renderSlotUnit used)
         | (used, labels) <- exercisedGroups ambient ]
      ++ [ "  exercised lists cover the returned plans only; " <> enumerationWarning
         | ProvenOptimal _ _ <- [srOutcome solved] ]
  where
    -- Plans that use the same figures share a line; every returned plan's label appears exactly once.
    exercisedGroups ambient =
      let perPlan = [(exercisedSlotUnits ambient (checkPlan check), checkLabel check) | check <- sessionChecks result]
      in [(used, [l | (u, l) <- perPlan, u == used]) | used <- nub (map fst perPlan)]

renderSlotUnit :: SlotUnitAssumption -> Text
renderSlotUnit a =
  "slot " <> unSlot (suaSlot a) <> " / " <> unCourse (suaCourse a) <> ": " <> renderUnits (suaUnits a)
    <> " " <> basisText (suaBasis a)

mainSolution :: SolveOutcome -> Maybe PlanSolution
mainSolution outcome = case outcome of
  ProvenOptimal sol _ -> Just sol
  FeasibleNotProvenOptimal sol _ -> Just sol
  ProvenInfeasible _ -> Nothing
  Unknown _ -> Nothing
  SolverFailure _ -> Nothing

unitsLine :: PlanSolution -> Text
unitsLine sol =
  "units: attempted " <> renderUnits (solAttemptedUnits sol)
    <> ", earned " <> renderUnits (solEarnedUnits sol)
    <> ", degree-floor " <> maybe "n/a" renderUnits (solDegreeFloorUnits sol)

-- | A projected term says so on its own line: its courses carry no CRN because it has no sections.
renderTerms :: Problem -> PlanSolution -> [Text]
renderTerms prob sol = "terms:" : concatMap one (zip [1 :: Int ..] (solTerms sol))
  where
    projected t = case M.lookup t (probOfferings prob) of
      Just (CourseProjected _) -> " (projected)"
      _ -> ""
    registered t pc = fmap fst (M.lookup (pcCourse pc) (pinnedCourses prob)) == Just t
    one (i, pt) =
      let courses = [renderCourse pc <> (if registered (ptTerm pt) pc then " registered" else "") | pc <- ptCourses pt]
          pieces = courses ++ [renderUnits (ptElectiveSlack pt) <> " units elective slack" | ptElectiveSlack pt /= 0]
      in [ "  " <> tshow i <> ". " <> unTerm (ptTerm pt) <> projected (ptTerm pt) <> ": "
             <> (if null pieces then "(empty)" else T.intercalate ", " pieces) ]

renderCourse :: PlannedCourse -> Text
renderCourse pc =
  unCourse (pcCourse pc)
    <> maybe "" (\crn -> " (CRN " <> unCrn crn <> ")") (pcCrn pc)
    <> " " <> renderUnits (pcAttempted pc) <> "u"

-- | The stated sections a run planned around; empty when nothing compiled or none was stated.
sessionCommitments :: SessionResult -> [CommittedSection]
sessionCommitments = either (const []) probCommitted . sessionProblem

-- | One term that holds a commitment: what a plan carries in it, what it would carry if every waitlisted
-- seat in it opened, and the term's cap as stated.
data CommittedLoad = CommittedLoad
  { clTerm :: TermId
  , clPlanned :: HalfUnits       -- ^ the plan's courses, and a registration for a course already held
  , clIfWaitlisted :: HalfUnits  -- ^ 'clPlanned' plus the waitlisted sections' units, where known
  , clCap :: HalfUnits
  } deriving (Eq, Show)

-- | 'committedLoads' of the run's main plan; empty when there is none.
sessionCommittedLoads :: SessionResult -> [CommittedLoad]
sessionCommittedLoads result = case (sessionProblem result, sessionSolve result >>= mainSolution . srOutcome) of
  (Right prob, Just sol) -> committedLoads prob sol
  _ -> []

committedLoads :: Problem -> PlanSolution -> [CommittedLoad]
committedLoads prob sol =
  [ CommittedLoad t planned (planned + waitlisted) (M.findWithDefault 0 t (probTermCaps prob) + reserved)
  | t <- nub (map csTerm (probCommitted prob))
  , let here = [c | c <- probCommitted prob, csTerm c == t]
        -- a registration for a held course is in no plan: the compile took its units off the cap instead
        reserved = sum [u | c <- here, csStanding c == Registered, not (csCounted c), Just u <- [csAttempted c]]
        waitlisted = sum [u | c <- here, csStanding c == Waitlisted, Just u <- [csAttempted c]]
        planned = reserved + sum [sum (map pcAttempted (ptCourses pt)) + max 0 (ptElectiveSlack pt) | pt <- solTerms sol, ptTerm pt == t]
  ]

-- | What the request stated the student already holds, what each means for the plan, and what a reader
-- should check. With a plan, each such term's load with and without its waitlisted sections.
renderCommitments :: Problem -> Maybe PlanSolution -> [Text]
renderCommitments prob plan = case probCommitted prob of
  [] -> []
  held ->
    "commitments (stated in the planning request and matched by CRN to the schedule read for their quarter; their times and seats are that reading's, as old as it is):"
      : concatMap line held ++ maybe [] (map load . committedLoads prob) plan
  where
    line c =
      ( "  - " <> unTerm (csTerm c) <> " " <> standing c <> ": " <> unCourse (csCourse c)
          <> " (CRN " <> unCrn (csCrn c) <> ")" <> maybe ", units not fixed by any loaded snapshot" (\u -> " " <> renderUnits u <> "u") (csAttempted c)
          <> "; " <> meaning c )
        : ["      note: " <> renderCommitmentNote n | n <- csNotes c]
    standing c = case csStanding c of
      Registered -> "registered"
      Waitlisted -> "waitlisted"
    meaning c = case (csStanding c, csCounted c) of
      (Registered, True) -> "in every plan, in this section"
      (Registered, False) -> "in no plan as a course: it reserves its time and its units in the term"
      (Waitlisted, _) -> "in no plan and counted toward nothing: its times are kept free, and the course is not planned in this term"
    load l =
      "  " <> unTerm (clTerm l) <> " units: " <> renderUnits (clPlanned l) <> " of a cap of " <> renderUnits (clCap l)
        <> (if clIfWaitlisted l /= clPlanned l
              then "; " <> renderUnits (clIfWaitlisted l) <> " if the waitlisted seat opens"
                     <> (if clIfWaitlisted l > clCap l then ", which is over the cap" else "")
              else "")

renderCommitmentNote :: CommitmentNote -> Text
renderCommitmentNote note = case note of
  PrerequisiteNotShown why -> "prerequisite not shown as met: " <> why <> "; the commitment is kept as stated"
  OverlapsCommitted crn -> "its published meeting times overlap CRN " <> unCrn crn <> ", which the request also states"
  MeetingTimeUnresolved -> "it has a meeting with no published time, so no conflict with it could be checked"
  AlreadyHeld -> "the record already counts this course"

renderSlots :: PlanSolution -> [Text]
renderSlots sol
  | M.null assignments = ["slots: none"]
  | otherwise = "slots:" : [ "  " <> unSlot sid <> ": " <> (if null cs then "(none)" else T.intercalate ", " (map unCourse cs))
                           | (sid, cs) <- M.toList assignments ]
  where assignments = solSlotAssignments sol

renderAssumptions :: SessionResult -> [Text]
renderAssumptions result = case sessionAssumptions result of
  [] -> ["assumptions: none"]
  provs -> "assumptions:" : map ("  - " <>) (map renderProvenance provs)

-- | The stated grants the model left out, so no reader takes their credit as applied.
renderIgnoredGrants :: SessionResult -> [Text]
renderIgnoredGrants result = case gsIgnored scope of
  [] -> []
  ignored -> header (length ignored) : map line ignored
  where
    scope = sessionGrants result
    why = "the chosen requirements have no such slot, so the grant counts toward nothing and no claim relies on it"
    header n
      | null (gsApplied scope) = "ignored grants: all " <> tshow n <> " stated; " <> why <> ":"
      | otherwise = "ignored grants: " <> tshow n <> " of " <> tshow (n + length (gsApplied scope)) <> " stated; " <> why <> ":"
    line g =
      "  - slot " <> unSlot (igSlot g) <> ", stated by " <> igStatedBy g
        <> (if igCount g > 1 then " (" <> tshow (igCount g) <> " times)" else "")

-- | Why more quarters of the same snapshots would not help, where the compiled problem shows it.
renderUnfillable :: SessionResult -> [Text]
renderUnfillable result = case sessionUnfillable result of
  [] -> []
  slots ->
    ("slots the loaded snapshots cannot fill (" <> tshow (length slots) <> "): each needs more than the courses that can be taken or are held supply, so more quarters of the same snapshots cannot help")
      : map line slots
  where
    line s = "  - " <> renderUnfillableSlot s

-- | One unfillable slot and what keeps its courses out of reach, at most six of them spelled out.
renderUnfillableSlot :: UnfillableSlot -> Text
renderUnfillableSlot s =
  unSlot (usSlot s) <> ": "
    <> (if null (usBlocked s) then "it lists fewer courses than it needs" else T.intercalate "; " (map course (take shown (usBlocked s))))
    <> (if length (usBlocked s) > shown then "; and " <> tshow (length (usBlocked s) - shown) <> " more" else "")
  where
    shown = 6
    course b = unCourse (bcCourse b) <> case (bcNeedsClearance b, bcWaitsOn b) of
      ([], []) -> " is not plannable (no loaded snapshot gives it fixed units, or an unverified corequisite keeps it out)"
      (keys@(_ : _), _) -> " needs a stated clearance: " <> T.intercalate ", " (map unKey keys)
      ([], waits) -> " waits on " <> T.intercalate " and on " (map wait waits)
    wait (waiver, courses) =
      "a prerequisite none of whose courses can be taken (" <> T.intercalate ", " (map unCourse courses) <> ")"
        <> maybe "" (\k -> ", which stating the clearance " <> unKey k <> " waives") waiver

validationLine :: SessionResult -> Text
validationLine result =
  let checks = sessionChecks result
      invalid = length [() | c <- checks, Left _ <- [checkVerdict c]]
  in "validation: " <> tshow (length checks) <> " plan(s) checked, " <> tshow invalid <> " invalid"

diagnosticsLine :: SessionResult -> Text
diagnosticsLine result = "diagnostics: " <> tshow (length (sessionDiagnostics result))

-- | The tie list is what the backend returned. 'enumerateTies' has a cap and can stop on timeout or
-- solver error, and 'ProvenOptimal' carries no completeness flag, so no caller may present the list as
-- the total number of optima.
enumerationWarning :: Text
enumerationWarning = "enumeration may be incomplete (cap or early stop)"

tiesLine :: SolveOutcome -> Text
tiesLine outcome = case outcome of
  ProvenOptimal _ ties ->
    "ties: " <> tshow (length ties) <> " other optimal plan(s) returned; " <> enumerationWarning
  FeasibleNotProvenOptimal _ _ -> "ties: unknown (optimality not proven)"
  ProvenInfeasible _ -> "ties: n/a (no proven optimum)"
  Unknown _ -> "ties: n/a (no proven optimum)"
  SolverFailure _ -> "ties: n/a (no proven optimum)"

renderOutcome :: SolveOutcome -> Text
renderOutcome outcome = case outcome of
  ProvenOptimal sol ties ->
    "proven optimal, completion quarter " <> tshow (solCompletionQuarter sol)
      <> "; returned " <> tshow (1 + length ties) <> " plan(s) at the proven optimum; "
      <> enumerationWarning
  FeasibleNotProvenOptimal sol bounds ->
    "feasible but not proven optimal, completion quarter " <> tshow (solCompletionQuarter sol)
      <> " (" <> obStopReason bounds <> ")"
  ProvenInfeasible reasons -> "proven infeasible: " <> T.intercalate "; " reasons
  Unknown why -> "unknown: " <> why
  SolverFailure why -> "solver failure: " <> why

renderModelKind :: ModelKind -> Text
renderModelKind kind = case kind of
  ExactModel -> "exact model"
  RelaxedModel ref rels ->
    "relaxed model (reference: " <> renderReference ref <> "; relaxations: "
      <> T.intercalate "; " (map renderRelaxation (NE.toList rels)) <> ")"

renderReference :: BoundReference -> Text
renderReference ref = case ref of
  RefExactSameScenario -> "exact same scenario"
  RefWithElectiveUniverse universe -> "elective universe " <> renderElectiveReference universe

renderElectiveReference :: ElectiveReference -> Text
renderElectiveReference ref = case ref of
  RefAnyNonSlotCourse -> "any non-slot course"
  RefConcretePool pool prov -> renderProvenance prov <> " over " <> tshow (S.size pool) <> " course(s)"

renderRelaxation :: Relaxation -> Text
renderRelaxation relaxation = case relaxation of
  RelaxedUnnamedElectiveUnits perTerm ->
    "unnamed elective units" <> (if M.null perTerm then "" else " in " <> renderTermList (M.keys perTerm))
  RelaxedUnresolvedMeetings terms -> "unresolved meetings admitted in " <> renderTermList terms
  RelaxedSectionConflicts terms -> "section conflicts ignored in " <> renderTermList terms

renderTermList :: [TermId] -> Text
renderTermList = T.intercalate ", " . map unTerm

renderProvenance :: Provenance -> Text
renderProvenance prov = case prov of
  FromSource path note -> "source " <> T.pack path <> ": " <> note
  FromAlias note original inner ->
    "alias " <> unCourse original <> " (" <> note <> ") from " <> renderProvenance inner
  FromHistoricalTerm source target inner ->
    "projected " <> unTerm source <> " -> " <> unTerm target <> " from " <> renderProvenance inner
  FromScenario rule note -> rule <> ": " <> note

renderUnits :: HalfUnits -> Text
renderUnits (HalfUnits n)
  | even n = tshow (n `div` 2)
  | otherwise = tshow (n `div` 2) <> ".5"

renderCompileError :: CompileError -> Text
renderCompileError err = case err of
  CommitmentRejected why -> renderHoldError why
  _ -> T.pack (show err)

renderTermCapError :: TermId -> Text -> Text
renderTermCapError t msg = unTerm t <> ": " <> msg

renderScope :: UnitScope -> Text
renderScope scope = case scope of
  ScopeDegreeFloor label -> "the degree floor " <> label
  ScopeSlot sid -> "slot " <> unSlot sid

renderTransferability :: Transferability -> Text
renderTransferability t = case t of
  TransferBoth -> "Both"
  TransferCSU -> "CSU"
  TransferNone -> "None"
  TransferPending -> "Pending"
  TransferMissing -> "missing"
  TransferOther raw -> raw

unCourse :: CourseId -> Text
unCourse (CourseId t) = t

unTerm :: TermId -> Text
unTerm (TermId t) = t

unSlot :: SlotId -> Text
unSlot (SlotId t) = t

unCrn :: Crn -> Text
unCrn (Crn t) = t

unKey :: ClearanceKey -> Text
unKey (ClearanceKey t) = t

tshow :: Show a => a -> Text
tshow = T.pack . show
