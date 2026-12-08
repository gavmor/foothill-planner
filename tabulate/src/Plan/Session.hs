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
  , buildScenario
  , runSession
  , planSummary
    -- * Helpers shared with the executable and the tests
  , transferableCountsPolicy
  , renderUnits, renderModelKind, renderProvenance
  ) where

import Data.List (nub)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T

import Plan.Adapt (AdaptDiagnostic, Adapted (..), AdaptedAssumptions (..), heldFromTranscript)
import Plan.Compile (CompileError (..), compileProblem)
import Plan.Facts
import Plan.IR
import Plan.Scenario
import Plan.Solve (LpSolveConfig, solveProblemWith)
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
  , scQualifyingEarnedUnits :: HalfUnits                -- ^ earned units that already count toward the floor
  , scTermCapSource :: TermCapSource                    -- ^ the same source for every term in the horizon
  , scDoubleCount :: DoubleCountPolicy
  , scElectives :: ElectivePolicy
  , scBareCoreqs :: BareCoreqPolicy
  , scApplicability :: ApplicabilityPolicy
  , scGradePolicy :: GradePolicy
  , scAllowedStatuses :: Set SectionEligibility
  , scTBAPolicy :: TBAPolicy
  , scOfferingProjection :: OfferingProjection
  , scSolverConfig :: LpSolveConfig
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
  } deriving (Eq, Show)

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

-- | Build the scenario. The only fact that can fail to resolve is a term cap; those errors name the term.
buildScenario :: SessionConfig -> Adapted -> Either [Text] Scenario
buildScenario cfg adapted = case buildScenarioDetailed cfg adapted of
  Right scen -> Right scen
  Left errs -> Left [renderTermCapError t m | (t, m) <- NE.toList errs]

buildScenarioDetailed :: SessionConfig -> Adapted -> Either (NonEmpty (TermId, Text)) Scenario
buildScenarioDetailed cfg adapted
  | not (null capErrors) = Left (NE.fromList capErrors)
  | otherwise = Right Scenario
      { scenHorizon = [(htTerm h, htSeason h) | h <- scHorizon cfg]
      , scenHeldCourses = held
      , scenSlotGrants = grants
      , scenQualifyingEarnedUnits = (scQualifyingEarnedUnits cfg, qualifyingProvenance (scQualifyingEarnedUnits cfg))
      , scenDegreeUnitFloor = scDegreeUnitFloor cfg
      , scenTermCaps = M.fromList resolvedCaps
      , scenClearedChecks = M.empty
      , scenAllowedStatuses = scAllowedStatuses cfg
      , scenTBAPolicy = scTBAPolicy cfg
      , scenOfferingProjection = scOfferingProjection cfg
      , scenDoubleCount = scDoubleCount cfg
      , scenElectives = scElectives cfg
      , scenBareCoreqs = scBareCoreqs cfg
      , scenApplicability = scApplicability cfg
      , scenGradePolicy = scGradePolicy cfg
      }
  where
    transcriptHeld = heldFromTranscript (scGradePolicy cfg) (adTranscript adapted)
    -- A transcript row carries units and a source; an assumption's equivalence has neither. The row wins.
    held = M.union transcriptHeld (aaHeld (adAssumptions adapted))
    grants = aaGrants (adAssumptions adapted)
    resolved = [(htTerm h, resolveTermCap (scTermCapSource cfg)) | h <- scHorizon cfg]
    capErrors = [(t, msg) | (t, Left msg) <- resolved]
    resolvedCaps = [(t, ExplicitTermCap u p) | (t, Right (u, p)) <- resolved]

qualifyingProvenance :: HalfUnits -> Provenance
qualifyingProvenance n = FromScenario "qualifying-earned-units"
  ("the planning request states " <> renderUnits n <> " earned units qualify toward the degree floor")

-- | Assemble, compile, solve and validate in one go.
runSession :: SessionConfig -> Adapted -> IO SessionResult
runSession cfg adapted = case buildScenarioDetailed cfg adapted of
  Left errs ->
    let (t, msg) NE.:| _ = errs
    in pure SessionResult
      { sessionDiagnostics = adDiagnostics adapted
      , sessionSetupErrors = map (uncurry renderTermCapError) (NE.toList errs)
      , sessionProblem = Left (TermCapUnresolved t msg)
      , sessionSolve = Nothing
      , sessionChecks = []
      , sessionAssumptions = []
      }
  Right scen -> case compileProblem (adCatalog adapted) (adSlots adapted) scen of
    Left err -> pure SessionResult
      { sessionDiagnostics = adDiagnostics adapted
      , sessionSetupErrors = []
      , sessionProblem = Left err
      , sessionSolve = Nothing
      , sessionChecks = []
      , sessionAssumptions = []
      }
    Right prob -> do
      result <- solveProblemWith (scSolverConfig cfg) prob
      let checks =
            [ PlanCheck label sol (validateSolution prob sol)
            | (label, sol) <- outcomePlans (srOutcome result)
            ]
      pure SessionResult
        { sessionDiagnostics = adDiagnostics adapted
        , sessionSetupErrors = []
        , sessionProblem = Right prob
        , sessionSolve = Just result
        , sessionChecks = checks
        , sessionAssumptions = nub (probAssumptions prob ++ usedApplicability cfg prob)
        }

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
    | otherwise -> ["compile error: " <> renderCompileError err, diagnosticsLine result]
  Right _ -> case sessionSolve result of
    Nothing -> ["compile error: no solve result", diagnosticsLine result]
    Just solved -> case mainSolution (srOutcome solved) of
      Nothing ->
        [ "outcome: " <> renderOutcome (srOutcome solved)
        , "model: " <> renderModelKind (srModelKind solved)
        ] ++ renderAssumptions result ++ [diagnosticsLine result]
      Just sol ->
        [ "outcome: " <> renderOutcome (srOutcome solved)
        , "model: " <> renderModelKind (srModelKind solved)
        , unitsLine sol
        ] ++ renderTerms sol
          ++ renderSlots sol
          ++ renderAssumptions result
          ++ [validationLine result, diagnosticsLine result]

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

renderTerms :: PlanSolution -> [Text]
renderTerms sol = "terms:" : concatMap one (zip [1 :: Int ..] (solTerms sol))
  where
    one (i, pt) =
      let courses = map renderCourse (ptCourses pt)
          pieces = courses ++ [renderUnits (ptElectiveSlack pt) <> " units elective slack" | ptElectiveSlack pt /= 0]
      in [ "  " <> tshow i <> ". " <> unTerm (ptTerm pt) <> ": "
             <> (if null pieces then "(empty)" else T.intercalate ", " pieces) ]

renderCourse :: PlannedCourse -> Text
renderCourse pc =
  unCourse (pcCourse pc)
    <> maybe "" (\crn -> " (CRN " <> unCrn crn <> ")") (pcCrn pc)
    <> " " <> renderUnits (pcAttempted pc) <> "u"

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

validationLine :: SessionResult -> Text
validationLine result =
  let checks = sessionChecks result
      invalid = length [() | c <- checks, Left _ <- [checkVerdict c]]
  in "validation: " <> tshow (length checks) <> " plan(s) checked, " <> tshow invalid <> " invalid"

diagnosticsLine :: SessionResult -> Text
diagnosticsLine result = "diagnostics: " <> tshow (length (sessionDiagnostics result))

renderOutcome :: SolveOutcome -> Text
renderOutcome outcome = case outcome of
  ProvenOptimal sol ties ->
    "proven optimal, completion quarter " <> tshow (solCompletionQuarter sol)
      <> ", " <> tshow (1 + length ties) <> " optimal plan(s)"
  FeasibleNotProvenOptimal sol _ ->
    "feasible but not proven optimal, completion quarter " <> tshow (solCompletionQuarter sol)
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
renderCompileError = T.pack . show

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

tshow :: Show a => a -> Text
tshow = T.pack . show
