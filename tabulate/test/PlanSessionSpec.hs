{-# LANGUAGE OverloadedStrings #-}
-- | Plan.Session: one end-to-end run on the Terrence fixture, the fail-closed path, scenario provenance,
-- and the CLI summary.
module PlanSessionSpec (planSessionTests) where

import qualified Data.Map.Strict as M
import Data.List (sort)
import qualified Data.Set as S
import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase, (@?=))

import Capacity (Capacity, defaultRules, estimateCapacity, loads)
import qualified Data.List.NonEmpty as NE
import Plan.Adapt (AdaptDiagnostic (..), Adapted (..), AdaptedAssumptions (..), SnapshotField (..), TranscriptRow (..))
import Plan.CLI (clearancesFromOpts, parseOpts)
import Plan.Compile (CompileError (..), compileProblem)
import Plan.Facts
import Plan.IR
import Plan.Scenario
import Plan.Session
import Plan.Solve (LpSolveConfig (..), SolverEngine (..), buildModel, defaultLpSolveConfig, modelSize)
import Plan.Validate (validateSolution)
import PlanAdaptSpec (adaptFixture)

-- Fixture plumbing ------------------------------------------------------------------------------------

fixtureName, fixtureSlug :: String
fixtureName = "terrence-ngo-nearly-done"
fixtureSlug = "film-television-electronic-media-ast"

degree :: UnitScope
degree = ScopeDegreeFloor "AS Transfer Degree - FH"

solverConfig :: LpSolveConfig
solverConfig = defaultLpSolveConfig
  { lpSolverCommand = "/usr/bin/lp_solve"
  , lpTimeLimitSeconds = Just 30
  }

unnamedSlack :: ElectivePolicy
unnamedSlack = RelaxedElectiveSlack (RefConcretePool S.empty
  (FromScenario "unnamed-elective-slack" "the test allows unnamed free-elective units; a lower bound"))

terrenceConfig :: Capacity -> ApplicabilityPolicy -> SessionConfig
terrenceConfig capacity applicability = SessionConfig
  { scHorizon = [HorizonTerm (TermId "2027W") Winter True, HorizonTerm (TermId "2027S") Spring True]
  , scDegreeUnitFloor = Just (180, degree)
  , scQualifyingEarnedUnits = 158
  , scTermCapSource = FromCapacityHeuristic capacity
  , scClearedChecks = M.empty
  , scDoubleCount = DoubleCountPolicy True S.empty []
  , scElectives = unnamedSlack
  , scBareCoreqs = RejectUnverifiedBareCoreq
  , scApplicability = applicability
  , scAssumeListedSlotUnits = False
  , scGradePolicy = GradePolicy False False False
  , scAllowedStatuses = S.singleton OpenSection
  , scTBAPolicy = RejectUnresolvedMeetings
  , scOfferingProjection = ExactSchedulesOnly
  , scSolverConfig = solverConfig
  }

-- | The fixture with the transferable-counts assumption, solved.
terrenceSolved :: IO SessionResult
terrenceSolved = do
  (adapted, _, transcript) <- adaptFixture fixtureName fixtureSlug
  let capacity = estimateCapacity defaultRules (loads transcript)
      cfg = terrenceConfig capacity (transferableCountsPolicy (Just degree) (adCatalog adapted))
  runSession cfg adapted

-- | The same fixture through the iterative-horizon driver with an explicit budget.
terrenceSolvedIterative :: IO SessionResult
terrenceSolvedIterative = do
  (adapted, _, transcript) <- adaptFixture fixtureName fixtureSlug
  let capacity = estimateCapacity defaultRules (loads transcript)
      cfg = terrenceConfig capacity (transferableCountsPolicy (Just degree) (adCatalog adapted))
  runSessionIterative (EngineLpSolve solverConfig) (Just 30) cfg adapted

-- Tests ------------------------------------------------------------------------------------------------

planSessionTests :: TestTree
planSessionTests = testGroup "Plan.Session"
  [ testCase "terrence-ngo-nearly-done plans end to end under the transferable-counts assumption" $ do
      result <- terrenceSolved
      problem <- either (assertFailure . ("compile: " ++) . show) pure (sessionProblem result)
      case sessionSolve result of
        Nothing -> assertFailure "no solve result after a successful compile"
        Just solved -> case srOutcome solved of
          ProvenOptimal plan ties -> do
            assertEqual "completion quarter" 1 (solCompletionQuarter plan)
            assertEqual "attempted half-units" 22 (solAttemptedUnits plan)
            assertEqual "earned half-units" 22 (solEarnedUnits plan)
            assertEqual "degree-floor half-units" (Just 22) (solDegreeFloorUnits plan)
            mapM_ (\p -> validateSolution problem p @?= Right ()) (plan : ties)
          ProvenInfeasible reasons -> assertFailure ("the compiled problem is infeasible: " ++ show reasons)
          FeasibleNotProvenOptimal plan _ -> assertFailure ("stopped early: " ++ show plan)
          Unknown why -> assertFailure ("solver unknown: " ++ T.unpack why)
          SolverFailure why -> assertFailure ("solver failure: " ++ T.unpack why)
      assertBool "checks were recorded" (not (null (sessionChecks result)))
      mapM_ (\check -> checkVerdict check @?= Right ()) (sessionChecks result)
      let (variables, constraints) = modelSize (buildModel problem)
      assertBool ("model size " ++ show (variables, constraints)) (variables > 0 && constraints > 0)
      let summary = planSummary result
      assertBool "summary names the assumption" (T.isInfixOf "transferable-counts" summary)
  , testCase "iterative session matches the full-horizon result on the fictional fixture" $ do
      result <- terrenceSolvedIterative
      problem <- either (assertFailure . ("compile: " ++) . show) pure (sessionProblem result)
      case srOutcome <$> sessionSolve result of
        Just (ProvenOptimal plan ties) -> do
          assertEqual "completion quarter" 1 (solCompletionQuarter plan)
          assertEqual "attempted half-units" 22 (solAttemptedUnits plan)
          assertEqual "earned half-units" 22 (solEarnedUnits plan)
          mapM_ (\p -> validateSolution problem p @?= Right ()) (plan : ties)
        other -> assertFailure ("expected a proven optimum from the iterative driver, got " ++ show other)
      assertBool "checks were recorded" (not (null (sessionChecks result)))
      mapM_ (\check -> checkVerdict check @?= Right ()) (sessionChecks result)
      let summary = planSummary result
      assertBool "the summary keeps the assumption" (T.isInfixOf "transferable-counts" summary)
  , testCase "without the assumption the same input fails closed on degree-floor applicability" $ do
      (adapted, _, transcript) <- adaptFixture fixtureName fixtureSlug
      let capacity = estimateCapacity defaultRules (loads transcript)
          cfg = terrenceConfig capacity FailOnUnknown
      case buildScenario cfg adapted of
        Left errs -> assertFailure ("scenario should build: " ++ show errs)
        Right _ -> pure ()
      result <- runSession cfg adapted
      case sessionProblem result of
        Left err -> case err of
          UnknownDegreeFloorApplicability _ scope _ -> scope @?= degree
          other -> assertFailure ("expected UnknownDegreeFloorApplicability, got " ++ show other)
        Right _ -> assertFailure "compiled although degree-floor applicability is unknown"
      assertBool "a compile error is not an empty plan" (sessionSolve result == Nothing)
  , testCase "without slack the same assumption gives an exact 12-unit plan" $ do
      (adapted, _, transcript) <- adaptFixture fixtureName fixtureSlug
      let capacity = estimateCapacity defaultRules (loads transcript)
          cfg = (terrenceConfig capacity (transferableCountsPolicy (Just degree) (adCatalog adapted)))
            { scElectives = NoExtraElectives
            }
      result <- runSession cfg adapted
      problem <- either (assertFailure . ("compile: " ++) . show) pure (sessionProblem result)
      case srOutcome <$> sessionSolve result of
        Just (ProvenOptimal plan ties) -> do
          assertEqual "completion quarter" 1 (solCompletionQuarter plan)
          assertEqual "attempted half-units" 24 (solAttemptedUnits plan)
          assertEqual "degree-floor half-units" (Just 24) (solDegreeFloorUnits plan)
          mapM_ (\p -> validateSolution problem p @?= Right ()) (plan : ties)
        other -> assertFailure ("expected a proven optimum, got " ++ show other)
      case sessionSolve result of
        Just solved -> srModelKind solved @?= ExactModel
        Nothing -> assertFailure "no solve result"
  , testCase "capacity caps and grant-derived requirements keep their provenance" $ do
      (adapted, _, transcript) <- adaptFixture fixtureName fixtureSlug
      let capacity = estimateCapacity defaultRules (loads transcript)
          cfg = (terrenceConfig capacity FailOnUnknown)
            { scDegreeUnitFloor = Nothing
            , scElectives = NoExtraElectives
            }
      scenario <- either (assertFailure . show) pure (buildScenario cfg adapted)
      assertBool "every term cap carries the capacity note"
        (and [isCapacityNote source | source <- M.elems (scenTermCaps scenario)])
      let grantProv = FromScenario "grant-rule" "a stated grant from the fixture test"
          grant = SlotGrant (SlotId "select-3") 1 Nothing grantProv
          withGrant = adapted { adAssumptions = (adAssumptions adapted) { aaGrants = [grant] } }
      grantedScenario <- either (assertFailure . show) pure (buildScenario cfg withGrant)
      assertEqual "the grant reaches the scenario" [grant] (scenSlotGrants grantedScenario)
      problem <- either (assertFailure . show) pure
        (compileProblem (adCatalog withGrant) (adSlots withGrant) grantedScenario)
      assertBool "the grant's provenance is a problem assumption" (grantProv `elem` probAssumptions problem)
      map slotMinCourses [slot | slot <- probSlots problem, slotId slot == SlotId "select-3"] @?= [Just 0]
  , testCase "an explicit clearance reaches probAssumptions and the summary" $ do
      (adapted, _, transcript) <- adaptFixture "rafa-delacroix-theatre" "theatre-arts-ast"
      opts <- either (assertFailure . ("parse: " ++)) pure
        (parseOpts ["--clear", "THTR 2A prerequisite 1=the test states the placement is met"])
      let capacity = estimateCapacity defaultRules (loads transcript)
          key = ClearanceKey "THTR 2A prerequisite 1"
          prov = FromScenario "cli-clearance:THTR 2A prerequisite 1" "the test states the placement is met"
          clearanceMap = clearancesFromOpts opts
          cfg = (terrenceConfig capacity FailOnUnknown)
            { scDegreeUnitFloor = Nothing
            , scElectives = NoExtraElectives
            , scClearedChecks = clearanceMap
            }
      clearanceMap @?= M.singleton key prov
      result <- runSession cfg adapted
      problem <- either (assertFailure . ("compile: " ++) . show) pure (sessionProblem result)
      assertBool "THTR 2A is plannable with the stated clearance"
        (CourseId "THTR 2A" `S.member` probPlannable problem)
      assertBool "the clearance provenance is in probAssumptions"
        (prov `elem` probAssumptions problem)
      assertBool "the summary names the clearance"
        (T.isInfixOf "cli-clearance:THTR 2A prerequisite 1" (planSummary result))
  , testCase "planSummary on the solved fixture has term lines, a units line and the model kind" $ do
      result <- terrenceSolved
      let summary = planSummary result
      assertBool "first term line" (T.isInfixOf "1. 2027W:" summary)
      assertBool "second term line" (T.isInfixOf "2. 2027S:" summary)
      assertBool "units line" (T.isInfixOf "units: attempted 11, earned 11, degree-floor 11" summary)
      assertBool "model kind" (T.isInfixOf "model: relaxed model" summary)
      assertBool "ties line" (T.isInfixOf "ties: " summary)
      assertBool "returned-plan wording" (T.isInfixOf "plan(s) at the proven optimum" summary)
      assertBool "enumeration caveat" (T.isInfixOf enumerationWarning summary)
      assertBool "returned tie wording" (T.isInfixOf "other optimal plan(s) returned" summary)
      case sessionClaim result of
        Just (VerifiedRelaxation _) -> pure ()
        other -> assertFailure ("slack over a concrete pool should be a verified relaxation, got " ++ show other)
      assertBool "bound wording" (T.isInfixOf "claim: lower bound relative to the unrelaxed scenario under the same stated assumptions" summary)
  , listedSlotUnitTests
  ]

isCapacityNote :: TermCapSource -> Bool
isCapacityNote (ExplicitTermCap _ (FromScenario "capacity-heuristic" note)) =
  "not a college limit" `T.isInfixOf` note
isCapacityNote _ = False

-- Listed slot units on a synthetic record ---------------------------------------------------------------

lst :: SlotId
lst = SlotId "lst"

t1 :: TermId
t1 = TermId "T1"

held1, fut1, fut2, fut3, fut4, fut5, var1, miss1, equiv1 :: CourseId
held1 = CourseId "HELD 1"
fut1 = CourseId "FUT 1"
fut2 = CourseId "FUT 2"
fut3 = CourseId "FUT 3"
fut4 = CourseId "FUT 4"
fut5 = CourseId "FUT 5"
var1 = CourseId "VAR 1"
miss1 = CourseId "MISS 1"
equiv1 = CourseId "EQUIV 1"

synProv :: Provenance
synProv = FromSource "PlanSessionSpec" "synthetic record"

fixedRec :: HalfUnits -> [(UnitScope, ApplicabilityEvidence)] -> CourseUnitRecord
fixedRec u scoped = CourseUnitRecord u u TransferBoth (M.fromList scoped)

heldRow :: TranscriptGradeStatus -> Maybe CourseUnitRecord -> TranscriptRow
heldRow grade units = TranscriptRow held1 "2025F" "held course" "A" grade units synProv

-- | A unit slot needing 8 units that lists: a held course earning 3 units on the transcript (5 in the
-- catalog), fixed 5/5/10-unit courses, two courses whose slot applicability a source states (1 unit, and
-- not applicable), a variable-unit course and a course no snapshot lists.
synAdapted :: Adapted
synAdapted = Adapted
  { adCatalog = CatalogFacts
      { cfUnits = M.fromList
          [ (held1, fixedRec 10 []), (fut1, fixedRec 10 []), (fut3, fixedRec 10 []), (fut4, fixedRec 20 [])
          , (fut2, fixedRec 10 [(ScopeSlot lst, KnownApplicable 2 synProv)])
          , (fut5, fixedRec 10 [(ScopeSlot lst, KnownNotApplicable synProv)])
          , (equiv1, fixedRec 10 [(ScopeSlot lst, KnownApplicable 10 synProv)]) ]
      , cfPrereqs = M.empty
      , cfCoreqs = M.empty
      , cfExclusions = []
      , cfOfferings =
          [ ExactTermSchedule t1 (M.fromList
              [ (c, [SectionFact (Crn (T.pack (show i))) c (SectionSchedule FullyOnlineAsync [] True []) OpenSection synProv])
              | (i, c) <- zip [1 :: Int ..] [held1, fut1, fut2, fut3, fut4, fut5, equiv1] ]) synProv ]
      }
  , adSlots =
      [ RequirementSlot lst "listed unit slot" Major (S.fromList [held1, fut1, fut2, fut3, fut4, fut5, var1, miss1])
          Nothing (Just 16) False S.empty synProv ]
  , adTranscript = [heldRow (GradePassingLetter "A") (Just (fixedRec 6 []))]
  , adAssumptions = AdaptedAssumptions M.empty []
  , adDiagnostics = [VariableUnits var1 2 6 synProv]
  }

synConfig :: Bool -> SessionConfig
synConfig listed = SessionConfig
  { scHorizon = [HorizonTerm t1 Winter True]
  , scDegreeUnitFloor = Nothing
  , scQualifyingEarnedUnits = 0
  , scTermCapSource = ExplicitTermCap 40 synProv
  , scClearedChecks = M.empty
  , scDoubleCount = DoubleCountPolicy True S.empty []
  , scElectives = NoExtraElectives
  , scBareCoreqs = RejectUnverifiedBareCoreq
  , scApplicability = FailOnUnknown
  , scAssumeListedSlotUnits = listed
  , scGradePolicy = GradePolicy False False False
  , scAllowedStatuses = S.singleton OpenSection
  , scTBAPolicy = RejectUnresolvedMeetings
  , scOfferingProjection = ExactSchedulesOnly
  , scSolverConfig = solverConfig
  }

synCompile :: SessionConfig -> Adapted -> IO Problem
synCompile cfg ad = case buildScenario cfg ad of
  Left errs -> assertFailure ("scenario: " ++ show errs)
  Right scen -> either (assertFailure . ("compile: " ++) . show) pure (compileProblem (adCatalog ad) (adSlots ad) scen)

slotError :: SessionResult -> IO (SlotId, CourseId, T.Text)
slotError result = case sessionProblem result of
  Left (UnknownSlotApplicability s c why) -> pure (s, c, why)
  other -> assertFailure ("expected UnknownSlotApplicability, got " ++ show other)

ambientCourses :: SessionResult -> S.Set CourseId
ambientCourses = S.fromList . map suaCourse . sessionSlotUnitAssumptions

listedSlotUnitTests :: TestTree
listedSlotUnitTests = testGroup "--assume-listed-slot-units"
  [ testCase "by default an unknown slot figure fails closed and the error says how to opt in" $ do
      result <- runSession (synConfig False) synAdapted
      (s, _, why) <- slotError result
      s @?= lst
      assertBool ("names the flag: " ++ T.unpack why) ("opt in with --assume-listed-slot-units" `T.isInfixOf` why)
      assertBool "states what stays unverified" ("caps and equivalency unverified" `T.isInfixOf` why)
      sessionSolve result @?= Nothing
  , testCase "opted in: fixed catalog figures for future courses, transcript earned units for held ones, sources win" $ do
      prob <- synCompile (synConfig True) synAdapted
      M.lookup (lst, held1) (probSlotUnits prob) @?= Just 6
      M.lookup (lst, fut1) (probSlotUnits prob) @?= Just 10
      M.lookup (lst, fut4) (probSlotUnits prob) @?= Just 20
      M.lookup (lst, fut2) (probSlotUnits prob) @?= Just 2
      M.lookup (lst, fut5) (probSlotUnits prob) @?= Just 0
      assertBool "variable and missing courses are not in the problem"
        (all (\c -> not (M.member (lst, c) (probSlotUnits prob))) [var1, miss1])
      probModelKind prob @?= ExactModel
  , testCase "every returned plan names exactly the figures its slot assignment uses; ambient ones stay listed" $ do
      result <- runSession (synConfig True) synAdapted
      ambientCourses result @?= S.fromList [held1, fut1, fut3, fut4]
      let ambient = sessionSlotUnitAssumptions result
          heldFigure = [a | a <- ambient, suaCourse a == held1]
      map suaBasis heldFigure @?= [TranscriptEarnedUnits]
      map suaUnits heldFigure @?= [6]
      case map (renderProvenance . suaProvenance) heldFigure of
        [note] -> do
          assertBool (T.unpack note) ("slot lst, course HELD 1: the full 3 transcript earned units" `T.isInfixOf` note)
          assertBool (T.unpack note) ("equivalency are unverified" `T.isInfixOf` note)
        other -> assertFailure ("one held figure expected: " ++ show other)
      case srOutcome <$> sessionSolve result of
        Just (ProvenOptimal plan _) -> (solCompletionQuarter plan, solAttemptedUnits plan) @?= (1, 10)
        other -> assertFailure ("expected a proven optimum, got " ++ show other)
      assertBool "plans were checked" (not (null (sessionChecks result)))
      mapM_ (\check -> do
               checkVerdict check @?= Right ()
               let used = S.fromList (map suaCourse (exercisedSlotUnits ambient (checkPlan check)))
               assertBool (T.unpack (checkLabel check) ++ " uses " ++ show used)
                 (used `elem` [S.fromList [held1, fut1], S.fromList [held1, fut3]]))
        (sessionChecks result)
      assertEqual "the tied plans use different figures, and each is attributed on its own"
        (S.fromList [S.fromList [held1, fut1], S.fromList [held1, fut3]])
        (S.fromList [S.fromList (map suaCourse (exercisedSlotUnits ambient (checkPlan check))) | check <- sessionChecks result])
      sessionClaim result @?= Just ExactUnderAssumptions
      let summary = planSummary result
          exercisedLines = filter ("  exercised by " `T.isPrefixOf`) (T.lines summary)
      assertBool "claim wording" ("claim: optimal under the stated assumptions" `T.isInfixOf` summary)
      assertBool "ambient figure listed" ("    - slot lst / FUT 4: 10 fixed catalog units" `T.isInfixOf` summary)
      let labelsOf l = T.splitOn ", " (fst (T.breakOn ": " (T.drop (T.length "  exercised by ") l)))
      assertEqual "every returned plan is labelled on exactly one exercised line"
        (sort (map checkLabel (sessionChecks result))) (sort (concatMap labelsOf exercisedLines))
      assertBool "the unused ambient figure is never reported as exercised" (not (any ("FUT 4" `T.isInfixOf`) exercisedLines))
      assertBool "ties caveat" (("  exercised lists cover the returned plans only; " <> enumerationWarning) `T.isInfixOf` summary)
  , testCase "the grade policy decides whether a held transcript figure or the catalog figure applies" $ do
      let passCredit = synAdapted { adTranscript = [heldRow (GradePassCredit "P") (Just (fixedRec 6 []))] }
      notHeld <- synCompile (synConfig True) passCredit
      M.lookup (lst, held1) (probSlotUnits notHeld) @?= Just 10
      held <- synCompile (synConfig True) { scGradePolicy = GradePolicy True False False } passCredit
      M.lookup (lst, held1) (probSlotUnits held) @?= Just 6
      fmap suaBasis <$> M.lookup (lst, held1) (listedSlotUnits (GradePolicy False False False) passCredit)
        @?= Just (Right FixedCatalogUnits)
  , testCase "an assumed equivalent without its own earned units stays unknown, with no catalog fallback" $ do
      let withEquivalent = synAdapted
            { adSlots = [s { slotCodes = S.insert equiv1 (slotCodes s) } | s <- adSlots synAdapted]
            , adAssumptions = AdaptedAssumptions
                (M.singleton equiv1 (HeldCourse Nothing (FromScenario "ucsc-assumption" "UCSC X"))) []
            }
      result <- runSession (synConfig True) withEquivalent
      (_, c, why) <- slotError result
      c @?= equiv1
      assertBool ("says the flag does not apply: " ++ T.unpack why) ("--assume-listed-slot-units does not apply" `T.isInfixOf` why)
      assertBool "names the equivalence" ("stated equivalence" `T.isInfixOf` why)
      assertBool "offers no opt-in" (not ("opt in" `T.isInfixOf` why))
  , testCase "variable, missing, conflicting and inexact figures stay unknown" $ do
      let listed = listedSlotUnits (GradePolicy False False False) synAdapted
          reason c = either id (const "") <$> M.lookup (lst, c) listed
      assertBool "variable" (maybe False ("variable catalog units" `T.isInfixOf`) (reason var1))
      assertBool "missing" (maybe False ("no loaded schedule snapshot" `T.isInfixOf`) (reason miss1))
      let conflicting = synAdapted
            { adDiagnostics = SnapshotConflict fut3 FieldUnits t1 (TermId "T0") "5" "4" : adDiagnostics synAdapted }
      conflict <- runSession (synConfig True) conflicting
      (_, c, why) <- slotError conflict
      c @?= fut3
      assertBool ("conflict reason: " ++ T.unpack why) ("disagree on its catalog units" `T.isInfixOf` why)
      let inexact = synAdapted { adTranscript = [heldRow (GradePassingLetter "A") Nothing] }
      inexactResult <- runSession (synConfig True) inexact
      (_, c', why') <- slotError inexactResult
      c' @?= held1
      assertBool ("no catalog fallback: " ++ T.unpack why') ("no exact half-unit earned figure" `T.isInfixOf` why')
      assertBool "offers no opt-in" (not ("opt in" `T.isInfixOf` why'))
  , testCase "the flag is independent of the degree floor and of transferable counts" $ do
      let floored listed applicability = (synConfig listed)
            { scDegreeUnitFloor = Just (180, degree), scApplicability = applicability }
          transferable = transferableCountsPolicy (Just degree) (adCatalog synAdapted)
      slotOnly <- runSession (floored True FailOnUnknown) synAdapted
      case sessionProblem slotOnly of
        Left (UnknownDegreeFloorApplicability _ scope _) -> scope @?= degree
        other -> assertFailure ("the slot flag must not settle the floor: " ++ show other)
      floorOnly <- runSession (floored False transferable) synAdapted
      (_, _, why) <- slotError floorOnly
      assertBool "transferable counts do not settle slot figures" ("--assume-listed-slot-units" `T.isInfixOf` why)
      prob <- synCompile (floored True transferable) synAdapted
      M.lookup fut1 (probDegreeFloorUnits prob) @?= Just 10
      M.lookup (lst, held1) (probSlotUnits prob) @?= Just 6
  , testCase "only a proven optimum of a verified relaxation is a bound; a relaxation's plan never is" $ do
      let plan = PlanSolution 1 10 10 Nothing [] M.empty
          stopped = FeasibleNotProvenOptimal plan (OptimalityBounds Nothing Nothing "budget")
          verified = VerifiedRelaxation "the reference"
      assertBool "verified optimum"
        ("lower bound relative to the unrelaxed scenario under the same stated assumptions (reference: the reference"
           `T.isInfixOf` claimText verified (ProvenOptimal plan []))
      assertBool "incumbent of a relaxation" ("neither a lower bound" `T.isInfixOf` claimText verified stopped)
      assertBool "no bound for an incumbent" (not ("lower bound relative" `T.isInfixOf` claimText verified stopped))
      assertBool "unverified optimum"
        ("no bound on the unrelaxed scenario is claimed" `T.isInfixOf` claimText (UnverifiedRelaxation ["why"]) (ProvenOptimal plan []))
      prob <- synCompile (synConfig True) synAdapted
      scen <- either (assertFailure . show) pure (buildScenario (synConfig True) synAdapted)
      let tba = prob { probModelKind = RelaxedModel RefExactSameScenario (RelaxedUnresolvedMeetings [t1] NE.:| []) }
      case boundClaim (adCatalog synAdapted) (adSlots synAdapted) scen tba of
        UnverifiedRelaxation whys -> assertBool (show whys) (any ("unknown real times" `T.isInfixOf`) whys)
        other -> assertFailure ("ignored meetings have no checkable reference: " ++ show other)
  ]
