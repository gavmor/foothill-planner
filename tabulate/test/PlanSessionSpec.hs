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
import Plan.Commitments (HoldError (..))
import Plan.Compile (CompileError (..), compileProblem)
import Plan.Facts
import Plan.IR
import Plan.Scenario
import Plan.DegreeFigures (Basis (..), Figure (..))
import Plan.Session
import Plan.Solve (LpSolveConfig (..), SolverEngine (..), buildModel, defaultLpSolveConfig, modelSize)
import Plan.Validate (ValidationError (..), validateSolution)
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
  , scQualifyingEarnedUnits = Figure 158 Stated
  , scTermCapSource = FromCapacityHeuristic capacity
  , scClearedChecks = M.empty
  , scCommitments = []
  , scDoubleCount = DoubleCountPolicy True S.empty []
  , scElectives = unnamedSlack
  , scBareCoreqs = RejectUnverifiedBareCoreq
  , scApplicability = applicability
  , scGrantScope = RejectUnknownGrantSlots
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
          grant = SlotGrant (SlotId "select-3") 1 Nothing grantProv "WRIT 2"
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
  , testCase "the earned figure's assumption line names where the figure came from" $ do
      let line basis = do
            scen <- either (assertFailure . show) pure
              (buildScenario (synConfig True) { scQualifyingEarnedUnits = Figure 82 basis } synAdapted)
            pure (renderProvenance (snd (scenQualifyingEarnedUnits scen)))
      read' <- line AuditApplied
      stated <- line Stated
      assertBool (T.unpack read') ("41 earned units qualify toward the degree floor, read from the audit's degree line" `T.isInfixOf` read')
      assertBool "a figure read off the audit is not called a stated one" (not ("request" `T.isInfixOf` read'))
      assertBool (T.unpack stated) ("stated in the planning request" `T.isInfixOf` stated)
  , listedSlotUnitTests
  , grantScopeTests
  , projectedHorizonTests
  , unfillableSlotTests
  , commitmentTests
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
  , scQualifyingEarnedUnits = Figure 0 Stated
  , scTermCapSource = ExplicitTermCap 40 synProv
  , scClearedChecks = M.empty
  , scCommitments = []
  , scDoubleCount = DoubleCountPolicy True S.empty []
  , scElectives = NoExtraElectives
  , scBareCoreqs = RejectUnverifiedBareCoreq
  , scApplicability = FailOnUnknown
  , scGrantScope = RejectUnknownGrantSlots
  , scAssumeListedSlotUnits = listed
  , scGradePolicy = GradePolicy False False False
  , scAllowedStatuses = S.singleton OpenSection
  , scTBAPolicy = RejectUnresolvedMeetings
  , scOfferingProjection = ExactSchedulesOnly
  , scSolverConfig = solverConfig
  }

-- Grants, projection and blocked slots on a one-course record -------------------------------------------

-- | One count slot listing FUT 1, which term T1 offers, on a record that holds nothing.
oneCourse :: AdaptedAssumptions -> Adapted
oneCourse assumptions = synAdapted
  { adSlots = [RequirementSlot lst "one course" Major (S.singleton fut1) (Just 1) Nothing False S.empty synProv]
  , adTranscript = []
  , adAssumptions = assumptions
  , adDiagnostics = []
  }

actingGrant, listedGrant :: SlotGrant
actingGrant = SlotGrant (SlotId "major-acting-i") 1 Nothing (FromScenario "ucsc-assumption" "THEA 20") "THEA 20"
listedGrant = SlotGrant lst 1 Nothing (FromScenario "ucsc-assumption" "WRIT 2") "WRIT 2"

skipping :: SessionConfig
skipping = (synConfig False) { scGrantScope = SkipUnknownGrantSlots }

grantScopeTests :: TestTree
grantScopeTests = testGroup "grants naming a slot the chosen requirements lack"
  [ testCase "skipped: the run succeeds, lists the grant with what stated it, and no claim input carries it" $ do
      result <- runSession skipping (oneCourse (AdaptedAssumptions M.empty [listedGrant, actingGrant]))
      gsIgnored (sessionGrants result) @?= [IgnoredGrant (SlotId "major-acting-i") "THEA 20" 1]
      gsApplied (sessionGrants result) @?= [listedGrant]
      sessionCompletion result @?= CompletesIn 0
      assertBool "the applied grant is a stated assumption" (sgProvenance listedGrant `elem` sessionAssumptions result)
      assertBool "the ignored grant is not" (sgProvenance actingGrant `notElem` sessionAssumptions result)
      fmap probSlotGrants (sessionProblem result) @?= Right [listedGrant]
      let summary = planSummary result
      assertBool (T.unpack summary) ("ignored grants: 1 of 2 stated" `T.isInfixOf` summary)
      assertBool (T.unpack summary) ("  - slot major-acting-i, stated by THEA 20" `T.isInfixOf` summary)
  , testCase "an equivalence still holds its course when the same assumption's grant is skipped" $ do
      let equivalence = M.singleton fut1 (HeldCourse Nothing (FromScenario "ucsc-assumption" "THEA 20"))
      result <- runSession skipping (oneCourse (AdaptedAssumptions equivalence [actingGrant]))
      fmap (M.member fut1 . probHeld) (sessionProblem result) @?= Right True
      sessionCompletion result @?= CompletesIn 0
  , testCase "every grant inapplicable: the summary says so and the plan comes from the remaining facts" $ do
      result <- runSession skipping (oneCourse (AdaptedAssumptions M.empty [actingGrant]))
      gsApplied (sessionGrants result) @?= []
      sessionCompletion result @?= CompletesIn 1
      assertBool (T.unpack (planSummary result)) ("ignored grants: all 1 stated" `T.isInfixOf` planSummary result)
  , testCase "rejecting is still the default policy's behaviour: the compile fails on the unknown slot" $ do
      result <- runSession (synConfig False) (oneCourse (AdaptedAssumptions M.empty [actingGrant]))
      sessionProblem result @?= Left (UnknownGrantSlot (SlotId "major-acting-i"))
      gsIgnored (sessionGrants result) @?= []
  ]

-- | T1 is published and offers nothing the slot wants; FUT 1 ran only in an old fall. No summer exists.
projectedRecord :: Adapted
projectedRecord = (oneCourse (AdaptedAssumptions M.empty []))
  { adCatalog = (adCatalog synAdapted)
      { cfOfferings =
          [ ExactTermSchedule t1 M.empty synProv
          , HistoricalSnapshot (TermId "2025F") Fall (S.singleton fut1) synProv ]
      }
  }

projectedConfig :: SessionConfig
projectedConfig = (synConfig False)
  { scHorizon = [HorizonTerm t1 Spring True, HorizonTerm (TermId "2027M") Summer False, HorizonTerm (TermId "2027F") Fall False]
  , scOfferingProjection = ProjectBySeason (M.fromList [(Summer, NothingOffered), (Fall, ProjectFrom (TermId "2025F"))])
  }

projectedHorizonTests :: TestTree
projectedHorizonTests = testGroup "projected quarters"
  [ testCase "a course that only a projected fall offers is planned there, past a summer that offers nothing" $ do
      result <- runSession projectedConfig projectedRecord
      sessionCompletion result @?= CompletesIn 3
      sessionClaim result @?= Just (UnderProjectedOfferings [TermId "2027M", TermId "2027F"])
      mapM_ (\check -> checkVerdict check @?= Right ()) (sessionChecks result)
      let summary = planSummary result
      assertBool (T.unpack summary) ("claim: optimal under projected offerings: completion quarter 3" `T.isInfixOf` summary)
      assertBool (T.unpack summary) ("not a verified schedule" `T.isInfixOf` summary)
      assertBool (T.unpack summary) ("  2. 2027M (projected): (empty)" `T.isInfixOf` summary)
      assertBool (T.unpack summary) ("  3. 2027F (projected): FUT 1 5u" `T.isInfixOf` summary)
      assertBool "the published term is not marked" ("  1. T1: (empty)" `T.isInfixOf` summary)
      assertBool "the projection source is a stated assumption" ("projected 2025F -> 2027F" `T.isInfixOf` summary)
  , testCase "without projection the same horizon does not compile: no snapshot stands in silently" $ do
      result <- runSession projectedConfig { scOfferingProjection = ExactSchedulesOnly } projectedRecord
      sessionProblem result @?= Left (MissingTermSchedule (TermId "2027M"))
  , testCase "a projected model is never worded as a bound, and never as exact once meetings are also ignored" $ do
      let plan = PlanSolution 3 10 10 Nothing [] M.empty
          projected = UnderProjectedOfferings [TermId "2027F"]
          stopped = FeasibleNotProvenOptimal plan (OptimalityBounds (Just 2) Nothing "budget")
      mapM_ (\outcome -> do
               let text = claimText projected outcome
               assertBool (T.unpack text) ("under projected offerings" `T.isInfixOf` text)
               assertBool (T.unpack text) ("stricter or looser" `T.isInfixOf` text)
               assertBool (T.unpack text) (not ("bound" `T.isInfixOf` text)))
        [ProvenOptimal plan [], stopped, ProvenInfeasible ["none"]]
      assertBool "an incumbent is not called optimal"
        (not ("optimal under projected offerings" `T.isInfixOf` claimText projected stopped))
      prob <- synCompile projectedConfig projectedRecord
      scen <- either (assertFailure . show) pure (buildScenario projectedConfig projectedRecord)
      let mixed = prob { probModelKind = RelaxedModel RefExactSameScenario
                           (RelaxedSectionConflicts [TermId "2027F"] NE.:| [RelaxedUnresolvedMeetings [t1]]) }
      case boundClaim (adCatalog projectedRecord) (adSlots projectedRecord) scen mixed of
        UnverifiedRelaxation _ -> pure ()
        other -> assertFailure ("ignored meetings are a relaxation, not a projection: " ++ show other)
  ]

clearanceKey :: ClearanceKey
clearanceKey = ClearanceKey "FUT 1 prerequisite 1"

-- | FUT 1 behind a prose-only prerequisite: unplannable until the scenario states the clearance.
gatedRecord :: Adapted
gatedRecord = (oneCourse (AdaptedAssumptions M.empty []))
  { adCatalog = (adCatalog synAdapted)
      { cfPrereqs = M.singleton fut1 [RequiresClearance clearanceKey "placement by assessment" Nothing] }
  }

unfillableSlotTests :: TestTree
unfillableSlotTests = testGroup "slots the loaded snapshots cannot fill"
  [ testCase "an uncleared prose prerequisite on a slot's only course is named, with its key" $ do
      result <- runSession (synConfig False) gatedRecord
      sessionUnfillable result @?= [UnfillableSlot lst [BlockedCourse fut1 [clearanceKey] []]]
      sessionCompletion result @?= NeverInHorizon 1
      let summary = planSummary result
      assertBool (T.unpack summary) ("slots the loaded snapshots cannot fill (1)" `T.isInfixOf` summary)
      assertBool (T.unpack summary) ("FUT 1 needs a stated clearance: FUT 1 prerequisite 1" `T.isInfixOf` summary)
  , testCase "stating the clearance makes the slot fillable" $ do
      let cleared = M.singleton clearanceKey (FromScenario "clearance" "the test states the placement is met")
      result <- runSession (synConfig False) { scClearedChecks = cleared } gatedRecord
      sessionUnfillable result @?= []
      sessionCompletion result @?= CompletesIn 1
  , testCase "a course behind a blocked prerequisite is out of reach too, and its waivable clause is named" $ do
      -- FUT 3 needs FUT 1 "or placement"; FUT 1 itself is behind the prose-only prerequisite.
      let hedge = ClearanceKey "FUT 3 prerequisite 1"
          chained = gatedRecord
            { adSlots = [RequirementSlot lst "one course" Major (S.singleton fut3) (Just 1) Nothing False S.empty synProv]
            , adCatalog = (adCatalog gatedRecord)
                { cfPrereqs = M.fromList
                    [ (fut1, [RequiresClearance clearanceKey "placement by assessment" Nothing])
                    , (fut3, [RequiresClearance hedge "FUT 1 or placement" (Just (fut1 NE.:| []))]) ]
                }
            }
          stated key = M.singleton key (FromScenario "clearance" "the test states it")
      result <- runSession (synConfig False) chained
      sessionUnfillable result @?=
        [UnfillableSlot lst [BlockedCourse fut3 [] [(Just hedge, [fut1])], BlockedCourse fut1 [clearanceKey] []]]
      sessionCompletion result @?= NeverInHorizon 1
      assertBool (T.unpack (planSummary result))
        ("FUT 3 waits on a prerequisite none of whose courses can be taken (FUT 1), which stating the clearance FUT 3 prerequisite 1 waives; FUT 1 needs a stated clearance: FUT 1 prerequisite 1"
           `T.isInfixOf` planSummary result)
      waived <- runSession (synConfig False) { scClearedChecks = stated hedge } chained
      sessionUnfillable waived @?= []
      sessionCompletion waived @?= CompletesIn 1
      -- Clearing FUT 1 instead puts it in reach, but FUT 3 then follows it: two quarters, and one term is not enough.
      viaPrerequisite <- runSession (synConfig False) { scClearedChecks = stated clearanceKey } chained
      sessionUnfillable viaPrerequisite @?= []
      sessionCompletion viaPrerequisite @?= NeverInHorizon 1
  ]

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

-- Sections the student already holds ---------------------------------------------------------------------

reg1, wait1, need1, pre1 :: CourseId
reg1 = CourseId "REG 1"
wait1 = CourseId "WAIT 1"
need1 = CourseId "NEED 1"
pre1 = CourseId "PRE 1"

t2 :: TermId
t2 = TermId "T2"

-- | Two published terms with the same timetable. REG 1 (5 units, needs PRE 1, which nobody holds) meets
-- Mon/Wed and WAIT 1 (5 units) Tue/Thu, both 10:00-12:00. NEED 1 (4 units) has three sections: one over
-- REG 1's time, one over WAIT 1's, and one on Friday. HELD 1 is on the transcript, and offered too.
committedRecord :: [RequirementSlot] -> Adapted
committedRecord slots = synAdapted
  { adCatalog = CatalogFacts
      { cfUnits = M.fromList [(reg1, fixedRec 10 []), (wait1, fixedRec 10 []), (need1, fixedRec 8 []), (pre1, fixedRec 10 []), (held1, fixedRec 10 [])]
      , cfPrereqs = M.singleton reg1 [AnyCourseOf (pre1 NE.:| [])]
      , cfCoreqs = M.empty
      , cfExclusions = []
      , cfOfferings = [ExactTermSchedule t (M.fromListWith (flip (++)) (sections n)) synProv | (n, t) <- [("1", t1), ("2", t2)]]
      }
  , adSlots = slots
  , adDiagnostics = []
  }
  where
    meets days = SectionSchedule InPerson [MeetingBlock (DateRange 20270104 20270326) (S.fromList days) 600 720] False []
    sec crn c sched = (c, [SectionFact (Crn crn) c sched OpenSection synProv])
    sections n =
      [ sec ("R" <> n) reg1 (meets [Mon, Wed])
      , sec ("W" <> n) wait1 (meets [Tue, Thu])
      , sec ("N-mw" <> n) need1 (meets [Mon, Wed])
      , sec ("N-tth" <> n) need1 (meets [Tue, Thu])
      , sec ("N-fri" <> n) need1 (meets [Fri])
      , sec ("H" <> n) held1 (meets [Sat])
      ]

wants :: T.Text -> CourseId -> RequirementSlot
wants i c = RequirementSlot (SlotId i) i Major (S.singleton c) (Just 1) Nothing False S.empty synProv

committedConfig :: [TermId] -> HalfUnits -> [SectionHold] -> SessionConfig
committedConfig terms cap holds = (synConfig False)
  { scHorizon = [HorizonTerm t Winter True | t <- terms]
  , scTermCapSource = ExplicitTermCap cap synProv
  , scCommitments = holds
  }

-- | Every plan a run returned, with the courses and CRNs of each term.
returnedPlans :: SessionResult -> [[[(CourseId, Maybe Crn)]]]
returnedPlans result = [[[(pcCourse pc, pcCrn pc) | pc <- ptCourses pt] | pt <- solTerms (checkPlan check)] | check <- sessionChecks result]

commitmentTests :: TestTree
commitmentTests = testGroup "sections the student already holds"
  [ testCase "a registered section is in every plan, and nothing is planned over it or over a waitlisted one" $ do
      let holds = [SectionHold t1 (Crn "R1") Registered, SectionHold t1 (Crn "W1") Waitlisted]
      result <- runSession (committedConfig [t1] 40 holds) (committedRecord [wants "r" reg1, wants "n" need1])
      sessionCompletion result @?= CompletesIn 1
      mapM_ (\check -> checkVerdict check @?= Right ()) (sessionChecks result)
      -- NEED 1 has a section over each held one; only the Friday section is left to choose
      map (map sort) (returnedPlans result) @?= [[[(need1, Just (Crn "N-fri1")), (reg1, Just (Crn "R1"))]]]
      case M.lookup t1 . probOfferings <$> sessionProblem result of
        Right (Just (SectionConstrained offered _)) ->
          M.map (map secCrn) offered @?= M.fromList [(need1, [Crn "N-fri1"]), (reg1, [Crn "R1"])]
        other -> assertFailure ("expected T1's sections, got " ++ show other)
      let summary = planSummary result
      assertBool (T.unpack summary) ("REG 1 (CRN R1) 5u registered" `T.isInfixOf` summary)
      assertBool (T.unpack summary) ("  - T1 registered: REG 1 (CRN R1) 5u; in every plan, in this section" `T.isInfixOf` summary)
      assertBool (T.unpack summary) ("  - T1 waitlisted: WAIT 1 (CRN W1) 5u; in no plan and counted toward nothing" `T.isInfixOf` summary)
      assertBool "units are stated with and without the waitlist" ("  T1 units: 9 of a cap of 20; 14 if the waitlisted seat opens" `T.isInfixOf` summary)
      assertBool "the request's own statements are listed as assumptions" ("registered: T1 CRN R1 (REG 1): stated in the planning request" `T.isInfixOf` summary)
  , testCase "a registration is kept though its prerequisite is not shown as met, and the result says so" $ do
      result <- runSession (committedConfig [t1] 40 [SectionHold t1 (Crn "R1") Registered]) (committedRecord [wants "r" reg1])
      sessionCompletion result @?= CompletesIn 1
      map csNotes (sessionCommitments result) @?= [[PrerequisiteNotShown "none of PRE 1 is held or registered in an earlier term"]]
      assertBool (T.unpack (planSummary result)) ("note: prerequisite not shown as met: none of PRE 1" `T.isInfixOf` planSummary result)
      -- unregistered, the same course waits on a prerequisite nobody can take first
      without <- runSession (committedConfig [t1] 40 []) (committedRecord [wants "r" reg1])
      sessionCompletion without @?= NeverInHorizon 1
  , testCase "the horizon search cannot finish before a later term's registration" $ do
      -- NEED 1 alone fits the first term; the registration in the second is still taken there
      let cfg = committedConfig [t1, t2] 40 [SectionHold t2 (Crn "R2") Registered]
      result <- runSessionIterative (EngineLpSolve solverConfig) (Just 30) cfg (committedRecord [wants "n" need1])
      sessionCompletion result @?= CompletesIn 2
      mapM_ (\check -> checkVerdict check @?= Right ()) (sessionChecks result)
      assertBool (show (returnedPlans result))
        (all (\terms -> (reg1, Just (Crn "R2")) `elem` concat (drop 1 terms)) (returnedPlans result))
  , testCase "registered units count toward the term's cap" $ do
      let run cap = runSession (committedConfig [t1] cap [SectionHold t1 (Crn "R1") Registered]) (committedRecord [wants "n" need1])
      fits <- run 18
      sessionCompletion fits @?= CompletesIn 1
      full <- run 16   -- REG 1's 5 units leave 3: NEED 1's 4 do not fit
      sessionCompletion full @?= NeverInHorizon 1
  , testCase "registered sections over the cap are kept, the cap is raised to them and nothing is added" $ do
      result <- runSession (committedConfig [t1] 6 [SectionHold t1 (Crn "R1") Registered]) (committedRecord [wants "r" reg1])
      sessionCompletion result @?= CompletesIn 1
      assertBool (T.unpack (planSummary result))
        ("registered-load: T1: the registered sections carry 5 units, over the unit cap of 3" `T.isInfixOf` planSummary result)
  , testCase "a waitlisted course counts toward nothing and is not planned in its own term" $ do
      let holds = [SectionHold t1 (Crn "W1") Waitlisted]
          record = committedRecord [wants "w" wait1]
      oneTerm <- runSession (committedConfig [t1] 40 holds) record
      sessionCompletion oneTerm @?= NeverInHorizon 1
      twoTerms <- runSession (committedConfig [t1, t2] 40 holds) record
      sessionCompletion twoTerms @?= CompletesIn 2
      returnedPlans twoTerms @?= [[[], [(wait1, Just (Crn "W2"))]]]
  , testCase "a registration for a course already held reserves its units and time, and fills nothing" $ do
      let holds = [SectionHold t1 (Crn "H1") Registered]
          run cap = runSession (committedConfig [t1] cap holds) (committedRecord [wants "n" need1])
      result <- run 18
      sessionCompletion result @?= CompletesIn 1
      map csNotes (sessionCommitments result) @?= [[AlreadyHeld]]
      map csCounted (sessionCommitments result) @?= [False]
      map (map (map fst)) (returnedPlans result) @?= [[[need1]]]
      full <- run 16
      sessionCompletion full @?= NeverInHorizon 1
  , testCase "a CRN the term does not list, and a term with no published schedule, are errors that name the CRN" $ do
      unknown <- runSession (committedConfig [t1] 40 [SectionHold t1 (Crn "99999") Registered]) (committedRecord [wants "n" need1])
      sessionProblem unknown @?= Left (CommitmentRejected (HoldCrnUnknown t1 (Crn "99999")))
      assertBool (T.unpack (planSummary unknown)) ("CRN 99999 is not in the T1 schedule snapshot" `T.isInfixOf` planSummary unknown)
      elsewhere <- runSession (committedConfig [t1] 40 [SectionHold (TermId "T9") (Crn "R1") Registered]) (committedRecord [wants "n" need1])
      sessionProblem elsewhere @?= Left (CommitmentRejected (HoldTermNotExact (TermId "T9") (Crn "R1")))
      twice <- runSession (committedConfig [t1] 40 [SectionHold t1 (Crn "R1") Registered, SectionHold t1 (Crn "R1") Waitlisted]) (committedRecord [wants "n" need1])
      sessionProblem twice @?= Left (CommitmentRejected (HoldStatedTwice t1 (Crn "R1")))
  , testCase "the validator rejects a plan that drops a registered course or moves it to another section" $ do
      let cfg = committedConfig [t1] 40 [SectionHold t1 (Crn "R1") Registered]
          record = committedRecord [wants "n" need1]
      prob <- synCompile cfg record
      let plan crn = PlanSolution 1 8 8 Nothing [PlannedTerm t1 ([PlannedCourse need1 (Just (Crn "N-fri1")) 8 8 Nothing] ++ crn) 0] (M.singleton (SlotId "n") [need1])
          kept = [PlannedCourse reg1 (Just (Crn "R1")) 10 10 Nothing]
          errorsOf sol = either NE.toList (const []) (validateSolution prob sol)
      assertBool (show (errorsOf (plan []))) (CommitmentNotKept t1 reg1 (Crn "R1") `elem` errorsOf (plan []))
      let moved = [PlannedCourse reg1 (Just (Crn "R2")) 10 10 Nothing]
      assertBool (show (errorsOf (plan moved))) (CommitmentNotKept t1 reg1 (Crn "R1") `elem` errorsOf (plan moved))
      validateSolution prob ((plan kept) { solAttemptedUnits = 18, solEarnedUnits = 18 }) @?= Right ()
  ]
