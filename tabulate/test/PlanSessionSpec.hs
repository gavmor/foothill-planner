{-# LANGUAGE OverloadedStrings #-}
-- | Plan.Session: one end-to-end run on the Terrence fixture, the fail-closed path, scenario provenance,
-- and the CLI summary.
module PlanSessionSpec (planSessionTests) where

import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase, (@?=))

import Capacity (Capacity, defaultRules, estimateCapacity, loads)
import Plan.Adapt (Adapted (..), AdaptedAssumptions (..))
import Plan.Compile (CompileError (..), compileProblem)
import Plan.Facts
import Plan.IR
import Plan.Scenario
import Plan.Session
import Plan.Solve (LpSolveConfig (..), buildModel, defaultLpSolveConfig, modelSize)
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
  , scDoubleCount = DoubleCountPolicy True S.empty []
  , scElectives = unnamedSlack
  , scBareCoreqs = RejectUnverifiedBareCoreq
  , scApplicability = applicability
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
  , testCase "planSummary on the solved fixture has term lines, a units line and the model kind" $ do
      result <- terrenceSolved
      let summary = planSummary result
      assertBool "first term line" (T.isInfixOf "1. 2027W:" summary)
      assertBool "second term line" (T.isInfixOf "2. 2027S:" summary)
      assertBool "units line" (T.isInfixOf "units: attempted 11, earned 11, degree-floor 11" summary)
      assertBool "model kind" (T.isInfixOf "model: relaxed model" summary)
  ]

isCapacityNote :: TermCapSource -> Bool
isCapacityNote (ExplicitTermCap _ (FromScenario "capacity-heuristic" note)) =
  "not a college limit" `T.isInfixOf` note
isCapacityNote _ = False
