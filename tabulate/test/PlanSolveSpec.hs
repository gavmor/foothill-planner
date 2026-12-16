{-# LANGUAGE OverloadedStrings #-}
-- | The MIP backend against the hand-proved fixtures, the reference oracle and the validator
-- (docs/degree-planner-design.md §10–11). Raw 'Problem's mirror the shapes in "PlanIRSpec".
module PlanSolveSpec (planSolveTests) where

import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import Control.Monad (when)
import System.Directory (doesFileExist, findExecutable, removeFile)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase, (@?=))

import Plan.Compile (compileProblem)
import Plan.Facts
import Plan.IR
import Plan.Scenario (ApplicabilityPolicy (..), BareCoreqPolicy (..), DoubleCountPolicy (..),
                      ElectivePolicy (..), ElectiveReference (..), GradePolicy (..), OfferingProjection (..),
                      Scenario (..), TBAPolicy (..), TermCapSource (..))
import Plan.Solve
import Plan.Validate
import PlanOracle

-- Building blocks -------------------------------------------------------------------------------------

course :: Text -> CourseId
course = CourseId

term :: Int -> TermId
term i = TermId ("T" <> T.pack (show i))

fixture :: Provenance
fixture = FromSource "PlanSolveSpec" "hand-built fixture"

slot :: Text -> SlotGroup -> [CourseId] -> RequirementSlot
slot i g cs = RequirementSlot (SlotId i) i g (S.fromList cs) (Just 1) Nothing False S.empty fixture

-- | Courses with their (attempted = earned) half-units, every one offered in every term, no sections.
problem :: Int -> HalfUnits -> [(CourseId, HalfUnits)] -> [RequirementSlot] -> Problem
problem nTerms cap cs slots = Problem
  { probTerms = ts
  , probPlannable = S.fromList (map fst cs)
  , probHeld = M.empty
  , probSlotGrants = []
  , probAttemptedUnits = M.fromList cs
  , probEarnedUnits = M.fromList cs
  , probDegreeFloorUnits = M.empty
  , probSlotUnits = M.empty
  , probSlots = slots
  , probMutexGroups = []
  , probPrereqs = M.empty
  , probCoreqs = M.empty
  , probEnrollmentBars = M.empty
  , probOfferings = M.fromList [(t, CourseProjected (M.fromList [(c, fixture) | (c, _) <- cs])) | t <- ts]
  , probTermCaps = M.fromList [(t, cap) | t <- ts]
  , probDegreeUnitFloor = Nothing
  , probAllowSlack = False
  , probModelKind = ExactModel
  , probAssumptions = []
  , probCommitted = []
  }
  where ts = map term [1 .. nTerms]

offeredOnly :: CourseId -> [Int] -> Problem -> Problem
offeredOnly c is p = p { probOfferings = M.mapWithKey restrict (probOfferings p) }
  where
    restrict t (CourseProjected m) | t `notElem` map term is = CourseProjected (M.delete c m)
    restrict _ mode = mode


-- Grant fixtures --------------------------------------------------------------------------------------

units :: HalfUnits -> [(UnitScope, ApplicabilityEvidence)] -> CourseUnitRecord
units u scoped = CourseUnitRecord u u TransferBoth (M.fromList scoped)

asyncSection :: Crn -> CourseId -> SectionFact
asyncSection crn c = SectionFact crn c (SectionSchedule FullyOnlineAsync [] True []) OpenSection fixture

grantFacts :: Int -> [(CourseId, CourseUnitRecord)] -> CatalogFacts
grantFacts n cs = CatalogFacts
  { cfUnits = M.fromList cs
  , cfPrereqs = M.empty
  , cfCoreqs = M.empty
  , cfExclusions = []
  , cfOfferings = [ExactTermSchedule (term i) (M.fromList [(c, [asyncSection (crnFor i c) c]) | (c, _) <- cs]) fixture
                  | i <- [1 .. n]]
  }
  where
    crnFor i (CourseId t) = Crn ("S" <> T.pack (show i) <> "-" <> T.replace " " "" t)

grantScenario :: Int -> HalfUnits -> [SlotGrant] -> Scenario
grantScenario n cap grants = Scenario
  { scenHorizon = [(term i, Winter) | i <- [1 .. n]]
  , scenHeldCourses = M.empty
  , scenSlotGrants = grants
  , scenQualifyingEarnedUnits = (0, fixture)
  , scenDegreeUnitFloor = Nothing
  , scenTermCaps = M.fromList [(term i, ExplicitTermCap cap fixture) | i <- [1 .. n]]
  , scenClearedChecks = M.empty
  , scenCommitments = []
  , scenAllowedStatuses = S.singleton OpenSection
  , scenTBAPolicy = RejectUnresolvedMeetings
  , scenOfferingProjection = ExactSchedulesOnly
  , scenDoubleCount = DoubleCountPolicy True S.empty []
  , scenElectives = NoExtraElectives
  , scenBareCoreqs = RejectUnverifiedBareCoreq
  , scenApplicability = FailOnUnknown
  , scenGradePolicy = GradePolicy False False False
  }

compiledGrant :: CatalogFacts -> [RequirementSlot] -> Scenario -> IO Problem
compiledGrant f ss sc = either (assertFailure . ("compile: " ++) . show) pure (compileProblem f ss sc)

rejectsEmptySlot :: Problem -> PlanSolution -> SlotId -> (ValidationError -> Bool) -> Assertion
rejectsEmptySlot p s sid isErr =
  case validateSolution p (s { solSlotAssignments = M.insert sid [] (solSlotAssignments s) }) of
    Right () -> assertFailure "validator accepted a slot with no assigned courses"
    Left es -> assertBool ("no expected slot error among " ++ show (NE.toList es)) (any isErr (NE.toList es))


-- Fixtures --------------------------------------------------------------------------------------------

a1, b1, c1, d1 :: CourseId
a1 = course "A 1"; b1 = course "B 1"; c1 = course "C 1"; d1 = course "D 1"

-- | Cap 10 units; A -> B -> C, D standalone, all 5 units; C and D required.
syn01 :: Problem
syn01 = (problem 3 20 [(a1, 10), (b1, 10), (c1, 10), (d1, 10)] [slot "s-c" GE [c1], slot "s-d" GE [d1]])
  { probPrereqs = M.fromList [(b1, [a1 :| []]), (c1, [b1 :| []])] }

-- | A only in T1; B needs A and runs in T1 and T3, not T2.
syn02 :: Problem
syn02 = offeredOnly b1 [1, 3] . offeredOnly a1 [1] $
  (problem 3 20 [(a1, 10), (b1, 10)] [slot "s-b" GE [b1]]) { probPrereqs = M.fromList [(b1, [a1 :| []])] }

chem, engr, econ, astr, anth2a, anth2b, soc2, anth1l :: CourseId
chem = course "CHEM 1A"; engr = course "ENGR 10"; econ = course "ECON 1"; astr = course "ASTR 10A"
anth2a = course "ANTH 2A"; anth2b = course "ANTH 2B"; soc2 = course "SOC 2"; anth1l = course "ANTH 1L"

-- | Cap 9 units. A lab science may fill physics and lab together; double counting with the major is the switch.
syn03 :: Bool -> Problem
syn03 geAndMajor = p { probMutexGroups = compileMutexGroups policy slots }
  where
    p = problem 3 18 [(chem, 10), (engr, 10), (econ, 10), (astr, 8), (anth2a, 8), (anth2b, 8), (soc2, 6), (anth1l, 3)] slots
    policy = DoubleCountPolicy geAndMajor (S.singleton (SlotId "ge-lab")) []
    slots =
      [ (slot "ge-soc" GE [soc2, anth2a, anth2b, econ])
          { slotMinCourses = Just 2, slotDistinctSubjects = True, slotExcludedSubjects = S.singleton (Subject "SOC") }
      , slot "ge-phys" GE [chem, astr]
      , slot "ge-lab" LabGE [chem, anth1l]
      , slot "major-1" Major [chem, engr]
      ]

g1, g2, g3, x1 :: CourseId
g1 = course "G 1"; g2 = course "G 2"; g3 = course "G 3"; x1 = course "X 1"

-- | A 14-unit slot where X 1 is 4 units attempted but only 2 count toward the slot.
syn04 :: Problem
syn04 = (problem 2 20 [(g1, 10), (g2, 10), (g3, 10), (x1, 8)]
          [(slot "s-units" Major [g1, g2, g3, x1]) { slotMinCourses = Nothing, slotMinUnits = Just 28 }])
  { probSlotUnits = M.fromList [((SlotId "s-units", c), u) | (c, u) <- [(g1, 10), (g2, 10), (g3, 10), (x1, 4)]] }

timed :: (Int, Int) -> [DayOfWeek] -> (Int, Int) -> SectionSchedule
timed (from, to) days (start, end) =
  SectionSchedule InPerson [MeetingBlock (DateRange from to) (S.fromList days) start end] False []

section :: Text -> CourseId -> SectionSchedule -> SectionFact
section crn c sched = SectionFact (Crn crn) c sched OpenSection fixture

yc, zc :: CourseId
yc = course "Y 1"; zc = course "Z 1"

xSec, y1Sec, y2Sec, zSec :: SectionFact
xSec = section "X1" x1 (timed (20270104, 20270326) [Mon, Wed] (600, 720))
y1Sec = section "Y1" yc (timed (20270104, 20270212) [Mon, Wed] (600, 720))
y2Sec = section "Y2" yc (timed (20270215, 20270326) [Tue, Thu] (600, 720))
zSec = section "Z1" zc (SectionSchedule InPerson [] False [UnresolvedMeeting "TBA" "Lab" "TBA TBA" "in-person TBA"])

-- | Two section-constrained terms, cap 15 units. @ySecs@: Y's sections; @withZ@: Z required and offered in T1.
syn05 :: [SectionFact] -> Bool -> Problem
syn05 ySecs withZ = base { probOfferings = M.fromList [(term 1, mode (zSecs ++ common)), (term 2, mode common)] }
  where
    zs = [(zc, 10) | withZ]
    base = problem 2 30 ([(x1, 10), (yc, 10)] ++ zs) ([slot "s-x" GE [x1], slot "s-y" GE [yc]] ++ [slot "s-z" GE [zc] | withZ])
    common = [(x1, [xSec]), (yc, ySecs)]
    zSecs = [(zc, [zSec]) | withZ]
    mode secs = let m = M.fromList secs in SectionConstrained m (conflictPairs m)

dropZMode :: TermOfferingMode -> TermOfferingMode
dropZMode (SectionConstrained secs conflicts) = SectionConstrained (M.delete zc secs) conflicts
dropZMode mode = mode

-- | Z is a slot requirement but no term offers it: the TBA section was rejected.
syn05Reject :: Problem
syn05Reject = p { probOfferings = M.adjust dropZMode (term 1) (probOfferings p) }
  where p = syn05 [y1Sec, y2Sec] True

m1, el1, el2 :: CourseId
m1 = course "M 1"; el1 = course "EL 1"; el2 = course "EL 2"

-- | 82 units earned toward a 90-unit floor; one 4-unit requirement left; cap 10 units.
syn06 :: [(CourseId, HalfUnits)] -> Bool -> Problem
syn06 electives slack = p
  { probDegreeUnitFloor = Just (180, 164)
  , probDegreeFloorUnits = M.fromList courses
  , probAllowSlack = slack
  , probModelKind = if slack
      then RelaxedModel (RefWithElectiveUniverse (RefConcretePool (S.fromList [el1, el2]) fixture))
                        (RelaxedUnnamedElectiveUnits M.empty :| [])
      else ExactModel
  }
  where
    courses = (m1, 8) : electives
    p = problem 2 20 courses [slot "m-1" Major [m1]]

-- | A bin-packing-shaped problem: every item must be taken, each term holds at most 10 half-units.
-- Proving the last completion quarter is deliberately beyond a one-second limit.
largeHard :: Problem
largeHard = (problem horizon cap items [(slot "all" GE allCodes) { slotMinCourses = Just n }])
  where
    n = 150
    horizon = 100
    cap = 10
    sizes = [3, 4, 5, 6, 7]
    items = [(course ("B" <> T.pack (show i)), HalfUnits s)
            | (i, s) <- zip [1 :: Int ..] (take n (cycle sizes))]
    allCodes = map fst items

-- Solver plumbing -------------------------------------------------------------------------------------

withSolver :: (LpSolveConfig -> IO ()) -> Assertion
withSolver act = do
  found <- findExecutable "lp_solve"
  case found of
    Nothing -> putStrLn "SKIP: lp_solve not found; skipping a solver test (the guard test reports the missing solver)"
    Just path -> act defaultLpSolveConfig { lpSolverCommand = path }


withCbc :: (CbcConfig -> IO ()) -> Assertion
withCbc act = do
  found <- findExecutable "cbc"
  case found of
    Nothing -> putStrLn "SKIP: cbc not found; skipping a CBC test"
    Just path -> act defaultCbcConfig { cbcSolverCommand = path }

withHighs :: (HighsConfig -> IO ()) -> Assertion
withHighs act = do
  found <- findExecutable "highs"
  case found of
    Nothing -> putStrLn "SKIP: highs not found; skipping a HiGHS test (`mise install` provides it)"
    Just path -> act defaultHighsConfig { highsSolverCommand = path }

iterativeOptimum :: SolverEngine -> Problem -> (Int, HalfUnits) -> Assertion
iterativeOptimum engine p want = do
  r <- solveIterativeWith engine p
  case srOutcome r of
    ProvenOptimal s ties -> do
      assertEqual "iterative optimum (quarters, half-units)" want (solCompletionQuarter s, solAttemptedUnits s)
      mapM_ (\x -> do
               assertEqual "a tie has the same optimum" want (solCompletionQuarter x, solAttemptedUnits x)
               validateSolution p x @?= Right ()) (s : ties)
    other -> assertFailure ("expected a proven optimum, got " ++ show other)

iterativeInfeasible :: SolverEngine -> Problem -> Assertion
iterativeInfeasible engine p = do
  r <- solveIterativeWith engine p
  case srOutcome r of
    ProvenInfeasible _ -> pure ()
    other -> assertFailure ("expected infeasible, got " ++ show other)

withPython :: (FilePath -> IO ()) -> Assertion
withPython act = do
  py <- findExecutable "python3"
  case py of
    Just pyPath -> act pyPath
    Nothing -> putStrLn "SKIP: python3 not found; skipping the CBC lazy-parse test"

withFakeChild :: (FilePath -> IO ()) -> Assertion
withFakeChild act = do
  py <- findExecutable "python3"
  timeoutCommand <- findExecutable "timeout"
  case (py, timeoutCommand) of
    (Just pyPath, Just _) -> act pyPath
    _ -> putStrLn "SKIP: python3/timeout not found; skipping the child-process budget test"

backendOptimum :: Problem -> (Int, HalfUnits) -> Assertion
backendOptimum p want = withSolver $ \cfg -> do
  r <- solveProblemWith cfg p
  case srOutcome r of
    ProvenOptimal s ties -> do
      assertEqual "optimum (quarters, half-units)" want (solCompletionQuarter s, solAttemptedUnits s)
      mapM_ (\x -> do
               assertEqual "a tie has the same optimum" want (solCompletionQuarter x, solAttemptedUnits x)
               validateSolution p x @?= Right ()) (s : ties)
    other -> assertFailure ("expected a proven optimum, got " ++ show other)

backendInfeasible :: Problem -> Assertion
backendInfeasible p = withSolver $ \cfg -> do
  r <- solveProblemWith cfg p
  case srOutcome r of
    ProvenInfeasible _ -> pure ()
    other -> assertFailure ("expected infeasible, got " ++ show other)

termOf :: PlanSolution -> CourseId -> Maybe Int
termOf s c = case [i | (i, pt) <- zip [1 ..] (solTerms s), c `elem` map pcCourse (ptCourses pt)] of
  (i : _) -> Just i
  [] -> Nothing

coursesOf :: PlanSolution -> S.Set CourseId
coursesOf s = S.fromList [pcCourse pc | pt <- solTerms s, pc <- ptCourses pt]

-- Tests -----------------------------------------------------------------------------------------------

planSolveTests :: TestTree
planSolveTests = testGroup "MIP solver backend"
  [ testCase "lp_solve is installed (the guard CI needs)" $ do
      found <- findExecutable "lp_solve"
      case found of
        Nothing -> assertFailure "lp_solve is not installed or not on PATH; the MIP backend cannot run"
        Just path -> assertBool ("lp_solve found at " ++ path) True
  , testGroup "hand-proved optima"
      [ testCase "syn-01: T*=3, 40 half-units" $ backendOptimum syn01 (3, 40)
      , testCase "syn-02: T*=3, 20 half-units, an empty quarter" $ backendOptimum syn02 (3, 20)
      , testCase "syn-03a: double counting allowed, 28 half-units" $ backendOptimum (syn03 True) (2, 28)
      , testCase "syn-03b: double counting disallowed, 38 half-units" $ backendOptimum (syn03 False) (3, 38)
      , testCase "syn-04: slot units decide, 30 half-units" $ backendOptimum syn04 (2, 30)
      , testCase "syn-05a: Y's second-half section clears X" $ backendOptimum (syn05 [y1Sec, y2Sec] False) (1, 20)
      , testCase "syn-05b: with only the clashing section, Y waits a quarter" $
          backendOptimum (syn05 [y1Sec] False) (2, 20)
      , testCase "syn-05c: a rejected TBA section leaves Z unofferable, so impossible" $
          backendInfeasible syn05Reject
      , testCase "syn-05c: admitted, the TBA section gives a one-quarter bound" $
          backendOptimum (syn05 [y1Sec, y2Sec] True) (1, 30)
      , testCase "syn-06a: no electives, the floor cannot be met" $ backendInfeasible (syn06 [] False)
      , testCase "syn-06b: real electives, 18 half-units" $ backendOptimum (syn06 [(el1, 6), (el2, 10)] False) (1, 18)
      , testCase "syn-06c: elective slack, 16 half-units" $ backendOptimum (syn06 [] True) (1, 16)
      ]
  , testGroup "slot grants are counted once"
      [ testCase "a 1-course grant on a 2-course slot leaves exactly one course" $ do
          let sid = SlotId "s-g"
              grant = SlotGrant sid 1 Nothing fixture "WRIT 2"
              rawSlot = (slot "s-g" GE [m1]) { slotMinCourses = Just 2 }
          p <- compiledGrant (grantFacts 1 [(m1, units 8 [])]) [rawSlot] (grantScenario 1 20 [grant])
          map slotMinCourses (probSlots p) @?= [Just 1]
          case srOutcome (solveOracle Nothing p) of
            ProvenOptimal o _ -> do
              validateSolution p o @?= Right ()
              assertEqual "oracle assigns one course" [m1] (M.findWithDefault [] sid (solSlotAssignments o))
              rejectsEmptySlot p o sid (\e -> case e of SlotTooFewCourses s' 0 1 -> s' == sid; _ -> False)
            other -> assertFailure ("oracle: " ++ show other)
          withSolver $ \cfg -> do
            r <- solveProblemWith cfg p
            case srOutcome r of
              ProvenOptimal s _ -> do
                assertEqual "solver slot courses" [m1] (M.findWithDefault [] sid (solSlotAssignments s))
                validateSolution p s @?= Right ()
              other -> assertFailure ("solver: " ++ show other)
      , testCase "an 8-half-unit grant on a 16-half-unit slot leaves exactly one course" $ do
          let sid = SlotId "s-u"
              grant = SlotGrant sid 0 (Just 8) fixture "WRIT 2"
              rawSlot = (slot "s-u" Major [m1]) { slotMinCourses = Nothing, slotMinUnits = Just 16 }
              rec = units 8 [(ScopeSlot sid, KnownApplicable 8 fixture)]
          p <- compiledGrant (grantFacts 1 [(m1, rec)]) [rawSlot] (grantScenario 1 20 [grant])
          map slotMinUnits (probSlots p) @?= [Just 8]
          case srOutcome (solveOracle Nothing p) of
            ProvenOptimal o _ -> do
              validateSolution p o @?= Right ()
              assertEqual "oracle assigns one course" [m1] (M.findWithDefault [] sid (solSlotAssignments o))
              rejectsEmptySlot p o sid (\e -> case e of SlotTooFewUnits s' 0 8 -> s' == sid; _ -> False)
            other -> assertFailure ("oracle: " ++ show other)
          withSolver $ \cfg -> do
            r <- solveProblemWith cfg p
            case srOutcome r of
              ProvenOptimal s _ -> do
                assertEqual "solver slot courses" [m1] (M.findWithDefault [] sid (solSlotAssignments s))
                validateSolution p s @?= Right ()
              other -> assertFailure ("solver: " ++ show other)
      ]
  , testGroup "cross-check against the reference oracle"
      [ testCase "syn-01" $ crossCheck syn01 (3, 40)
      , testCase "syn-02" $ crossCheck syn02 (3, 20)
      , testCase "syn-04" $ crossCheck syn04 (2, 30)
      , testCase "syn-05a" $ crossCheck (syn05 [y1Sec, y2Sec] False) (1, 20)
      , testCase "syn-05b" $ crossCheck (syn05 [y1Sec] False) (2, 20)
      , testCase "syn-06b" $ crossCheck (syn06 [(el1, 6), (el2, 10)] False) (1, 18)
      , testCase "syn-06c" $ crossCheck (syn06 [] True) (1, 16)
      ]
  , testGroup "iterative horizon driver"
      [ testCase "iterative lp_solve matches syn-01's three optima" $ withSolver $ \cfg -> do
          r <- solveIterativeWith (EngineLpSolve cfg) syn01
          case srOutcome r of
            ProvenOptimal s ties -> do
              assertEqual "optimum" (3, 40) (solCompletionQuarter s, solAttemptedUnits s)
              assertEqual "optima" 3 (1 + length ties)
              mapM_ (\x -> validateSolution syn01 x @?= Right ()) (s : ties)
            other -> assertFailure ("expected a proven optimum, got " ++ show other)
      , testCase "iterative syn-02 keeps the seasonal gap empty" $ withSolver $ \cfg -> do
          r <- solveIterativeWith (EngineLpSolve cfg) syn02
          case srOutcome r of
            ProvenOptimal s _ -> do
              assertEqual "optimum" (3, 20) (solCompletionQuarter s, solAttemptedUnits s)
              assertEqual "courses per term" [1, 0, 1] (map (length . ptCourses) (solTerms s))
              validateSolution syn02 s @?= Right ()
            other -> assertFailure ("expected a proven optimum, got " ++ show other)
      , testCase "iterative lp_solve matches syn-03b" $ withSolver $ \cfg ->
          iterativeOptimum (EngineLpSolve cfg) (syn03 False) (3, 38)
      , testCase "iterative syn-06a is infeasible" $ withSolver $ \cfg ->
          iterativeInfeasible (EngineLpSolve cfg) (syn06 [] False)
      , testCase "iterative syn-06c minimises units after proving the horizon" $ withSolver $ \cfg ->
          iterativeOptimum (EngineLpSolve cfg) (syn06 [] True) (1, 16)
      , testCase "K=0: an empty requirement set is proven at quarter 0" $ withSolver $ \cfg -> do
          let p = problem 3 20 [] []
          r <- solveIterativeWith (EngineLpSolve cfg) p
          case srOutcome r of
            ProvenOptimal s _ -> do
              assertEqual "completion" 0 (solCompletionQuarter s)
              assertEqual "attempted units" 0 (solAttemptedUnits s)
              validateSolution p s @?= Right ()
            other -> assertFailure ("expected a proven optimum, got " ++ show other)
      , testCase "an incumbent may finish before the checked horizon" $ withSolver $ \cfg -> do
          let p = problem 3 20 [(course "A 1", 10)] [slot "s" GE [course "A 1"]]
          h <- checkHorizon Nothing (EngineLpSolve cfg) p 3
          case h of
            HorizonOptimal s -> do
              assertEqual "completion" 1 (solCompletionQuarter s)
              validateSolution p s @?= Right ()
            other -> assertFailure ("expected a plan, got " ++ show other)
      , testCase "a proven lower bound on the completion quarter leaves the whole horizon's optimum unchanged" $ withSolver $ \cfg -> do
          -- syn-01 completes in 3 quarters at the soonest. Told that nothing finishes in fewer than 2, or
          -- in fewer than 3, the solve of the whole horizon must still return a valid 3-quarter plan.
          let n = length (probTerms syn01)
              bounded lower = do
                h <- checkHorizonFrom lower Nothing (EngineLpSolve cfg) syn01 n
                case h of
                  HorizonOptimal s -> do
                    assertEqual ("completion, bounded below by " ++ show lower) 3 (solCompletionQuarter s)
                    validateSolution syn01 s @?= Right ()
                  other -> assertFailure ("expected a proven plan, got " ++ show other)
          mapM_ bounded [0, 2, 3]
      , testCase "units are minimised only after the horizon proof" $ withSolver $ \cfg -> do
          let a = course "A 1"
              b = course "B 1"
              p = problem 1 20 [(a, 10), (b, 6)] [slot "s" GE [a, b]]
          r <- solveIterativeWith (EngineLpSolve cfg) p
          case srOutcome r of
            ProvenOptimal s _ -> do
              assertEqual "attempted units" 6 (solAttemptedUnits s)
              assertEqual "only the lighter alternative" (S.singleton b) (coursesOf s)
              validateSolution p s @?= Right ()
            other -> assertFailure ("expected a proven optimum, got " ++ show other)
      , testCase "iterative CBC matches syn-01" $ withCbc $ \cfg ->
          iterativeOptimum (EngineCbc cfg) syn01 (3, 40)
      , testCase "iterative HiGHS matches syn-01, ties included" $ withHighs $ \cfg ->
          iterativeOptimum (EngineHighs cfg) syn01 (3, 40)
      , testCase "iterative HiGHS proves syn-06a infeasible" $ withHighs $ \cfg ->
          iterativeInfeasible (EngineHighs cfg) (syn06 [] False)
      , testCase "a HiGHS solve leaves no log file where the planner runs" $ withHighs $ \cfg -> do
          stale <- doesFileExist "Highs.log"
          when stale (removeFile "Highs.log")
          iterativeOptimum (EngineHighs cfg) syn01 (3, 40)
          left <- doesFileExist "Highs.log"
          assertBool "HiGHS wrote Highs.log into the working directory" (not left)
      , testCase "HiGHS under a budget still proves syn-03b: its limit and the kill are both wall-clock" $ withHighs $ \cfg -> do
          r <- solveIterativeWithBudget (Just 30) (EngineHighs cfg) (syn03 False)
          case srOutcome r of
            ProvenOptimal s _ -> assertEqual "optimum" (3, 38) (solCompletionQuarter s, solAttemptedUnits s)
            other -> assertFailure ("expected a proven optimum, got " ++ show other)
      , testCase "prefix probes are cheap: sixteen of them leave most of the budget for the whole horizon" $ do
          assertBool "a probe gets some time" (probeSlice 20 > 0)
          assertBool "sixteen probes use under half the budget" (16 * probeSlice 20 < 10)
          assertBool "the solver is asked to stop before it is killed" (softLimit 10 < 10 && softLimit 10 > 0)
      , testCase "an exhausted global budget is unknown, not a crash" $ do
          r <- solveIterativeWithBudget (Just 0) (EngineLpSolve defaultLpSolveConfig) syn01
          case srOutcome r of
            Unknown _ -> pure ()
            other -> assertFailure ("expected unknown at a zero budget, got " ++ show other)
      , testCase "a CBC lazy solution parse error becomes Unknown" $ withPython $ \py -> do
          let fake = defaultCbcConfig
                { cbcSolverCommand = py
                , cbcSolverArgs =
                    [ "-c"
                    , "import sys; open(sys.argv[-1],'w').write('Stopped on time (no integer solution - continuous used) - objective value 0\\n')"
                    ]
                }
          r <- solveIterativeWith (EngineCbc fake) syn01
          case srOutcome r of
            Unknown why -> assertBool ("parse error surfaced: " ++ T.unpack why) ("parse" `T.isInfixOf` T.toLower why)
            other -> assertFailure ("expected Unknown from a malformed CBC solution, got " ++ show other)
      , testCase "a global wall-clock budget kills a child solver" $ withFakeChild $ \py -> do
          let fake = defaultCbcConfig
                { cbcSolverCommand = py
                , cbcSolverArgs = ["-c", "import time; time.sleep(30)"]
                }
          started <- getCurrentTime
          r <- solveIterativeWithBudget (Just 0.4) (EngineCbc fake) syn01
          finished <- getCurrentTime
          assertBool "the child was killed near the budget" (diffUTCTime finished started < 5)
          case srOutcome r of
            ProvenOptimal _ _ -> assertFailure "claimed an optimum with a sleeping solver"
            FeasibleNotProvenOptimal _ _ -> pure ()
            Unknown _ -> pure ()
            other -> assertFailure ("unexpected outcome with a sleeping solver: " ++ show other)
      ]
  , testGroup "ties and statuses"
      [ testCase "syn-01 has exactly three course-schedule optima" $ withSolver $ \cfg -> do
          r <- solveProblemWith cfg syn01
          case srOutcome r of
            ProvenOptimal s ties -> do
              assertEqual "optima" 3 (1 + length ties)
              mapM_ (\x -> assertEqual "A first, every time" (Just 1) (termOf x a1)) (s : ties)
              mapM_ (\x -> validateSolution syn01 x @?= Right ()) (s : ties)
            other -> assertFailure ("expected a proven optimum, got " ++ show other)
      , testCase "syn-05a: the chosen CRN is Y2" $ withSolver $ \cfg -> do
          r <- solveProblemWith cfg (syn05 [y1Sec, y2Sec] False)
          case srOutcome r of
            ProvenOptimal s _ ->
              assertEqual "Y2" [Just (Crn "Y2")]
                [pcCrn pc | pt <- solTerms s, pc <- ptCourses pt, pcCourse pc == yc]
            other -> assertFailure ("expected a proven optimum, got " ++ show other)
      , testCase "syn-04: every optimum takes the three G courses" $ withSolver $ \cfg -> do
          r <- solveProblemWith cfg syn04
          case srOutcome r of
            ProvenOptimal s ties ->
              mapM_ (\x -> assertEqual "three G courses" (S.fromList [g1, g2, g3]) (coursesOf x)) (s : ties)
            other -> assertFailure ("expected a proven optimum, got " ++ show other)
      , testCase "a 1-second limit never claims ProvenOptimal" $ withSolver $ \cfg -> do
          r <- solveProblemWith cfg { lpTimeLimitSeconds = Just 1 } largeHard
          case srOutcome r of
            ProvenOptimal _ _ -> assertFailure "claimed ProvenOptimal after a one-second limit"
            FeasibleNotProvenOptimal _ _ -> pure ()
            Unknown _ -> pure ()
            other -> assertFailure ("unexpected outcome after a one-second limit: " ++ show other)
      ]
  ]

crossCheck :: Problem -> (Int, HalfUnits) -> Assertion
crossCheck p want = withSolver $ \cfg -> do
  case srOutcome (solveOracle Nothing p) of
    ProvenOptimal o oties -> do
      assertEqual "oracle optimum" want (solCompletionQuarter o, solAttemptedUnits o)
      mapM_ (\x -> validateSolution p x @?= Right ()) (o : oties)
    other -> assertFailure ("oracle did not prove an optimum: " ++ show other)
  r <- solveProblemWith cfg p
  case srOutcome r of
    ProvenOptimal b bties -> do
      assertEqual "backend optimum" want (solCompletionQuarter b, solAttemptedUnits b)
      mapM_ (\x -> validateSolution p x @?= Right ()) (b : bties)
    other -> assertFailure ("backend did not prove an optimum: " ++ show other)
