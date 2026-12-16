{-# LANGUAGE OverloadedStrings #-}
-- | Hand-built problems with optima proved by hand (docs/degree-planner-design.md §10): the reference oracle
-- must find exactly those optima, every plan it returns must pass the independent validator, and the
-- validator must reject each single broken constraint.
module PlanIRSpec (planIRTests) where

import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase, (@?=))

import Plan.Facts
import Plan.IR
import Plan.Scenario (DoubleCountPolicy (..), ElectiveReference (..))
import Plan.Validate
import PlanOracle

-- Building blocks -------------------------------------------------------------------------------------

course :: Text -> CourseId
course = CourseId

term :: Int -> TermId
term i = TermId ("T" <> T.pack (show i))

fixture :: Provenance
fixture = FromSource "PlanIRSpec" "hand-built fixture"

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

-- | Run the oracle and require a proven optimum of (quarters, attempted half-units), every tie valid.
optimum :: Problem -> (Int, HalfUnits) -> IO (PlanSolution, [PlanSolution])
optimum p want = case srOutcome (solveOracle Nothing p) of
  ProvenOptimal s ties -> do
    assertEqual "optimum (quarters, half-units)" want (solCompletionQuarter s, solAttemptedUnits s)
    mapM_ (\x -> do
             assertEqual "tie has the same optimum" want (solCompletionQuarter x, solAttemptedUnits x)
             validateSolution p x @?= Right ()) (s : ties)
    pure (s, ties)
  other -> assertFailure ("expected a proven optimum, got " ++ show other)

infeasible :: Problem -> Assertion
infeasible p = case srOutcome (solveOracle Nothing p) of
  ProvenInfeasible _ -> pure ()
  other -> assertFailure ("expected infeasible, got " ++ show other)

termOf :: PlanSolution -> CourseId -> Maybe Int
termOf s c = case [i | (i, pt) <- zip [1 ..] (solTerms s), c `elem` map pcCourse (ptCourses pt)] of
  (i : _) -> Just i
  [] -> Nothing

coursesOf :: PlanSolution -> S.Set CourseId
coursesOf s = S.fromList [pcCourse pc | pt <- solTerms s, pc <- ptCourses pt]

rejects :: String -> (ValidationError -> Bool) -> Either (NonEmpty ValidationError) () -> Assertion
rejects what p r = case r of
  Right () -> assertFailure ("accepted a plan with " ++ what)
  Left es -> assertBool ("no " ++ what ++ " among " ++ show (NE.toList es)) (any p (NE.toList es))

mapTerms :: (Int -> PlannedTerm -> PlannedTerm) -> PlanSolution -> PlanSolution
mapTerms f s = s { solTerms = zipWith f [1 ..] (solTerms s) }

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

xSec, y1Sec, y2Sec, zSec :: SectionFact
xSec = section "X1" x1 (timed (20270104, 20270326) [Mon, Wed] (600, 720))
y1Sec = section "Y1" yc (timed (20270104, 20270212) [Mon, Wed] (600, 720))
y2Sec = section "Y2" yc (timed (20270215, 20270326) [Tue, Thu] (600, 720))
zSec = section "Z1" zc (SectionSchedule InPerson [] False [UnresolvedMeeting "TBA" "Lab" "TBA TBA" "in-person TBA"])

yc, zc :: CourseId
yc = course "Y 1"; zc = course "Z 1"

-- | Two section-constrained terms, cap 15 units. @ySecs@: Y's sections; @withZ@: Z required and offered in T1.
syn05 :: [SectionFact] -> Bool -> Problem
syn05 ySecs withZ = base { probOfferings = M.fromList [(term 1, mode (zSecs ++ common)), (term 2, mode common)] }
  where
    zs = [(zc, 10) | withZ]
    base = problem 2 30 ([(x1, 10), (yc, 10)] ++ zs) ([slot "s-x" GE [x1], slot "s-y" GE [yc]] ++ [slot "s-z" GE [zc] | withZ])
    common = [(x1, [xSec]), (yc, ySecs)]
    zSecs = [(zc, [zSec]) | withZ]
    mode secs = let m = M.fromList secs in SectionConstrained m (conflictPairs m)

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

-- Tests -----------------------------------------------------------------------------------------------

planIRTests :: TestTree
planIRTests = testGroup "minimum-quarter planning model"
  [ testGroup "the reference oracle finds the hand-proved optimum"
      [ testCase "syn-01: the chain starts in the first quarter; D can sit in any of the three" $ do
          (s, ties) <- optimum syn01 (3, 40)
          assertEqual "ties" 3 (length (s : ties))
          assertBool "A first, every time" (all (\x -> termOf x a1 == Just 1) (s : ties))
      , testCase "syn-02: an empty quarter while waiting for B" $ do
          (s, ties) <- optimum syn02 (3, 20)
          assertEqual "one plan" 0 (length ties)
          assertEqual "B in T3" (Just 3) (termOf s b1)
          assertEqual "T2 empty" [] (ptCourses (solTerms s !! 1))
      , testCase "syn-03a: CHEM 1A counts for physics, lab and the major" $ do
          (s, _) <- optimum (syn03 True) (2, 28)
          assertEqual "three courses" 3 (S.size (coursesOf s))
      , testCase "syn-03b: without GE/major double counting it takes a fourth course and a third quarter" $ do
          (s, _) <- optimum (syn03 False) (3, 38)
          assertEqual "four courses" 4 (S.size (coursesOf s))
      , testCase "syn-04: slot units, not attempted units, decide a unit-based slot" $ do
          (s, ties) <- optimum syn04 (2, 30)
          assertBool "always the three G courses" (all (\x -> coursesOf x == S.fromList [g1, g2, g3]) (s : ties))
      , testCase "syn-05a: Y's second-half section clears X" $ do
          (s, _) <- optimum (syn05 [y1Sec, y2Sec] False) (1, 20)
          assertEqual "Y2" [Just (Crn "Y2")] [pcCrn pc | pt <- solTerms s, pc <- ptCourses pt, pcCourse pc == yc]
      , testCase "syn-05b: with only the clashing section, Y waits a quarter" $
          () <$ optimum (syn05 [y1Sec] False) (2, 20)
      , testCase "syn-05c: a section with an unresolved meeting, excluded, makes the plan impossible" $
          infeasible ((syn05 [y1Sec, y2Sec] True) { probOfferings = M.adjust dropZ (term 1) (probOfferings (syn05 [y1Sec, y2Sec] True)) })
      , testCase "syn-05c: admitted as a relaxation, it is a one-quarter lower bound" $ do
          let p = (syn05 [y1Sec, y2Sec] True)
                    { probModelKind = RelaxedModel RefExactSameScenario (RelaxedUnresolvedMeetings [term 1] :| []) }
          _ <- optimum p (1, 30)
          srModelKind (solveOracle Nothing p) @?= probModelKind p
      , testCase "syn-06a: no electives, the 90-unit floor cannot be met" $
          infeasible (syn06 [] False)
      , testCase "syn-06b: a real 5-unit elective meets it in one quarter" $ do
          (s, _) <- optimum (syn06 [(el1, 6), (el2, 10)] False) (1, 18)
          assertEqual "M 1 and EL 2" (S.fromList [m1, el2]) (coursesOf s)
      , testCase "syn-06c: unnamed elective units give 8 units, a lower bound on 6b's 9" $ do
          (s, _) <- optimum (syn06 [] True) (1, 16)
          assertEqual "4 units of slack in T1" 8 (ptElectiveSlack (head (solTerms s)))
      ]
  , testGroup "stopping early"
      [ testCase "stopped before any feasible plan: unknown" $
          case srOutcome (solveOracle (Just 1) syn01) of
            Unknown _ -> pure ()
            other -> assertFailure ("expected unknown, got " ++ show other)
      , testCase "stopped with a plan in hand: feasible, not proven optimal, and valid" $
          case [s | n <- [1 .. 300], FeasibleNotProvenOptimal s _ <- [srOutcome (solveOracle (Just n) syn01)]] of
            (s : _) -> validateSolution syn01 s @?= Right ()
            [] -> assertFailure "no step limit gave a feasible but unproven plan"
      ]
  , testGroup "the validator rejects one broken constraint at a time"
      [ testCase "a course before its prerequisite" $ do
          (s, _) <- optimum syn01 (3, 40)
          let moveC i pt
                | i == 2 = pt { ptCourses = ptCourses pt ++ [pc | pc <- planned s, pcCourse pc == c1] }
                | otherwise = pt { ptCourses = [pc | pc <- ptCourses pt, pcCourse pc /= c1] }
          rejects "an unmet prerequisite" (\e -> case e of PrereqUnmet _ c _ -> c == c1; _ -> False)
            (validateSolution syn01 (mapTerms moveC s))
      , testCase "a course taken twice" $ do
          (s, _) <- optimum syn01 (3, 40)
          let dup i pt = if i == 3 then pt { ptCourses = ptCourses pt ++ [pc | pc <- planned s, pcCourse pc == a1] } else pt
          rejects "a repeated course" (\e -> case e of TakenTwice c -> c == a1; _ -> False)
            (validateSolution syn01 (mapTerms dup s))
      , testCase "a stale unit total" $ do
          (s, _) <- optimum syn01 (3, 40)
          rejects "a summary mismatch" (\e -> case e of SummaryUnitsMismatch Attempted _ _ -> True; _ -> False)
            (validateSolution syn01 s { solAttemptedUnits = 38 })
      , testCase "a requirement left unassigned" $ do
          (s, _) <- optimum syn01 (3, 40)
          rejects "an unassigned slot" (\e -> case e of SlotUnassigned (SlotId "s-d") -> True; _ -> False)
            (validateSolution syn01 s { solSlotAssignments = M.delete (SlotId "s-d") (solSlotAssignments s) })
      , testCase "a quarter over the cap" $ do
          (s, _) <- optimum syn01 (3, 40)
          rejects "an exceeded cap" (\e -> case e of CapExceeded {} -> True; _ -> False)
            (validateSolution syn01 { probTermCaps = M.map (const 10) (probTermCaps syn01) } s)
      , testCase "elective slack where the problem allows none" $ do
          (s, _) <- optimum (syn06 [(el1, 6), (el2, 10)] False) (1, 18)
          let addSlack i pt = if i == 2 then pt { ptElectiveSlack = 2 } else pt
          rejects "disallowed slack" (\e -> case e of SlackNotAllowed {} -> True; _ -> False)
            (validateSolution (syn06 [(el1, 6), (el2, 10)] False) (mapTerms addSlack s))
      , testCase "two clashing sections in one quarter" $ do
          let p = syn05 [y1Sec, y2Sec] False
          (s, _) <- optimum p (1, 20)
          let swap _ pt = pt { ptCourses = [if pcCourse pc == yc then pc { pcCrn = Just (Crn "Y1") } else pc | pc <- ptCourses pt] }
          rejects "a section conflict" (\e -> case e of SectionConflict {} -> True; _ -> False)
            (validateSolution p (mapTerms swap s))
      , testCase "one course in two slots of a mutex group" $ do
          let p = syn03 False
          (s, _) <- optimum p (3, 38)
          let assigned = M.insert (SlotId "major-1") [chem] (solSlotAssignments s)
          rejects "a mutex violation" (\e -> case e of MutexViolated c _ -> c == chem; _ -> False)
            (validateSolution p s { solSlotAssignments = assigned })
      , testCase "too few units in a unit-based slot" $ do
          (s, _) <- optimum syn04 (2, 30)
          rejects "a unit shortfall" (\e -> case e of SlotTooFewUnits {} -> True; _ -> False)
            (validateSolution syn04 s { solSlotAssignments = M.fromList [(SlotId "s-units", [g1, g2])] })
      , testCase "the degree floor missed" $ do
          let p = syn06 [(el1, 6), (el2, 10)] False
          (s, _) <- optimum p (1, 18)
          let dropEl2 _ pt = pt { ptCourses = [pc | pc <- ptCourses pt, pcCourse pc /= el2] }
          rejects "an unmet floor" (\e -> case e of FloorUnmet {} -> True; _ -> False)
            (validateSolution p (mapTerms dropEl2 s))
      ]
  ]
  where
    planned s = concatMap ptCourses (solTerms s)
    dropZ (SectionConstrained secs cs) = SectionConstrained (M.delete zc secs) cs
    dropZ mode = mode
