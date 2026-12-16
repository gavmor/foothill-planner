{-# LANGUAGE OverloadedStrings #-}
-- | Facts + scenario -> Problem: fail-closed unit handling, scenario policies, compile -> oracle -> validate
-- round trips on the synthetic fixtures, and the relaxation check's acceptances and rejections.
module PlanCompileSpec (planCompileTests) where

import Data.Aeson (eitherDecode, encode)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase, (@?=))

import Ingest.Catalog (Line (..), parseCatalog)
import Plan.Adapt (SlotSource (..), adaptSlots, emptyAliases)
import Plan.Compile
import Plan.Facts
import Plan.IR
import Plan.Scenario
import Plan.Solve (defaultLpSolveConfig, solveProblemWith)
import Plan.Validate
import PlanOracle
import qualified Requirements as R
import TestPaths (testData)

-- Building blocks -------------------------------------------------------------------------------------

fixture :: Provenance
fixture = FromSource "PlanCompileSpec" "hand-built fixture"

course :: Text -> CourseId
course = CourseId

term :: Int -> TermId
term i = TermId ("T" <> T.pack (show i))

degree :: UnitScope
degree = ScopeDegreeFloor "AS"

-- | Attempted = earned = @u@; degree-floor units as given.
units :: HalfUnits -> [(UnitScope, ApplicabilityEvidence)] -> CourseUnitRecord
units u scoped = CourseUnitRecord u u TransferBoth (M.fromList scoped)

counts :: HalfUnits -> CourseUnitRecord
counts u = units u [(degree, KnownApplicable u fixture)]

asyncSection :: Text -> CourseId -> SectionFact
asyncSection crn c = SectionFact (Crn crn) c (SectionSchedule FullyOnlineAsync [] True []) OpenSection fixture

-- | Every course offered every term in one asynchronous section.
catalog :: Int -> [(CourseId, CourseUnitRecord)] -> CatalogFacts
catalog n cs = CatalogFacts
  { cfUnits = M.fromList cs
  , cfPrereqs = M.empty
  , cfCoreqs = M.empty
  , cfExclusions = []
  , cfOfferings =
      [ ExactTermSchedule (term i) (M.fromList [(c, [asyncSection (cid c <> "-" <> T.pack (show i)) c]) | (c, _) <- cs]) fixture
      | i <- [1 .. n] ]
  }
  where cid (CourseId t) = t

scenario :: Int -> HalfUnits -> Scenario
scenario n cap = Scenario
  { scenHorizon = [(term i, Winter) | i <- [1 .. n]]
  , scenHeldCourses = M.empty
  , scenSlotGrants = []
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

slot :: Text -> SlotGroup -> [CourseId] -> RequirementSlot
slot i g cs = RequirementSlot (SlotId i) i g (S.fromList cs) (Just 1) Nothing False S.empty fixture

compiled :: CatalogFacts -> [RequirementSlot] -> Scenario -> IO Problem
compiled f ss sc = either (assertFailure . ("compile: " ++) . show) pure (compileProblem f ss sc)

failsWith :: String -> (CompileError -> Bool) -> Either CompileError Problem -> Assertion
failsWith what p r = case r of
  Left e -> assertBool ("expected " ++ what ++ ", got " ++ show e) (p e)
  Right _ -> assertFailure ("compiled although " ++ what ++ " was expected")

optimum :: Problem -> (Int, HalfUnits) -> IO PlanSolution
optimum p want = case srOutcome (solveOracle Nothing p) of
  ProvenOptimal s ties -> do
    assertEqual "optimum (quarters, half-units)" want (solCompletionQuarter s, solAttemptedUnits s)
    mapM_ (\x -> validateSolution p x @?= Right ()) (s : ties)
    pure s
  other -> assertFailure ("expected a proven optimum, got " ++ show other)

infeasible :: Problem -> Assertion
infeasible p = case srOutcome (solveOracle Nothing p) of
  ProvenInfeasible _ -> pure ()
  other -> assertFailure ("expected infeasible, got " ++ show other)

relaxes :: Problem -> Problem -> Assertion
relaxes ref rel = verifyRelaxes ref rel @?= Right ()

doesNotRelax :: String -> Problem -> Problem -> Assertion
doesNotRelax what ref rel = case verifyRelaxes ref rel of
  Left _ -> pure ()
  Right () -> assertFailure ("accepted as a relaxation: " ++ what)

-- Fixtures built from facts ---------------------------------------------------------------------------

chem, engr, econ, astr, anth2a, anth2b, soc2, anth1l :: CourseId
chem = course "CHEM 1A"; engr = course "ENGR 10"; econ = course "ECON 1"; astr = course "ASTR 10A"
anth2a = course "ANTH 2A"; anth2b = course "ANTH 2B"; soc2 = course "SOC 2"; anth1l = course "ANTH 1L"

syn03 :: Bool -> IO Problem
syn03 geAndMajor = compiled
  (catalog 3 [(c, units u []) | (c, u) <- [(chem, 10), (engr, 10), (econ, 10), (astr, 8), (anth2a, 8), (anth2b, 8), (soc2, 6), (anth1l, 3)]])
  [ (slot "ge-soc" GE [soc2, anth2a, anth2b, econ])
      { slotMinCourses = Just 2, slotDistinctSubjects = True, slotExcludedSubjects = S.singleton (Subject "SOC") }
  , slot "ge-phys" GE [chem, astr]
  , slot "ge-lab" LabGE [chem, anth1l]
  , slot "major-1" Major [chem, engr] ]
  (scenario 3 18) { scenDoubleCount = DoubleCountPolicy geAndMajor (S.singleton (SlotId "ge-lab")) [] }

x1, yc, zc :: CourseId
x1 = course "X 1"; yc = course "Y 1"; zc = course "Z 1"

timed :: (Int, Int) -> [DayOfWeek] -> SectionSchedule
timed (from, to) days = SectionSchedule InPerson [MeetingBlock (DateRange from to) (S.fromList days) 600 720] False []

-- | X clashes with Y's first-half section, not its second; Z, only in T1, has an in-person TBA lab.
syn05Facts :: CatalogFacts
syn05Facts = CatalogFacts
  { cfUnits = M.fromList [(c, units 10 []) | c <- [x1, yc, zc]]
  , cfPrereqs = M.empty, cfCoreqs = M.empty, cfExclusions = []
  , cfOfferings = [ExactTermSchedule (term i) (M.fromList (secs i)) fixture | i <- [1, 2]]
  }
  where
    sec crn c sched = SectionFact (Crn crn) c sched OpenSection fixture
    secs i =
      [ (x1, [sec ("X" <> n) x1 (timed (20270104, 20270326) [Mon, Wed])])
      , (yc, [sec ("Y1-" <> n) yc (timed (20270104, 20270212) [Mon, Wed]), sec ("Y2-" <> n) yc (timed (20270215, 20270326) [Tue, Thu])]) ]
      ++ [ (zc, [sec "Z1" zc (SectionSchedule InPerson [] False [UnresolvedMeeting "TBA" "Lab" "TBA TBA" "in-person TBA"])]) | i == 1 ]
      where n = T.pack (show i)

syn05 :: TBAPolicy -> IO Problem
syn05 policy = compiled syn05Facts [slot "s-x" GE [x1], slot "s-y" GE [yc], slot "s-z" GE [zc]]
  (scenario 2 30) { scenTBAPolicy = policy }

m1, el1, el2 :: CourseId
m1 = course "M 1"; el1 = course "EL 1"; el2 = course "EL 2"

syn06Facts :: CatalogFacts
syn06Facts = catalog 2 [(m1, counts 8), (el1, counts 6), (el2, counts 10)]

syn06 :: ElectivePolicy -> IO Problem
syn06 policy = compiled syn06Facts [slot "m-1" Major [m1]]
  (scenario 2 20) { scenDegreeUnitFloor = Just (180, degree), scenQualifyingEarnedUnits = (164, fixture), scenElectives = policy }

pool :: ElectivePolicy
pool = ConcreteElectives (S.fromList [el1, el2]) fixture

slack :: ElectivePolicy
slack = RelaxedElectiveSlack (RefConcretePool (S.fromList [el1, el2]) fixture)

-- Tests -----------------------------------------------------------------------------------------------

planCompileTests :: TestTree
planCompileTests = testGroup "compiling facts and a scenario into a problem"
  [ testGroup "unknowns fail the compile; scenario policies apply"
      [ testCase "catalog count and unit floors both reach the compiler and oracle" $ do
          let rows heading = map (`Line` False) ["Course List", heading, "16-18"]
                ++ map (`Line` True) ["THTR 20B", "THTR 21A", "THTR 25", "THTR 27"]
              adapted heading = do
                (raw, _, _) <- parseCatalog (rows heading)
                decoded <- eitherDecode (encode raw)
                pure (fst (adaptSlots emptyAliases [SlotSource "fixture" decoded]))
              make unitsPerCourse count = do
                let sid = SlotId "select-1"
                    cs = take count (map course ["THTR 20B", "THTR 21A", "THTR 25", "THTR 27"])
                    rec = units unitsPerCourse [(ScopeSlot sid, KnownApplicable unitsPerCourse fixture)]
                pure (catalog 1 [(c, rec) | c <- cs])
          both <- either assertFailure pure (adapted "Complete four courses from List A:")
          onlyUnits <- either assertFailure pure (adapted "Select 16 units from the following:")
          f3 <- make 12 3
          f4short <- make 6 4
          f4 <- make 8 4
          p3 <- compiled f3 both (scenario 1 100)
          p4short <- compiled f4short both (scenario 1 100)
          p4 <- compiled f4 both (scenario 1 100)
          pu <- compiled f3 onlyUnits (scenario 1 100)
          mapM_ infeasible [p3, p4short]
          _ <- optimum p4 (1, 32)
          _ <- optimum pu (1, 36)
          mapM_ (\p -> do
            result <- solveProblemWith defaultLpSolveConfig p
            case srOutcome result of
              ProvenInfeasible _ -> pure ()
              other -> assertFailure ("solver expected infeasible: " ++ show other)) [p3, p4short]
          mapM_ (\p -> do
            result <- solveProblemWith defaultLpSolveConfig p
            case srOutcome result of
              ProvenOptimal s _ -> validateSolution p s @?= Right ()
              other -> assertFailure ("solver expected feasible: " ++ show other)) [p4, pu]
      , testCase "two courses and nine units independently survive grants and validation" $ do
          let sid = SlotId "select-1"
              big = course "X 1"
              small1 = course "X 2"
              small2 = course "X 3"
              rows = map (`Line` False) ["Course List", "Complete two courses from List A:", "9-10"]
                ++ map (`Line` True) ["X 1", "X 2", "X 3"]
              rec u = units u [(ScopeSlot sid, KnownApplicable u fixture)]
              facts = catalog 1 [(big, rec 18), (small1, rec 8), (small2, rec 8)]
          (raw, _, _) <- either assertFailure pure (parseCatalog rows)
          decoded <- either assertFailure pure (eitherDecode (encode raw))
          let (ss, _) = adaptSlots emptyAliases [SlotSource "fixture" decoded]
          p <- compiled facts ss (scenario 1 100)
          s <- optimum p (1, 26)
          let errors assigned = case validateSolution p s { solSlotAssignments = M.singleton sid assigned } of
                Left es -> foldr (:) [] es
                Right () -> []
          assertBool "nine units alone fails count" (SlotTooFewCourses sid 1 2 `elem` errors [big])
          assertBool "two four-unit courses fail units" (SlotTooFewUnits sid 16 18 `elem` errors [small1, small2])
          result <- solveProblemWith defaultLpSolveConfig p
          case srOutcome result of
            ProvenOptimal solution _ -> do
              solAttemptedUnits solution @?= 26
              validateSolution p solution @?= Right ()
            other -> assertFailure ("solver: " ++ show other)
          let grant = SlotGrant sid 1 (Just 8) fixture "WRIT 2"
          pg <- compiled facts ss (scenario 1 100) { scenSlotGrants = [grant] }
          map slotMinCourses (probSlots pg) @?= [Just 1]
          map slotMinUnits (probSlots pg) @?= [Just 10]
          resultGrant <- solveProblemWith defaultLpSolveConfig pg
          case srOutcome resultGrant of
            ProvenOptimal solution _ -> do
              solAttemptedUnits solution @?= 18
              validateSolution pg solution @?= Right ()
            other -> assertFailure ("solver with grant: " ++ show other)
          failsWith "a count grant without units" (== SlotGrantMissingUnits sid) $
            compileProblem facts ss (scenario 1 100) { scenSlotGrants = [SlotGrant sid 1 Nothing fixture "WRIT 2"] }
      , testCase "versioned theatre programs enforce both floors and core/support mutex" $ do
          let files = [("theatre-arts-aat-2026-2027", True), ("theatre-arts-aat-2025-2026-audit-scenario", False)]
              sid = SlotId "select-1"
              production = course "THTR 49A"
              support = map course ["THTR 20B", "THTR 21A", "THTR 25", "THTR 27"]
              base = map course ["THTR 1", "THTR 20A"] ++ [production]
              scoped = units 8 [(ScopeSlot sid, KnownApplicable 8 fixture)]
              facts cs = catalog 1 [(c, scoped) | c <- cs]
          mapM_ (\(name, has42) -> do
            raw <- R.loadSlots (testData ++ "/programs/" ++ name ++ ".json")
            let (ss, _) = adaptSlots emptyAliases [SlotSource name raw]
                supportSlots = [s | s <- ss, slotId s == sid]
            map slotMinCourses supportSlots @?= [Just 4]
            map slotMinUnits supportSlots @?= [Just 32]
            map slotCodes supportSlots @?=
              [S.fromList (map course (["THTR 20B", "THTR 21A", "THTR 25", "THTR 27", "THTR 40A",
                                        "THTR 43A", "THTR 45A", "THTR 47A", "THTR 49A"]
                                       ++ ["THTR 42" | has42]))]
            let noEvidence = catalog 1 [(production, units 8 [])]
            failsWith "missing support applicability" (\e -> case e of UnknownSlotApplicability s c _ -> s == sid && c == production; _ -> False) $
              compileProblem noEvidence ss (scenario 1 100)
            blocked <- compiled (facts (base ++ take 3 support)) ss (scenario 1 100)
            assertBool "core and support share a major mutex" (any (S.fromList [SlotId "thtr49a", sid] `S.isSubsetOf`) (probMutexGroups blocked))
            infeasible blocked
            blockedResult <- solveProblemWith defaultLpSolveConfig blocked
            case srOutcome blockedResult of
              ProvenInfeasible _ -> pure ()
              other -> assertFailure ("shared production must not fill both slots: " ++ show other)
            feasible <- compiled (facts (base ++ support)) ss (scenario 1 100)
            solution <- optimum feasible (1, 56)
            validateSolution feasible solution @?= Right ()) files
      , testCase "a course with no degree-floor evidence under a floor" $
          failsWith "unknown degree-floor applicability" (\e -> case e of UnknownDegreeFloorApplicability c _ _ -> c == m1; _ -> False) $
            compileProblem (catalog 1 [(m1, units 8 [])]) [slot "m-1" Major [m1]]
              (scenario 1 20) { scenDegreeUnitFloor = Just (180, degree) }
      , testCase "a held course with no units for a unit-based slot" $ do
          let held = course "H 1"
          failsWith "unknown slot applicability" (\e -> case e of UnknownSlotApplicability _ c _ -> c == held; _ -> False) $
            compileProblem (catalog 1 [(m1, units 8 [(ScopeSlot (SlotId "s-u"), KnownApplicable 8 fixture)])])
              [(slot "s-u" Major [m1, held]) { slotMinCourses = Nothing, slotMinUnits = Just 16 }]
              (scenario 1 20) { scenHeldCourses = M.singleton held (HeldCourse (Just (units 8 [])) fixture) }
      , testCase "a held equivalent with no units never borrows the catalog course's slot figure" $ do
          let equivalent = course "EQ 1"
              sourced = units 8 [(ScopeSlot (SlotId "s-u"), KnownApplicable 8 fixture)]
          failsWith "unknown slot applicability" (\e -> case e of UnknownSlotApplicability _ c _ -> c == equivalent; _ -> False) $
            compileProblem (catalog 1 [(m1, sourced), (equivalent, sourced)])
              [(slot "s-u" Major [m1, equivalent]) { slotMinCourses = Nothing, slotMinUnits = Just 16 }]
              (scenario 1 20) { scenHeldCourses = M.singleton equivalent (HeldCourse Nothing fixture) }
      , testCase "known not to count is zero, not unknown" $ do
          p <- compiled (catalog 1 [(m1, units 8 [(degree, KnownNotApplicable fixture)])]) [slot "m-1" Major [m1]]
                 (scenario 1 20) { scenDegreeUnitFloor = Just (180, degree) }
          M.lookup m1 (probDegreeFloorUnits p) @?= Just 0
      , testCase "high-school dual-enrollment sections cannot be allowed" $
          failsWith "dual enrollment refused" (== DualEnrollmentNotAllowedInScenario) $
            compileProblem (catalog 1 [(m1, counts 8)]) [] (scenario 1 20) { scenAllowedStatuses = S.fromList [OpenSection, DualEnrollmentHS] }
      , testCase "a season with no snapshot is a term that offers nothing; a season the projection omits fails" $ do
          let summer = TermId "2027M"
              scen = (scenario 1 20)
                { scenHorizon = [(term 1, Winter), (summer, Summer)]
                , scenTermCaps = M.fromList [(term 1, ExplicitTermCap 20 fixture), (summer, ExplicitTermCap 20 fixture)]
                , scenOfferingProjection = ProjectBySeason (M.singleton Summer NothingOffered)
                }
              facts = catalog 1 [(m1, counts 8)]
          p <- compiled facts [slot "s-1" Major [m1]] scen
          M.lookup summer (probOfferings p) @?= Just (CourseProjected M.empty)
          assertBool "the empty term is a stated assumption"
            (or [rule == "no-season-snapshot" | FromScenario rule _ <- probAssumptions p])
          failsWith "a season the projection does not cover" (== MissingHistoricalSnapshot summer Summer) $
            compileProblem facts [slot "s-1" Major [m1]] scen { scenOfferingProjection = ProjectBySeason M.empty }
      , testCase "a grant reduces a slot's count; a grant without units cannot count toward a unit slot" $ do
          let grant = SlotGrant (SlotId "s-2") 1 Nothing fixture "WRIT 2"
          p <- compiled (catalog 1 [(m1, counts 8)]) [(slot "s-2" GE [m1]) { slotMinCourses = Just 2 }]
                 (scenario 1 20) { scenSlotGrants = [grant] }
          map slotMinCourses (probSlots p) @?= [Just 1]
          assertBool "the grant is a recorded assumption" (fixture `elem` probAssumptions p)
          failsWith "a unit-less grant refused" (== SlotGrantMissingUnits (SlotId "s-2")) $
            compileProblem (catalog 1 [(m1, counts 8)]) [(slot "s-2" GE [m1]) { slotMinUnits = Just 10 }]
              (scenario 1 20) { scenSlotGrants = [grant] }
      , testCase "a support course is required alongside only while the placement is uncleared" $ do
          let key = ClearanceKey "M 1:placement"
              sup = course "SUP 1"
              facts = (catalog 1 [(m1, counts 8), (sup, counts 4)])
                { cfPrereqs = M.singleton m1 [RequiresClearance key "placement" Nothing]
                , cfCoreqs = M.singleton m1 [ConditionalSupport key (sup :| []) "support if unmet"] }
          p <- compiled facts [slot "m-1" Major [m1]] (scenario 1 20)
          M.lookup m1 (probCoreqs p) @?= Just [CqRequireSameTerm (sup :| [])]
          M.lookup m1 (probPrereqs p) @?= Nothing
          assertBool "the support course is plannable" (sup `S.member` probPlannable p)
          q <- compiled facts [slot "m-1" Major [m1]] (scenario 1 20) { scenClearedChecks = M.singleton key fixture }
          M.lookup m1 (probCoreqs q) @?= Nothing
      , testCase "an unverified bare corequisite: rejected by default, assumed only by choice" $ do
          let pair = course "M 1P"
              raw = "M 1P."
              facts = (catalog 1 [(m1, counts 8), (pair, counts 2)]) { cfCoreqs = M.singleton m1 [UnverifiedBareCoreq (pair :| []) raw] }
          p <- compiled facts [slot "m-1" Major [m1]] (scenario 1 20)
          assertBool "rejected: not plannable" (not (m1 `S.member` probPlannable p))
          q <- compiled facts [slot "m-1" Major [m1]] (scenario 1 20) { scenBareCoreqs = AssumeSameTerm }
          M.lookup m1 (probCoreqs q) @?= Just [CqRequireSameTerm (pair :| [])]
          assertBool "the assumption is recorded" (FromScenario "bare-coreq-same-term" raw `elem` probAssumptions q)
      , testCase "slack may not stand in for an elective that counts more than it loads" $
          failsWith "invalid elective reference" (\e -> case e of InvalidElectiveReference c _ -> c == el1; _ -> False) $
            compileProblem (catalog 2 [(m1, counts 8), (el1, units 6 [(degree, KnownApplicable 8 fixture)])]) [slot "m-1" Major [m1]]
              (scenario 2 20) { scenDegreeUnitFloor = Just (180, degree), scenElectives = RelaxedElectiveSlack (RefConcretePool (S.singleton el1) fixture) }
      ]
  , testGroup "compile, solve, validate"
      [ testCase "syn-03a" $ () <$ (syn03 True >>= (`optimum` (2, 28)))
      , testCase "syn-03b" $ () <$ (syn03 False >>= (`optimum` (3, 38)))
      , testCase "syn-05, unresolved TBA rejected: impossible" $ syn05 RejectUnresolvedMeetings >>= infeasible
      , testCase "syn-05, unresolved TBA admitted: a relaxed one-quarter bound" $ do
          p <- syn05 IgnoreUnresolvedMeetingsAsRelaxation
          _ <- optimum p (1, 30)
          probModelKind p @?= RelaxedModel RefExactSameScenario (RelaxedUnresolvedMeetings [term 1] :| [])
      , testCase "syn-06a: no electives, impossible" $ syn06 NoExtraElectives >>= infeasible
      , testCase "syn-06b: real electives" $ () <$ (syn06 pool >>= (`optimum` (1, 18)))
      , testCase "syn-06c: slack, a lower bound on 6b" $ do
          p <- syn06 slack
          _ <- optimum p (1, 16)
          case probModelKind p of
            RelaxedModel (RefWithElectiveUniverse _) _ -> pure ()
            other -> assertFailure ("expected a slack relaxation, got " ++ show other)
      ]
  , testGroup "relaxation check"
      [ testCase "6c relaxes 6b, and its optimum is no worse" $ do
          p6b <- syn06 pool
          p6c <- syn06 slack
          relaxes p6b p6c
          b <- optimum p6b (1, 18)
          c <- optimum p6c (1, 16)
          assertBool "6c <= 6b" ((solCompletionQuarter c, solAttemptedUnits c) <= (solCompletionQuarter b, solAttemptedUnits b))
      , testCase "admitting unresolved TBA relaxes rejecting it" $ do
          ref <- syn05 RejectUnresolvedMeetings
          rel <- syn05 IgnoreUnresolvedMeetingsAsRelaxation
          relaxes ref rel
      , testCase "removing a corequisite relaxes" $ do
          p <- syn06 pool
          let ref = p { probCoreqs = M.singleton m1 [CqPriorOrConcurrent (el1 :| [])] }
          relaxes ref p
      , testCase "rejected: a corequisite added to a retained course" $ do
          p <- syn06 pool
          doesNotRelax "an added corequisite" p p { probCoreqs = M.singleton m1 [CqRequireSameTerm (el2 :| [])] }
      , testCase "rejected: a held course's slot units changed" $ do
          let held = course "H 1"
              s = SlotId "s-u"
          p <- compiled (catalog 1 [(m1, units 8 [(ScopeSlot s, KnownApplicable 8 fixture)])])
                 [(slot "s-u" Major [m1, held]) { slotMinCourses = Nothing, slotMinUnits = Just 16 }]
                 (scenario 1 20) { scenHeldCourses = M.singleton held (HeldCourse (Just (units 8 [(ScopeSlot s, KnownApplicable 8 fixture)])) fixture) }
          doesNotRelax "changed held units" p p { probSlotUnits = M.insert (s, held) 10 (probSlotUnits p) }
      , testCase "rejected: a retained course's degree-floor units changed" $ do
          p <- syn06 pool
          doesNotRelax "changed floor units" p p { probDegreeFloorUnits = M.insert m1 10 (probDegreeFloorUnits p) }
      , testCase "rejected: dropping an elective that counts more than it loads" $ do
          p6b <- syn06 pool
          p6c <- syn06 slack
          doesNotRelax "an over-counting drop" p6b { probDegreeFloorUnits = M.insert el1 8 (probDegreeFloorUnits p6b) } p6c
      , testCase "rejected: dropping a course another depends on" $ do
          p6b <- syn06 pool
          p6c <- syn06 slack
          doesNotRelax "a dropped dependency" p6b { probCoreqs = M.singleton m1 [CqPriorOrConcurrent (el1 :| [])] } p6c
      , testCase "rejected: slack switched off" $ do
          p <- syn06 slack
          doesNotRelax "slack disabled" p p { probAllowSlack = False }
      , testCase "rejected: a tighter cap" $ do
          p <- syn06 pool
          doesNotRelax "a tighter cap" p p { probTermCaps = M.map (subtract 2) (probTermCaps p) }
      , testCase "rejected: a conflict added in reversed order" $ do
          p <- syn05 RejectUnresolvedMeetings
          let addEdge (SectionConstrained m cs) = SectionConstrained m (S.insert (Crn "Y2-1", Crn "X1") cs)
              addEdge mode = mode
          doesNotRelax "an added conflict" p p { probOfferings = M.adjust addEdge (term 1) (probOfferings p) }
      ]
  ]
