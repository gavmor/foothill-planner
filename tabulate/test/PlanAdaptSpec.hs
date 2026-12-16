{-# LANGUAGE OverloadedStrings #-}
-- | Plan.Adapt: the pure parsers on exact strings from data/schedule-*.json, section classification, grades and
-- assumptions, then structural invariants over two fictional student fixtures with the real schedules.
module PlanAdaptSpec (planAdaptTests, adaptFixture) where

import Data.Either (isLeft)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase, (@?=))

import Plan.Adapt
import Plan.Facts
import Plan.Scenario (GradePolicy (..))
import Programs (programsDir)
import Requirements (Assumption (..), Slot (..), loadAssumptions, loadSlots)
import qualified Schedule as Sch
import TestPaths (testData)
import qualified Transcript as Tr

planAdaptTests :: TestTree
planAdaptTests = testGroup "Plan.Adapt"
  [unitTests, prereqTests, coreqTests, exclusionTests, sectionTests, snapshotTests, slotTests, gradeTests, assumptionTests, fixtureTests]

-- Building blocks -------------------------------------------------------------------------------------

cid :: Text -> CourseId
cid = CourseId

alts :: [Text] -> NonEmpty CourseId
alts = NE.fromList . map cid

anyOf :: [Text] -> PrereqClause
anyOf = AnyCourseOf . alts

key :: Text -> Int -> ClearanceKey
key owner i = ClearanceKey (owner <> " prerequisite " <> T.pack (show i))

degree :: UnitScope
degree = ScopeDegreeFloor "AS Transfer Degree - FH"

cfg :: AdaptConfig
cfg = defaultAdaptConfig { acDegreeScope = Just degree }

offering :: String -> String -> String -> String -> String -> String -> [Sch.Section] -> Sch.Offering
offering i units transfer pre co adv secs = Sch.Offering
  { Sch.ofId = i, Sch.ofTitle = "", Sch.ofUnits = Sch.parseUnits units, Sch.ofUnitsRaw = units
  , Sch.ofTransferability = transfer, Sch.ofPrereq = pre, Sch.ofCoreq = co, Sch.ofAdvisory = adv, Sch.ofSections = secs }

simple :: String -> String -> Sch.Offering
simple i units = offering i units "Both" "" "" "" []

-- | name, crn, status, seats, modality, dates, meetings as (room, type, when).
section :: String -> String -> String -> String -> String -> String -> [(String, String, String)] -> Sch.Section
section name crn status seats modality dates ms =
  Sch.Section name crn status seats modality (Sch.parseDates dates) [Sch.parseMeetingInRoom r ty w | (r, ty, w) <- ms]

snapshot :: Text -> Season -> SnapshotUse -> [Sch.Offering] -> ScheduleInput
snapshot t s u = ScheduleInput (TermId t) s u ("data/schedule-" ++ T.unpack t ++ ".json")

adaptOne :: [Sch.Offering] -> (CatalogFacts, [AdaptDiagnostic])
adaptOne offs = adaptSchedules cfg [snapshot "2027W" Winter UseExact offs]

named :: Text -> [AdaptDiagnostic] -> [AdaptDiagnostic]
named n = filter ((== n) . diagnosticName)

-- Units -------------------------------------------------------------------------------------------------

unitTests :: TestTree
unitTests = testGroup "units"
  [ testCase "fixed half-units, including 0 units" $ do
      parseUnitsText "5 units" @?= Right (FixedHalfUnits 10)
      parseUnitsText "4.5 units" @?= Right (FixedHalfUnits 9)
      parseUnitsText "1 unit" @?= Right (FixedHalfUnits 2)
      parseUnitsText "0.5 units" @?= Right (FixedHalfUnits 1)
      parseUnitsText "0 units" @?= Right (FixedHalfUnits 0)
  , testCase "a range is variable" $ parseUnitsText "1-3 units" @?= Right (VariableHalfUnits 2 6)
  , testCase "empty and malformed text are errors, not 0" $
      mapM_ (\t -> assertBool (show t) (isLeft (parseUnitsText t))) ["", "TBA", "units", "4.25 units", "3-1 units", "five units"]
  , testCase "transferability" $ do
      map parseTransferability ["Both", "CSU", "None", "Pending", ""]
        @?= [TransferBoth, TransferCSU, TransferNone, TransferPending, TransferMissing]
      parseTransferability "UC only" @?= TransferOther "UC only"
  , testCase "0 units is a record of zero applicable units, with no diagnostic" $ do
      let (facts, ds) = adaptOne [simple "ALCB 407Y" "0 units"]
      case M.lookup (cid "ALCB 407Y") (cfUnits facts) of
        Just (CourseUnitRecord 0 0 TransferBoth scoped) | Just (KnownApplicable 0 _) <- M.lookup degree scoped -> pure ()
        other -> assertFailure ("unexpected record " ++ show other)
      ds @?= []
  , testCase "positive units are unknown applicability, whatever the transferability" $ do
      let (facts, _) = adaptOne [offering "PHOT 1" "4 units" "None" "" "" "" []]
      case M.lookup (cid "PHOT 1") (cfUnits facts) of
        Just r -> do
          curTransferability r @?= TransferNone
          case M.lookup degree (curScopedUnits r) of
            Just (UnknownApplicability _) -> pure ()
            other -> assertFailure ("applicability: " ++ show other)
        Nothing -> assertFailure "no unit record"
  , testCase "variable units give no record and a diagnostic" $ do
      let (facts, ds) = adaptOne [simple "MUS 99" "1-3 units"]
      M.member (cid "MUS 99") (cfUnits facts) @?= False
      map diagnosticName ds @?= ["VariableUnits"]
  , testCase "empty units give no record (never 0) and a diagnostic" $ do
      let (facts, ds) = adaptOne [simple "MUS 98" ""]
      M.member (cid "MUS 98") (cfUnits facts) @?= False
      map diagnosticName ds @?= ["UnparsedUnits"]
  ]

-- Prerequisites ---------------------------------------------------------------------------------------

clausesOf :: Text -> Text -> [PrereqClause]
clausesOf owner = fst . parsePrereqClauses (cid owner)

prereqTests :: TestTree
prereqTests = testGroup "prerequisites"
  [ testCase "semicolons split clauses (ENGR 35)" $
      parsePrereqClauses (cid "ENGR 35") "Prerequisites: MATH 1B or 1BH; PHYS 4A."
        @?= ([anyOf ["MATH 1B", "MATH 1BH"], anyOf ["PHYS 4A"]], [])
  , testCase "and inherits the subject (ART 45C)" $
      clausesOf "ART 45C" "Prerequisites: ART 45A and 45B." @?= [anyOf ["ART 45A"], anyOf ["ART 45B"]]
  , testCase "commas and and, with or equivalent adding nothing (DMS 51A)" $
      parsePrereqClauses (cid "DMS 51A") "Prerequisites: BIOL 40A, 40B and 40C or equivalent."
        @?= ([anyOf ["BIOL 40A"], anyOf ["BIOL 40B"], anyOf ["BIOL 40C"]], [])
  , testCase "an Oxford-comma and list" $
      clausesOf "CHLD 90" "Prerequisites: CHLD 1, 8, 56N, and 89."
        @?= map (anyOf . (: [])) ["CHLD 1", "CHLD 8", "CHLD 56N", "CHLD 89"]
  , testCase "a comma-and between or groups is two clauses (ART 445C)" $
      parsePrereqClauses (cid "ART 445C") "Prerequisites: ART 45A or 445A, and ART 45B or 445B."
        @?= ([anyOf ["ART 45A", "ART 445A"], anyOf ["ART 45B", "ART 445B"]], [])
  , testCase "or lists with commas" $ do
      clausesOf "BIOL 15" "One of the following: BIOL 1A, 10, 14, 41, or CHEM 1A."
        @?= [anyOf ["BIOL 1A", "BIOL 10", "BIOL 14", "BIOL 41", "CHEM 1A"]]
      clausesOf "CHEM 30B" "CHEM 25, 30A or equivalent." @?= [anyOf ["CHEM 25", "CHEM 30A"]]
      clausesOf "PSYC 40" "Prerequisites: One of the following: PSYC C1000, C1000H, SOC 1, 1H; Intermediate Algebra or equivalent."
        @?= [ anyOf ["PSYC C1000", "PSYC C1000H", "SOC 1", "SOC 1H"]
            , RequiresClearance (key "PSYC 40" 2) "Intermediate Algebra or equivalent" Nothing ]
  , testCase "C-ID descriptors are stripped, C-numbered codes kept (ENGL C1001)" $ do
      let (cls, ds) = parsePrereqClauses (cid "ENGL C1001")
            "College-level composition (ENGL C1000 / ENGL C1000H / ENGL C1000E / C-ID ENGL 100) or equivalent."
      cls @?= [anyOf ["ENGL C1000", "ENGL C1000H", "ENGL C1000E"]]
      ds @?= []
  , testCase "multi-word subjects (MATH 22)" $
      clausesOf "MATH 22" "Prerequisites: C S 1A or C S 2A or C S 3A or equivalent; MATH 47 or MATH 48C or equivalent."
        @?= [anyOf ["C S 1A", "C S 2A", "C S 3A"], anyOf ["MATH 47", "MATH 48C"]]
  , testCase "a placement hedge keeps its course alternative; algebra prose is a clearance (CHEM 1A)" $ do
      let (cls, ds) = parsePrereqClauses (cid "CHEM 1A")
            "Prerequisites: Satisfactory score on the chemistry placement test or CHEM 25; Intermediate Algebra or equivalent."
      cls @?= [ RequiresClearance (key "CHEM 1A" 1) "Satisfactory score on the chemistry placement test or CHEM 25" (Just (alts ["CHEM 25"]))
              , RequiresClearance (key "CHEM 1A" 2) "Intermediate Algebra or equivalent" Nothing ]
      ds @?= [PrereqWithoutCourses (cid "CHEM 1A") (key "CHEM 1A" 2) "Intermediate Algebra or equivalent"]
  , testCase "a prose alternative is a clearance" $ do
      clausesOf "R T 62B" "R T 62A or current certification in Radiologic Technology."
        @?= [RequiresClearance (key "R T 62B" 1) "R T 62A or current certification in Radiologic Technology" (Just (alts ["R T 62A"]))]
      clausesOf "MUS 48D" "MUS 48C or THTR 48C or instructor approval."
        @?= [RequiresClearance (key "MUS 48D" 1) "MUS 48C or THTR 48C or instructor approval" (Just (alts ["MUS 48C", "THTR 48C"]))]
  , testCase "mixed and/or without grouping is a complex clause, not a guess (ESLL 125)" $ do
      let txt = "Appropriate placement test score or completion of two Level 4 courses, credit and/or noncredit: ESLL 236 or NCEL 436 AND ESLL 237 or NCEL 437"
          (cls, ds) = parsePrereqClauses (cid "ESLL 125") (txt <> ".")
      cls @?= [RequiresClearance (key "ESLL 125" 1) txt Nothing]
      map diagnosticName ds @?= ["ComplexBooleanPrereq"]
  , testCase "a hedge or an and-list cannot keep alternatives" $ do
      let (cls, ds) = parsePrereqClauses (cid "ESLL 26")
            "Demonstrated proficiency in English by placement via multiple measures OR through an equivalent placement process OR completion of ESLL 125 & ESLL 249."
      [isClearanceWithout c | c <- cls] @?= [True]
      map diagnosticName ds @?= ["ComplexBooleanPrereq"]
  , testCase "prose and is not split; audition clauses are clearances" $ do
      let (cls, _) = parsePrereqClauses (cid "THTR 48B")
            "Prerequisites: MUS 47B or THTR 47B; requires a pre-arranged audition and instructor selection for assignment to participate/enroll; students must complete an audition and accept an assigned role for enrollment. Audition information is available on the department website or by contacting the assigned instructor."
      length cls @?= 3
      take 1 cls @?= [anyOf ["MUS 47B", "THTR 47B"]]
      assertBool "audition clauses need clearance" (all isClearanceWithout (drop 1 cls))
      clausesOf "X 1" "Reading and Writing; ENGL C1000." @?= [RequiresClearance (key "X 1" 1) "Reading and Writing" Nothing, anyOf ["ENGL C1000"]]
  , testCase "a no-course clause is a clearance and a diagnostic" $ do
      let (cls, ds) = parsePrereqClauses (cid "EMS 60A") "Current CPR card; current EMT license."
      length cls @?= 2
      assertBool "clearances" (all isClearanceWithout cls)
      map diagnosticName ds @?= ["PrereqWithoutCourses", "PrereqWithoutCourses"]
  , testCase "clearance keys are stable for the same text" $
      clausesOf "CHEM 1A" "Prerequisites: Satisfactory score on the chemistry placement test or CHEM 25; Intermediate Algebra or equivalent."
        @?= clausesOf "CHEM 1A" "Prerequisites: Satisfactory score on the chemistry placement test or CHEM 25; Intermediate Algebra or equivalent."
  ]
  where
    isClearanceWithout (RequiresClearance _ _ Nothing) = True
    isClearanceWithout _ = False

-- Corequisites ----------------------------------------------------------------------------------------

coreqTests :: TestTree
coreqTests = testGroup "corequisites"
  [ testCase "completion of or concurrent enrollment in (ANTH 1L)" $
      parseCoreqRules (cid "ANTH 1L") [] "Completion of or concurrent enrollment in ANTH 1 or 1H."
        @?= ([PriorOrConcurrent (alts ["ANTH 1", "ANTH 1H"])], [])
  , testCase "a grouped and inside prior-or-concurrent" $
      fst (parseCoreqRules (cid "PHYS 2AL") [] "Completion of or concurrent enrollment in MATH 1B or 1BH, and PHYS 2A.")
        @?= [PriorOrConcurrent (alts ["MATH 1B", "MATH 1BH"]), PriorOrConcurrent (alts ["PHYS 2A"])]
  , testCase "conditional support is keyed to the owner's clearance (MATH 40A)" $ do
      let pre = clausesOf "MATH 40A" "Intermediate Algebra or equivalent."
          txt = "For students who do not meet the prerequisite requirement, concurrent enrollment in MATH 240A or NCBS 440A is required."
      parseCoreqRules (cid "MATH 40A") pre txt
        @?= ([ConditionalSupport (key "MATH 40A" 1) (alts ["MATH 240A", "NCBS 440A"]) txt], [])
  , testCase "conditional support with no clearance to key gets its own key and a diagnostic" $ do
      let txt = "For students who do not meet the prerequisite requirement, concurrent enrollment in MATH 248A or NCBS 448A is required."
          (rules, ds) = parseCoreqRules (cid "MATH 48A") [] txt
      rules @?= [ConditionalSupport (ClearanceKey "MATH 48A conditional support") (alts ["MATH 248A", "NCBS 448A"]) txt]
      map diagnosticName ds @?= ["UnkeyedConditionalSupport"]
  , testCase "reciprocal bare codes stay unverified, one way each (MATH 1BH / 1BHP)" $ do
      let (a, da) = parseCoreqRules (cid "MATH 1BH") [] "MATH 1BHP."
          (b, db) = parseCoreqRules (cid "MATH 1BHP") [] "MATH 1BH."
      a @?= [UnverifiedBareCoreq (alts ["MATH 1BHP"]) "MATH 1BHP."]
      b @?= [UnverifiedBareCoreq (alts ["MATH 1BH"]) "MATH 1BH."]
      map diagnosticName (da ++ db) @?= ["BareCoreqUnverified", "BareCoreqUnverified"]
  , testCase "no text gives RequireSameTerm" $ do
      let samples =
            [ "BIOL 9.", "EMS 61B.", "MATH 2A.", "Completion of or concurrent enrollment in ENGR 37."
            , "Completion of or concurrent enrollment in ASTR 10A, 10B or 10BH."
            , "For students who do not meet the prerequisite requirement, concurrent enrollment in MATH 240A or NCBS 440A is required." ]
      assertEqual "same-term rules" [] [r | s <- samples, r@(RequireSameTerm _) <- fst (parseCoreqRules (cid "X 1") [] s)]
  , testCase "empty text, no rules" $ parseCoreqRules (cid "X 1") [] "" @?= ([], [])
  ]

-- Exclusions ------------------------------------------------------------------------------------------

exclusionTests :: TestTree
exclusionTests = testGroup "exclusions"
  [ testCase "targets inherit subjects (ENGL C1000)" $
      map fst (fst (parseCreditExclusions (cid "ENGL C1000")
        "Advisory: Demonstrated proficiency in English by placement via multiple measures OR through an equivalent placement process OR completion of ESLL 125 & ESLL 249; for students who do not meet the prerequisite requirement, concurrent enrollment in ESLL 201A or NCEN 401A is recommended, depending on placement by multiple measures; not open to students with credit in ENGL 1A, 1AH, 1T, or C1000H."))
        @?= map cid ["ENGL 1A", "ENGL 1AH", "ENGL 1T", "ENGL C1000H"]
  , testCase "directed advisory, never an enrollment bar (ECON C2002)" $ do
      let (facts, _) = adaptOne [offering "ECON C2002" "5 units" "Both" "" ""
            "Advisory: Demonstrated proficiency in English by placement via multiple measures OR through an equivalent placement process OR completion of ESLL 125 & ESLL 249; Intermediate Algebra or equivalent; not open to students with credit in ECON 1A." []]
      case cfExclusions facts of
        [CreditExclusion s t (UnverifiedAdvisory _) _] -> (s, t) @?= (cid "ECON C2002", cid "ECON 1A")
        other -> assertFailure ("exclusions: " ++ show other)
  ]

-- Sections --------------------------------------------------------------------------------------------

sectionFact :: AdaptConfig -> Sch.Section -> (SectionFact, [AdaptDiagnostic])
sectionFact c = adaptSection c (FromSource "test" "section") (cid "X 1")

sectionTests :: TestTree
sectionTests = testGroup "sections"
  [ testCase "online TBA under ONLINE in person exams is async, plus an unresolved exam (ACTG 1A)" $ do
      let (f, ds) = sectionFact cfg (section "ACTG-001A-03W" "30658" "Open" "23 of 40 seats open; 15 of 15 waitlist seats open"
                                      "ONLINE in person exams" "1/4/2027 - 2/12/2027" [("Online", "Lecture", "TBA TBA")])
          sch = secSchedule f
      ssVerifiedAsync sch @?= True
      map umType (ssUnresolved sch) @?= ["Exam"]
      secEligibility f @?= OpenSection
      ds @?= []
  , testCase "date range in yyyymmdd" $
      fmap (mbDates) (take 1 (ssTimedMeetings (secSchedule (fst (sectionFact cfg (section "R T -055B-01" "31339" "Open" "16 of 32 seats open; 0 of 0 waitlist seats open"
        "In-person" "1/4/2027 - 3/26/2027" [("SV222 Sunnyvale", "Lecture", "W 8:00 AM-10:50 AM")]))))))
        @?= [DateRange 20270104 20270326]
  , testCase "online TBA under Fully Online synchronous is unresolved (ETHN 1)" $ do
      let (f, _) = sectionFact cfg (section "ETHN-001.-9ZA" "33675" "Waitlist" "0 of 0 seats open; 0 of 0 waitlist seats open"
                                     "Fully Online synchronous" "1/4/2027 - 3/26/2027"
                                     [("Online", "Lecture", "T 4:30 PM-6:20 PM"), ("Online", "Lecture", "TBA TBA")])
          sch = secSchedule f
      ssVerifiedAsync sch @?= False
      length (ssTimedMeetings sch) @?= 1
      map umRawWhen (ssUnresolved sch) @?= ["TBA TBA"]
  , testCase "corroborated: hybrid in-person with an online TBA row (R T 51B)" $ do
      let (f, _) = sectionFact cfg (section "R T -051B-01Y" "31338" "Open" "16 of 32 seats open; 3 of 3 waitlist seats open"
                                     "IN-PERSON some wkly online" "1/4/2027 - 3/26/2027"
                                     [("SV101 Sunnyvale", "Lecture", "M 8:00 AM-10:50 AM"), ("Online", "Lecture", "TBA TBA")])
      (ssVerifiedAsync (secSchedule f), ssUnresolved (secSchedule f)) @?= (True, [])
  , testCase "online TBA under an empty modality is unresolved" $ do
      let (f, _) = sectionFact cfg (section "X-001.-01" "1" "Open" "5 of 30 seats open" "" "1/4/2027 - 3/26/2027" [("Online", "Lecture", "TBA TBA")])
      ssVerifiedAsync (secSchedule f) @?= False
      length (ssUnresolved (secSchedule f)) @?= 1
  , testCase "in-person TBA is unresolved (ATHL 4B)" $ do
      let (f, _) = sectionFact cfg (section "ATHL-004B-02" "30981" "Open" "23 of 40 seats open; 10 of 10 waitlist seats open"
                                     "In-person" "1/4/2027 - 3/26/2027" [("LWFLD", "Lab", "TBA TBA")])
      (ssVerifiedAsync (secSchedule f), map umRoom (ssUnresolved (secSchedule f))) @?= (False, ["LWFLD"])
  , testCase "empty meeting lists: verified only when fully asynchronous" $ do
      let async = fst (sectionFact cfg (section "X-01" "1" "Open" "5 of 30 seats open" "Fully Online asynchronous" "1/4/2027 - 3/26/2027" []))
          inPerson = fst (sectionFact cfg (section "X-02" "2" "Open" "5 of 30 seats open" "In-person" "1/4/2027 - 3/26/2027" []))
      (ssVerifiedAsync (secSchedule async), ssUnresolved (secSchedule async)) @?= (True, [])
      (ssVerifiedAsync (secSchedule inPerson), length (ssUnresolved (secSchedule inPerson))) @?= (False, 1)
  , testCase "dual enrollment by section name, even when Open (ECON-C2001-63D, KINS-016B-01D)" $ do
      let econ = section "ECON-C2001-63D" "33493" "Open" "1 of 27 seats open; 0 of 0 waitlist seats open" "In-person"
                   "1/4/2027 - 6/25/2027" [("MVHS", "Lecture", "TBA TBA")]
          kins = section "KINS-016B-01D" "33367" "Open" "31 of 35 seats open; 5 of 5 waitlist seats open" "In-person"
                   "1/5/2027 - 3/12/2027" [("SVCTE", "Lab", "TBA TBA"), ("SVCTE", "Lecture", "TBA TBA")]
      map (secEligibility . fst . sectionFact cfg) [econ, kins] @?= [DualEnrollmentHS, DualEnrollmentHS]
  , testCase "dual enrollment by a configured high-school room" $ do
      let sec = section "ECON-C2001-63" "33493" "Open" "1 of 27 seats open" "In-person" "1/4/2027 - 6/25/2027" [("MVHS", "Lecture", "TBA TBA")]
      secEligibility (fst (sectionFact cfg { acHighSchoolRooms = S.fromList ["MVHS"] } sec)) @?= DualEnrollmentHS
      secEligibility (fst (sectionFact cfg sec)) @?= OpenSection
  , testCase "0 of 0 seats is closed, not dual enrollment, with a diagnostic" $ do
      let (f, ds) = sectionFact cfg (section "ENGL-C1000-22A" "32506" "Waitlist" "0 of 0 seats open; 0 of 0 waitlist seats open"
                                      "In-person" "1/4/2027 - 3/26/2027" [("SM SJ", "Lecture", "MW 4:30 PM-6:45 PM")])
      secEligibility f @?= ClosedSection
      map diagnosticName ds @?= ["ZeroCapacitySection"]
  , testCase "unparsed dates are a diagnostic" $
      map diagnosticName (snd (sectionFact cfg (section "X-01" "1" "Open" "5 of 30 seats open" "In-person" "TBA" [("5613", "Lecture", "M 8:00 AM-9:00 AM")])))
        @?= ["UnparsedSectionDates"]
  ]

-- Snapshots -------------------------------------------------------------------------------------------

snapshotTests :: TestTree
snapshotTests = testGroup "snapshots"
  [ testCase "first snapshot wins; a disagreement is a conflict diagnostic" $ do
      let (facts, ds) = adaptSchedules cfg
            [ snapshot "2027W" Winter UseExact [offering "ENGR 35" "5 units" "Both" "Prerequisites: MATH 1B or 1BH; PHYS 4A." "" "" []]
            , snapshot "2027S" Spring UseExact [offering "ENGR 35" "4 units" "CSU" "Prerequisites: MATH 1B or 1BH; PHYS 4A." "" "" []] ]
      fmap curAttempted (M.lookup (cid "ENGR 35") (cfUnits facts)) @?= Just 10
      [(f, k, o) | SnapshotConflict _ f k o _ _ <- ds]
        @?= [(FieldUnits, TermId "2027W", TermId "2027S"), (FieldTransferability, TermId "2027W", TermId "2027S")]
  , testCase "a historical snapshot is a course set without dual-only courses or section noise" $ do
      let hs = section "ART -005A-50D" "21710" "" "" "" "9/22/2025 - 12/12/2025" [("TIDE", "Lab", "TBA TBA")]
          ok = section "ECON-001A-01" "20654" "" "" "" "9/22/2025 - 12/12/2025" [("3206", "Lecture", "TTh 1:00 PM-3:15 PM")]
          (facts, ds) = adaptSchedules cfg
            [snapshot "2025F" Fall UseHistorical [offering "ART 5A" "4 units" "Both" "" "" "" [hs], offering "ECON 1A" "0 units" "Both" "" "" "" [ok]]]
      cfOfferings facts @?= [HistoricalSnapshot (TermId "2025F") Fall (S.singleton (cid "ECON 1A"))
                               (FromSource "data/schedule-2025F.json" "historical snapshot: which courses ran, not a timetable")]
      ds @?= []
  ]

-- Slots -----------------------------------------------------------------------------------------------

slotTests :: TestTree
slotTests = testGroup "slots"
  [ testCase "groups, unit and multi-area suspicions" $ do
      let (slots, ds) = adaptSlots emptyAliases [SlotSource "programs/x.json"
            [ Slot "select-1" "Select 15 units from the following:" "major" 3 False ["ENGR 37", "C S 1A"] Nothing Nothing Nothing
            , Slot "select-2" "Complete one course from each area of List A:" "major" 2 False ["MDIA 2A", "MDIA 2B"] Nothing Nothing Nothing
            , Slot "5-lab" "Area 5: Science Laboratory" "ge" 1 False ["ANTH 1L", "CHEM 1A"] Nothing Nothing Nothing
            , Slot "1B" "Area 1B: Critical Thinking-English Composition" "writing" 1 False ["ENGL C1001"] Nothing Nothing Nothing
            , Slot "1B" "duplicate" "writing" 1 False ["PHIL 1"] Nothing Nothing Nothing ]]
      map slotGroup slots @?= [Major, Major, LabGE, GE]
      map slotMinUnits slots @?= replicate 4 Nothing
      map slotMinCourses slots @?= map Just [3, 2, 1, 1]
      assertBool "no excluded subjects" (all (S.null . slotExcludedSubjects) slots)
      map diagnosticName ds @?= ["SuspectedUnitSlotEncodedAsCount", "SuspectedFlattenedMultiAreaSlot", "DuplicateSlotId"]
  , testCase "unit-only and combined count-and-unit slots stay distinct" $ do
      let (slots, ds) = adaptSlots emptyAliases [SlotSource "programs/x.json"
            [ Slot "select-1" "Select 15 units from the following:" "major" 3 False ["ENGR 37", "C S 1A"] Nothing (Just 15) Nothing
            , Slot "select-2" "Complete four courses from List A:" "major" 4 False ["THTR 20B"] Nothing (Just 16) (Just 4)
            , Slot "select-3-area-1" "Complete one course from each area of List A: Area 1: Audio" "major" 1 False ["MDIA 81B"] Nothing Nothing Nothing ]]
      map slotMinUnits slots @?= [Just 30, Just 32, Nothing]
      map slotMinCourses slots @?= [Nothing, Just 4, Just 1]
      ds @?= []
  , testCase "a min_units that is not a whole number of half-units is a diagnostic; the slot keeps its count" $ do
      let (slots, ds) = adaptSlots emptyAliases [SlotSource "programs/x.json"
            [Slot "select-1" "Select 10 units from the following:" "major" 2 False ["ENGR 37"] Nothing (Just (41 / 4)) Nothing]]
      map slotMinUnits slots @?= [Nothing]
      map slotMinCourses slots @?= [Just 2]
      ds @?= [SlotUnitsNotHalfUnits (SlotId "select-1") (41 / 4) (FromSource "programs/x.json" "slot select-1")]
  , testCase "an unoffered slot code excluded by a C-numbered course is a suspected alias, not rewritten" $ do
      let econ = offering "ECON C2002" "5 units" "Both" "" "" "Advisory: Intermediate Algebra or equivalent; not open to students with credit in ECON 1A." []
          area4 = Slot "4" "Area 4: Social & Behavioral Sciences (2 disciplines)" "ge" 2 True ["ANTH 2A", "ECON 1A"] Nothing Nothing Nothing
          run offs = adaptAll cfg (AdaptInput [snapshot "2027W" Winter UseExact offs] [SlotSource "requirements.json" [area4]] [] [])
          withSec o = o { Sch.ofSections = [section "ECON-001A-01" "1" "Open" "5 of 30 seats open" "In-person" "1/4/2027 - 3/26/2027" []] }
          a = run [econ]
      named "SuspectedUnmappedAlias" (adDiagnostics a) @?= [SuspectedUnmappedAlias (SlotId "4") (cid "ECON 1A") (cid "ECON C2002")]
      map slotCodes (adSlots a) @?= [S.fromList [cid "ANTH 2A", cid "ECON 1A"]]
      named "SuspectedUnmappedAlias" (adDiagnostics (run [econ, withSec (simple "ECON 1A" "5 units")])) @?= []
  , testCase "an explicit alias rewrites with provenance" $ do
      let tbl = aliasTable [("ECON 1A", cid "ECON C2002", "renumbered")]
          (slots, ds) = adaptSlots tbl [SlotSource "requirements.json" [Slot "4" "Area 4" "ge" 1 False ["ECON 1A"] Nothing Nothing Nothing]]
      map slotCodes slots @?= [S.singleton (cid "ECON C2002")]
      map diagnosticName ds @?= ["AliasApplied"]
  ]

-- Grades and transcripts ------------------------------------------------------------------------------

gradeTests :: TestTree
gradeTests = testGroup "grades and transcripts"
  [ testCase "grade classes" $ do
      map classifyGrade ["A+", "C-", "P", "CR", "IP", "D-", "F", "NP", "W", "EW", "FW", "I", "Z"]
        @?= [ GradePassingLetter "A+", GradePassingLetter "C-", GradePassCredit "P", GradePassCredit "CR", GradeInProgress
            , GradeDLike "D-", GradeNonPassing "F", GradeNonPassing "NP", GradeNonPassing "W", GradeNonPassing "EW"
            , GradeNonPassing "FW", GradeNonPassing "I", GradeUnrecognized "Z" ]
  , testCase "half-unit conversion" $ do
      map rationalHalfUnits [4, 9 / 2, 0] @?= map Just [8, 9, 0]
      map rationalHalfUnits [17 / 4, 10 / 3, -1] @?= [Nothing, Nothing, Nothing]
  , testCase "rows are not filtered by grade; odd units are a diagnostic" $ do
      let tr = Tr.Transcript "Foothill" [Tr.Term "Fall 2025"
                 [ Tr.Course "MDIA" "52" "SCREENWRITING FOR NARRATIVE MEDIA" "P" 4 4 Nothing
                 , Tr.Course "MATH" "1A" "CALCULUS" "IP" (10 / 3) 0 Nothing
                 , Tr.Course "ENGL" "C1000" "COMPOSITION" "B" 5 5 Nothing ] Nothing] Nothing
          (rows, ds) = adaptTranscripts cfg M.empty [TranscriptInput "foothill.pesc.xml" tr]
      map rowCourse rows @?= map cid ["MDIA 52", "MATH 1A", "ENGL C1000"]
      map rowGrade rows @?= [GradePassCredit "P", GradeInProgress, GradePassingLetter "B"]
      fmap curEarned (rowUnits (head rows)) @?= Just 8
      rowUnits (rows !! 1) @?= Nothing
      map diagnosticName ds @?= ["UnitsNotHalfUnits"]
      M.keys (heldFromTranscript (GradePolicy False False False) rows) @?= [cid "ENGL C1000"]
      M.keys (heldFromTranscript (GradePolicy True True False) rows) @?= map cid ["ENGL C1000", "MATH 1A", "MDIA 52"]
  ]

-- Assumptions -----------------------------------------------------------------------------------------

assumptionTests :: TestTree
assumptionTests = testCase "assumptions become held equivalents and slot grants (priya-raman-inprogress)" $ do
  let path = "test/fixtures/students/priya-raman-inprogress/ucsc-assumptions.toml"
  as <- loadAssumptions path
  let (AdaptedAssumptions held grants, ds) = adaptAssumptions emptyAliases [AssumptionSource path as]
  M.keys held @?= map cid ["ENGL C1001", "MATH 1A", "PHIL 4"]
  assertBool "no units, scenario provenance"
    (and [isNothing' (hcUnits h) && isScenario (hcProvenance h) | h <- M.elems held])
  [(s, n, by) | SlotGrant s n Nothing _ by <- grants] @?= [(SlotId "1B", 1, "WRIT 2"), (SlotId "3-hum", 1, "PHIL 9")]
  assertBool "grant provenance" (all (isScenario . sgProvenance) grants)
  assertEqual "every equivalent came from the file" (length (concatMap asEquivalent as)) (M.size held)
  ds @?= []
  where
    isNothing' = maybe True (const False)
    isScenario (FromScenario _ _) = True
    isScenario _ = False

-- Fixtures --------------------------------------------------------------------------------------------

highSchoolRooms :: S.Set Text
highSchoolRooms = S.fromList
  ["MVHS", "SVCTE", "PAHS", "WSHS", "EPAA", "ESPREP", "SEQUOIA", "FREEACAD", "LAHS", "GHS", "FMHS", "HHS"]

fixtureConfig :: AdaptConfig
fixtureConfig = cfg { acHighSchoolRooms = highSchoolRooms }

-- | The adapter over a fictional student, the real schedule snapshots (two exact, one historical) and the
-- programme the fixture declares. Also returns the inputs it read.
adaptFixture :: String -> String -> IO (Adapted, [ScheduleInput], Tr.Transcript)
adaptFixture name slug = do
  let dir = "test/fixtures/students/" ++ name
      reqPath = dir ++ "/requirements.json"
      progPath = programsDir testData ++ "/" ++ slug ++ ".json"
      xmlPath = dir ++ "/foothill.pesc.xml"
      assPath = dir ++ "/ucsc-assumptions.toml"
  scheds <- mapM (\(t, s, u) -> let p = testData ++ "/schedule-" ++ T.unpack t ++ ".json" in ScheduleInput (TermId t) s u p <$> Sch.loadSchedule p)
    [("2027W", Winter, UseExact), ("2027S", Spring, UseExact), ("2025F", Fall, UseHistorical)]
  ge <- filter ((/= "major") . slGroup) <$> loadSlots reqPath
  prog <- loadSlots progPath
  tr <- readFile xmlPath >>= either fail pure . Tr.parseTranscript
  ass <- loadAssumptions assPath
  let input = AdaptInput scheds [SlotSource reqPath ge, SlotSource progPath prog] [TranscriptInput xmlPath tr] [AssumptionSource assPath ass]
  pure (adaptAll fixtureConfig input, scheds, tr)

fixtureTests :: TestTree
fixtureTests = testGroup "fixtures"
  [ testCase "sam-ortega-stem" (invariants "sam-ortega-stem" "engineering" [])
  , testCase "terrence-ngo-nearly-done" (invariants "terrence-ngo-nearly-done" "film-television-electronic-media-ast" [cid "MDIA 52"])
  ]

-- | Structural invariants only; diagnostic counts are observations, not expectations.
invariants :: String -> String -> [CourseId] -> Assertion
invariants name slug unscheduled = do
  (a, scheds, tr) <- adaptFixture name slug
  assertBool "diagnostics evaluate" (length (show (adDiagnostics a)) >= 0)
  let catalog = adCatalog a
      rows = adTranscript a
      transcriptCodes = [cid (T.pack (Tr.cSubject c ++ " " ++ Tr.cNumber c)) | c <- Tr.allCourses tr]
  map rowCourse rows @?= transcriptCodes
  -- held courses no schedule lists are still rows, and still held
  let offered = S.unions [ case o of
                             ExactTermSchedule _ secs _ -> M.keysSet secs
                             HistoricalSnapshot _ _ cs _ -> cs
                         | o <- cfOfferings catalog ]
      held = heldFromTranscript (GradePolicy False False False) rows
  mapM_ (\c -> do
          assertBool (show c ++ " is in no snapshot (fixture premise)") (not (c `S.member` offered))
          assertBool (show c ++ " is held") (c `M.member` held)) unscheduled
  -- dual enrollment is never an open section
  let facts = M.fromList [ ((t, secCrn f), f) | ExactTermSchedule t secs _ <- cfOfferings catalog, f <- concat (M.elems secs) ]
      dual = [ (siTerm i, Crn (T.pack (Sch.secCrn s)))
             | i <- scheds, siUse i == UseExact, o <- siOfferings i, s <- Sch.ofSections o
             , isDualEnrollmentSection highSchoolRooms s ]
  assertBool "some dual-enrollment sections in the real schedules" (not (null dual))
  mapM_ (\k -> fmap secEligibility (M.lookup k facts) @?= Just DualEnrollmentHS) dual
  assertEqual "dual-enrollment sections mapped to OpenSection" [] [k | k <- dual, fmap secEligibility (M.lookup k facts) == Just OpenSection]
  let zeroCap = [ (siTerm i, Crn (T.pack (Sch.secCrn s)))
                | i <- scheds, siUse i == UseExact, o <- siOfferings i, s <- Sch.ofSections o
                , "0 of 0 seats" `T.isPrefixOf` T.pack (Sch.secSeats s), not (isDualEnrollmentSection highSchoolRooms s) ]
  assertBool "some zero-capacity non-DE sections in the real schedules" (not (null zeroCap))
  mapM_ (\k -> fmap secEligibility (M.lookup k facts) @?= Just ClosedSection) zeroCap
  -- every section's course has units or says why not
  let unitDiag = S.fromList ([c | UnparsedUnits c _ _ <- adDiagnostics a] ++ [c | VariableUnits c _ _ _ <- adDiagnostics a])
      missing = [ secCourse f | f <- M.elems facts
                , not (secCourse f `M.member` cfUnits catalog), not (secCourse f `S.member` unitDiag) ]
  missing @?= []
  assertBool "slots adapted" (not (null (adSlots a)))
