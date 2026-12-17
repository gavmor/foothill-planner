{-# LANGUAGE OverloadedStrings #-}
module OptionsSpec (optionsTests) where

import Data.Aeson (Value (..))
import Data.Aeson.Key (Key)
import qualified Data.Aeson.KeyMap as KM
import Data.Foldable (toList)
import Data.List (isInfixOf)
import Data.Maybe (fromMaybe)
import qualified Data.Set as S
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)

import Commitment
import Options
import Prereq
import Requirements
import Schedule

full :: String
full = "1/4/2027 - 3/26/2027"

inPerson, online :: String
inPerson = "In-person"
online = "Fully Online asynchronous"

-- | An open in-person section with seats to spare.
at :: String -> String -> String -> Section
at crn name when = Section name crn "Open" "3 of 40 seats open; 10 of 10 waitlist seats open" inPerson (parseDates full) [parseMeeting "Lecture" when]

offering :: String -> Rational -> String -> [Section] -> Offering
offering i u pre ss = Offering i (i ++ " TITLE") u "" "" pre "" "" ss

slot :: String -> [String] -> Slot
slot i cs = Slot i ("the " ++ i ++ " requirement") "major" 1 False cs Nothing Nothing Nothing

source :: String
source = "live, fetched 2026-12-17 00:12 UTC"

-- | One term. The student is registered in CHEM 1A (MW at nine) and waitlisted for HIST 4A (TTh at nine).
term :: [Offering]
term =
  [ offering "CHEM 1A" 5 "" [at "100" "CHEM-001A-01" "MW 9:00 AM-10:15 AM"]
  , offering "HIST 4A" 4 "" [at "200" "HIST-004A-01" "TTh 9:00 AM-10:15 AM"]
  , offering "MATH 1B" 5 "MATH 1A."
      [ (at "303" "MATH-001B-03" "TTh 11:00 AM-12:15 PM") { secStatus = "Waitlist", secSeats = "0 of 40 seats open; 7 of 10 waitlist seats open" }
      , at "302" "MATH-001B-02" "F 9:00 AM-12:00 PM"
      , at "301" "MATH-001B-01" "MW 9:30 AM-10:45 AM"
      , (at "304" "MATH-001B-04" "F 1:00 PM-4:00 PM") { secStatus = "Closed", secSeats = "0 of 40 seats open; 0 of 10 waitlist seats open" }
      , at "305" "MATH-001B-05" "TTh 2:00 PM-3:30 PM"
      , at "306" "MATH-001B-63D" "F 9:00 AM-12:00 PM"
      , (at "307" "MATH-001B-07" "F 9:00 AM-12:00 PM") { secMeetings = [parseMeetingInRoom "MVHS" "Lecture" "F 9:00 AM-12:00 PM"] }
      , at "300" "MATH-001B-00" "F 2:00 PM-5:00 PM"
      ]
  , offering "MATH 1BH" 5 "MATH 1A."
      [ at "311" "MATH-001BH-01" "TBA TBA"
      , (at "312" "MATH-001BH-02W" "TBA TBA") { secModality = online }
      ]
  , offering "ENGR 11" 4 "MATH 1B." [at "400" "ENGR-011.-01" "F 9:00 AM-12:00 PM"]
  , offering "PHYS 4A" 5 ""
      [ (at "501" "PHYS-004A-01" "MW 1:00 PM-3:00 PM") { secStatus = "Closed", secSeats = "0 of 30 seats open; 0 of 10 waitlist seats open" }
      , (at "502" "PHYS-004A-02" "MW 3:00 PM-5:00 PM") { secStatus = "Waitlist", secSeats = "0 of 30 seats open; 4 of 10 waitlist seats open" }
      ]
  , (offering "ENGL 1B" 3 "ENGL 1A or placement by multiple measures." [at "600" "ENGL-001B-01" "F 9:00 AM-12:00 PM"]) { ofCoreq = "ENGL 1BL." }
  , offering "LIBR 1" 0 "" [at "700" "LIBR-001.-01" "F 9:00 AM-12:00 PM"]
  ]

slots :: [Slot]
slots =
  [ slot "calc" ["MATH 1B", "MATH 1BH", "LIBR 1", "MATH 1C"]
  , slot "engr" ["ENGR 11"]
  , slot "phys" ["PHYS 4A"]
  , slot "writing" ["ENGL 1B"]
  , slot "quant" ["MATH 1B"]
  , slot "chem" ["CHEM 1A"]
  ]

query :: OptionsQuery
query = OptionsQuery
  { oqSlots = slots
  , oqPrefs = Prefs 13 [("major", 6), ("ge", 2)] 0.01 0.01 [] True True
  , oqHeld = S.fromList ["MATH 1A"]
  , oqOfferings = term
  , oqChosen = either (error . show) id (resolveCommitments term [Commitment "100" Registered, Commitment "200" Waitlisted])
  , oqAvoid = either error pure (parseTimeWindow "TTh 13:30-15:45")
  , oqOnly = Nothing
  , oqWaitlist = False
  , oqUnitCap = Nothing
  , oqHighSchoolRooms = S.fromList ["MVHS"]
  , oqReading = "the reading: " ++ source
  , oqSeatSource = source
  }

slotOf :: String -> OptionsResult -> IO SlotOptions
slotOf i r = case [s | s <- orSlots r, soId s == i] of
  [s] -> pure s
  ss -> assertFailure ("slot " ++ i ++ ": found " ++ show (length ss))

courseOf :: String -> String -> OptionsResult -> IO CourseOptions
courseOf i c r = do
  s <- slotOf i r
  case [co | co <- soCourses s, coId co == c] of
    [co] -> pure co
    cs -> assertFailure ("course " ++ c ++ " under " ++ i ++ ": found " ++ show (length cs))

optionCrns :: CourseOptions -> [String]
optionCrns = map (secCrn . opSection) . coOptions

reasonsOf :: String -> CourseOptions -> [Reason]
reasonsOf crn co = concat [exReasons e | e <- coExcluded co, secCrn (exSection e) == crn]

timeOf :: String -> CourseOptions -> [TimeCheck]
timeOf crn co = [opTime op | op <- coOptions co, secCrn (opSection op) == crn]

registered100, waitlisted200 :: Chosen
registered100 = Chosen "CHEM 1A" "100" Registered
waitlisted200 = Chosen "HIST 4A" "200" Waitlisted

field :: Key -> Value -> Value
field k (Object o) = fromMaybe Null (KM.lookup k o)
field _ _ = Null

items :: Value -> [Value]
items (Array a) = toList a
items _ = []

has :: String -> String -> Assertion
has needle text = assertBool ("expected to read: " ++ needle ++ "\n" ++ text) (needle `isInfixOf` text)

optionsTests :: TestTree
optionsTests = testGroup "Options"
  [ testGroup "time windows"
      [ testCase "the 24-hour and the AM/PM form read as the same window" $ do
          assertEqual "24h" (Right (TimeWindow [Tue, Thu] 810 945)) (parseTimeWindow "TTh 13:30-15:45")
          assertEqual "12h" (parseTimeWindow "TTh 13:30-15:45") (parseTimeWindow "TTh 1:30 PM-3:45 PM")
          assertEqual "noon and midnight" (Right (TimeWindow [Mon] 15 750)) (parseTimeWindow "M 12:15 am-12:30 pm")
          assertEqual "label" (Right "MWF 08:00-09:05") (windowLabel <$> parseTimeWindow " MWF 8:00 AM - 9:05 AM ")
      , testCase "a window that does not read exactly is refused, not guessed" $ do
          let refused s = case parseTimeWindow s of
                Left e -> has s e
                Right w -> assertFailure (s ++ " read as " ++ show w)
          mapM_ refused
            [ "", "13:30-15:45", "Sun 13:30-15:45", "TTh", "TTh 1:30-3:45 PM", "TTh 15:45-13:30", "TTh 13:30"
            , "TTh 25:00-26:00", "TTh 13:30 PM-15:45 PM", "TTh 1:30PM-3:45PM", "TBA 13:30-15:45" ]
      ]
  , testGroup "sections of a slot"
      [ testCase "a section that overlaps a chosen one is excluded, naming its CRN" $ do
          r <- pure (findOptions query)
          co <- courseOf "calc" "MATH 1B" r
          assertEqual "reason" [TimeClash (AgainstSection registered100)] (reasonsOf "301" co)
          has "time clash with CRN 100 (CHEM 1A, registered)" (renderOptions r)
      , testCase "a waitlisted section keeps its time busy too" $ do
          let q = query { oqOfferings = term ++ [offering "MATH 1C" 5 "" [at "800" "MATH-001C-01" "TTh 9:30 AM-10:45 AM"]] }
          co <- courseOf "calc" "MATH 1C" (findOptions q)
          assertEqual "reason" [TimeClash (AgainstSection waitlisted200)] (reasonsOf "800" co)
      , testCase "a section inside an avoided window given in 24-hour form is excluded, naming the window" $ do
          let r = findOptions query
          co <- courseOf "calc" "MATH 1B" r
          assertEqual "reason" [TimeClash (AgainstWindow (TimeWindow [Tue, Thu] 810 945))] (reasonsOf "305" co)
          has "time clash with the avoided window TTh 13:30-15:45" (renderOptions r)
          assertEqual "an option without the window" ["300", "302", "305"]
            . optionCrns =<< courseOf "calc" "MATH 1B" (findOptions query { oqAvoid = [] })
      , testCase "closed and waitlist-only sections are excluded with their seat and waitlist figures" $ do
          let r = findOptions query
          co <- courseOf "calc" "MATH 1B" r
          assertEqual "closed" [Closed] (reasonsOf "304" co)
          assertEqual "waitlist only" [WaitlistOnly] (reasonsOf "303" co)
          assertEqual "options" ["300", "302"] (optionCrns co)
          has ("closed: 0 of 40 seats open; 0 of 10 waitlist seats open [" ++ source ++ "]") (renderOptions r)
          has ("full, waitlist only, and waitlist sections were not asked for: 0 of 40 seats open; 7 of 10 waitlist seats open [" ++ source ++ "]") (renderOptions r)
      , testCase "a waitlist section is an option when waitlists are asked for, after the open ones" $ do
          co <- courseOf "calc" "MATH 1B" (findOptions query { oqWaitlist = True })
          assertEqual "open by CRN, then waitlist" ["300", "302", "303"] (optionCrns co)
          assertEqual "closed stays out" [Closed] (reasonsOf "304" co)
      , testCase "a section with no capacity is not an option whatever its status" $ do
          let ghost = (at "900" "MATH-001C-01" "F 9:00 AM-12:00 PM") { secStatus = "Waitlist", secSeats = "0 of 0 seats open; 0 of 0 waitlist seats open" }
              blank = (at "901" "MATH-001C-02" "F 9:00 AM-12:00 PM") { secStatus = "" }
          co <- courseOf "calc" "MATH 1C" (findOptions query { oqWaitlist = True, oqOfferings = term ++ [offering "MATH 1C" 5 "" [ghost, blank]] })
          assertEqual "no capacity" [NoCapacity] (reasonsOf "900" co)
          assertEqual "no status" [StatusUnknown] (reasonsOf "901" co)
      , testCase "an unmet prerequisite excludes the course's sections and names the missing course" $ do
          let r = findOptions query
          co <- courseOf "engr" "ENGR 11" r
          assertEqual "status" (PrUnmet ["MATH 1B"]) (coPrereq co)
          assertEqual "reason" [PrereqNotMet ["MATH 1B"]] (reasonsOf "400" co)
          assertEqual "no option" [] (optionCrns co)
          assertEqual "text" "prerequisite not met: ENGR 11 requires MATH 1B" (reasonText source "ENGR 11" (at "400" "" "TBA TBA") (PrereqNotMet ["MATH 1B"]))
          has "            prerequisite not met: ENGR 11 requires MATH 1B" (renderOptions r)
      , testCase "a prerequisite only a person can decide keeps the section and is flagged" $ do
          let r = findOptions query
          co <- courseOf "writing" "ENGL 1B" r
          assertEqual "option" ["600"] (optionCrns co)
          assertEqual "note" "CHECK - ENGL 1A or placement by multiple measures." (prereqNote co)
          has "      prerequisite: CHECK - ENGL 1A or placement by multiple measures." (renderOptions r)
          has "      corequisite: ENGL 1BL." (renderOptions r)
      , testCase "prerequisite notes: none listed, and met with the catalog's text" $ do
          let r = findOptions query { oqWaitlist = True }
          assertEqual "none" "none listed" . prereqNote =<< courseOf "phys" "PHYS 4A" r
          assertEqual "met" "met (MATH 1A.)" . prereqNote =<< courseOf "calc" "MATH 1B" r
      , testCase "an in-person section whose time is TBA is an option that could not be checked, naming against what" $ do
          let r = findOptions query
          co <- courseOf "calc" "MATH 1BH" r
          assertEqual "time" [NotChecked [AgainstSection registered100, AgainstSection waitlisted200, AgainstWindow (TimeWindow [Tue, Thu] 810 945)]] (timeOf "311" co)
          has "time: could NOT be checked against CRN 100 (CHEM 1A, registered), CRN 200 (HIST 4A, waitlisted), the avoided window TTh 13:30-15:45: its meeting time is not published (TBA)" (renderOptions r)
      , testCase "a TBA time is not called clear when nothing is chosen yet" $ do
          co <- courseOf "calc" "MATH 1BH" (findOptions query { oqChosen = [], oqAvoid = [] })
          assertEqual "time" [NotChecked []] (timeOf "311" co)
      , testCase "a timed section against a chosen section whose time is TBA could not be checked either" $ do
          let tba = [offering "ART 1" 4 "" [at "950" "ART-001.-01" "TBA TBA"]]
              q = query { oqChosen = either (error . show) id (resolveCommitments tba [Commitment "950" Registered]), oqAvoid = [] }
              r = findOptions q
          co <- courseOf "calc" "MATH 1B" r
          assertEqual "time" [NotChecked [AgainstSection (Chosen "ART 1" "950" Registered)]] (timeOf "302" co)
          has "time: could NOT be checked against CRN 950 (ART 1, registered), whose meeting time is not published (TBA)" (renderOptions r)
      , testCase "a fully online asynchronous section cannot clash; a timed one is checked clear" $ do
          let r = findOptions query
          honors <- courseOf "calc" "MATH 1BH" r
          assertEqual "asynchronous" [CannotClash] (timeOf "312" honors)
          has "time: no meeting time: Fully Online asynchronous, so it cannot clash with anything" (renderOptions r)
          co <- courseOf "calc" "MATH 1B" r
          assertEqual "timed" [CheckedClear] (timeOf "302" co)
      , testCase "high-school dual-enrollment sections are left out and counted, by name and by room" $ do
          let r = findOptions query
          s <- slotOf "calc" r
          assertEqual "left out" 2 (soDualEnrollment s)
          assertEqual "neither an option nor excluded" []
            [ crn | co <- soCourses s, crn <- optionCrns co ++ map (secCrn . exSection) (coExcluded co), crn `elem` ["306", "307"] ]
          has "   2 high-school dual-enrollment sections left out" (renderOptions r)
          assertBool "not printed" (not ("MATH-001B-63D" `isInfixOf` renderOptions r))
          only <- slotOf "calc" (findOptions query { oqOfferings = [offering "MATH 1C" 5 "" [at "306" "MATH-001C-63D" "F 9:00 AM-12:00 PM"]] })
          assertEqual "a course with nothing else is not listed" (0, 1) (length (soCourses only), soDualEnrollment only)
      , testCase "a slot where nothing fits says so and lists its full sections with their waitlist figures" $ do
          let r = findOptions query
          s <- slotOf "phys" r
          assertEqual "options" [] (concatMap optionCrns (soCourses s))
          assertEqual "full sections" [("PHYS 4A", "501"), ("PHYS 4A", "502")] [(c, secCrn sec) | (c, sec) <- fullSections s]
          has "   NO OPTION this term: no section that fills this slot can be added" (renderOptions r)
          has ("      PHYS 4A  CRN 502  Waitlist  0 of 30 seats open; 4 of 10 waitlist seats open [" ++ source ++ "]") (renderOptions r)
          let v = head [x | x <- items (field "slots" (optionsValue r)), field "id" x == String "phys"]
          assertEqual "no_option" (Bool True) (field "no_option" v)
          assertEqual "waitlist figures" [Number 0, Number 4] (map (field "waitlist_open" . field "seats") (items (field "full_sections" v)))
      , testCase "two sections of one course sit under that course, beside a second course" $ do
          let r = findOptions query
          s <- slotOf "calc" r
          assertEqual "courses, by id, with their options by CRN" [("MATH 1B", ["300", "302"]), ("MATH 1BH", ["311", "312"])]
            [(coId co, optionCrns co) | co <- soCourses s]
          has "-- calc  the calc requirement (needs 1; 2 courses, 4 sections could be added)" (renderOptions r)
          has "   MATH 1B  MATH 1B TITLE  [5u]  2 sections could be added" (renderOptions r)
      , testCase "a course without units, or not in the slot, is no candidate; one with no section this term is not listed" $ do
          s <- slotOf "calc" (findOptions query)
          assertEqual "courses" ["MATH 1B", "MATH 1BH"] (map coId (soCourses s))
      , testCase "a course that fills several asked slots says so" $ do
          let r = findOptions query
          assertEqual "under calc" ["quant"] . coAlsoFills =<< courseOf "calc" "MATH 1B" r
          assertEqual "under quant" ["calc"] . coAlsoFills =<< courseOf "quant" "MATH 1B" r
          assertEqual "one slot only" [] . coAlsoFills =<< courseOf "calc" "MATH 1BH" r
          has "      also fills: quant" (renderOptions r)
          assertEqual "not an asked slot" [] . coAlsoFills =<< courseOf "calc" "MATH 1B" (findOptions query { oqOnly = Just ["calc"] })
      , testCase "a section of a course already chosen is excluded as chosen, not offered again" $ do
          let r = findOptions query
          co <- courseOf "chem" "CHEM 1A" r
          assertEqual "reason" [AlreadyChosen registered100] (reasonsOf "100" co)
          has "already chosen: this section is registered" (renderOptions r)
      , testCase "slots come in the order given; only the asked ones are answered, and an unknown id is reported" $ do
          assertEqual "all" ["calc", "engr", "phys", "writing", "quant", "chem"] (map soId (orSlots (findOptions query)))
          let r = findOptions query { oqOnly = Just ["writing", "nope", "calc"] }
          assertEqual "asked" ["calc", "writing"] (map soId (orSlots r))
          assertEqual "unknown" ["nope"] (orUnknownSlots r)
          has "! not an unmet requirement slot, so not answered: nope" (renderOptions r)
      ]
  , testGroup "seats and units"
      [ testCase "the seat source stands beside every seat count and once at the top" $ do
          let text = renderOptions (findOptions query)
          has ("schedule data: the reading: " ++ source) text
          has ("In-person | Open (3 of 40 seats open; 10 of 10 waitlist seats open [" ++ source ++ "])") text
          assertBool "no seat count without it" (all (source `isInfixOf`) [l | l <- lines text, "waitlist seats open" `isInfixOf` l])
      , testCase "seat figures are read as numbers, a negative count included" $ do
          assertEqual "plain" (Just (SeatFigures 3 40 10 10)) (seatFigures "3 of 40 seats open; 10 of 10 waitlist seats open")
          assertEqual "over-enrolled" (Just (SeatFigures (-1) 40 0 10)) (seatFigures "-1 of 40 seats open; 0 of 10 waitlist seats open")
          assertEqual "not figures" Nothing (seatFigures "Love Your Learning at Foothill College.")
      , testCase "units chosen: registered only, and what they become if the waitlisted seat opens" $ do
          let r = findOptions query
          assertEqual "registered" 5 (orRegisteredUnits r)
          assertEqual "with the waitlist" 9 (orUnitsIfWaitlistOpens r)
          has "chosen so far: 5 units registered; 9 if the waitlisted seats open" (renderOptions r)
      , testCase "an option that takes the registered units over the cap is listed and flagged" $ do
          let r = findOptions query { oqUnitCap = Just 9 }
          over <- courseOf "calc" "MATH 1B" r
          under <- courseOf "writing" "ENGL 1B" r
          assertEqual "5 + 5 > 9" (True, ["300", "302"]) (coOverCap over, optionCrns over)
          assertEqual "5 + 3 <= 9" False (coOverCap under)
          assertEqual "nothing to add, nothing to flag" False . coOverCap =<< courseOf "phys" "PHYS 4A" r
          has "      ! OVER THE CAP: adding it makes 10 units registered, cap 9" (renderOptions r)
          assertEqual "no cap, no flag" False . coOverCap =<< courseOf "calc" "MATH 1B" (findOptions query)
      ]
  , testGroup "structured value"
      [ testCase "slots hold courses, courses hold sections; reasons carry a code and words" $ do
          let v = optionsValue (findOptions query { oqUnitCap = Just 9 })
              calc = head (items (field "slots" v))
              math = head (items (field "courses" calc))
              byCrn crn key = [x | x <- items (field key math), field "crn" x == String crn]
          assertEqual "source" (String "live, fetched 2026-12-17 00:12 UTC") (field "seat_source" v)
          assertEqual "units" (Number 5, Number 9, Number 9)
            (field "registered" (field "units" v), field "if_waitlisted_seats_open" (field "units" v), field "cap" (field "units" v))
          assertEqual "slot" (String "calc") (field "id" calc)
          assertEqual "counts" (Number 2, Number 4, Number 4, Number 2)
            (let c = field "counts" calc in (field "courses" c, field "options" c, field "excluded" c, field "dual_enrollment_left_out" c))
          assertEqual "course" (String "MATH 1B", Number 5, Bool True) (field "course" math, field "units" math, field "over_cap" math)
          assertEqual "also fills" [String "quant"] (items (field "also_fills" math))
          assertEqual "options" [String "300", String "302"] (map (field "crn") (items (field "sections" math)))
          let open = head (byCrn "302" "sections")
          assertEqual "seats" (Number 3, String "live, fetched 2026-12-17 00:12 UTC") (field "open" (field "seats" open), field "source" (field "seats" open))
          assertEqual "time check" (String "clear") (field "status" (field "time_check" open))
          assertEqual "meeting" (String "09:00", String "12:00", [String "Fri"])
            (let m = head (items (field "meetings" open)) in (field "start" m, field "end" m, items (field "days" m)))
          let codes crn = map (field "reason") (concatMap (items . field "reasons") (byCrn crn "excluded"))
          assertEqual "clash" [String "time-clash"] (codes "301")
          assertEqual "waitlist only" [String "waitlist-only"] (codes "303")
          assertEqual "closed" [String "closed"] (codes "304")
          assertEqual "the window clashed with" [String "TTh 13:30-15:45"]
            (map (field "text" . field "with") (concatMap (items . field "reasons") (byCrn "305" "excluded")))
      , testCase "an unmet prerequisite is a reason code with the missing codes" $ do
          let v = optionsValue (findOptions query { oqOnly = Just ["engr"] })
              engr = head (items (field "courses" (head (items (field "slots" v)))))
              reason = head (items (field "reasons" (head (items (field "excluded" engr)))))
          assertEqual "code" (String "prerequisite-not-met") (field "reason" reason)
          assertEqual "words" (String "prerequisite not met: ENGR 11 requires MATH 1B") (field "text" reason)
          assertEqual "missing" [String "MATH 1B"] (items (field "missing" reason))
          assertEqual "course" (String "not-met") (field "status" (field "prerequisite" engr))
          assertEqual "no cap, no flag" Null (field "over_cap" engr)
      ]
  , testGroup "the outline"
      [ testCase "every section that could be added keeps its CRN, time and dated seats; the rest are counted by reason" $ do
          let text = renderOutline (findOptions query { oqOnly = Just ["calc"] })
          has ("CRN 302  Lecture F 9:00 AM-12:00 PM  | Open (3 of 40 seats open; 10 of 10 waitlist seats open [" ++ source ++ "])  | time: checked clear") text
          has "CRN 311  Lecture TBA TBA  | Open" text
          has "| time: could NOT be checked (TBA)" text
          has "| time: cannot clash (no meeting time)" text
          has "not available: 4 sections (closed 1, waitlist-only 1, time-clash 2)" text
          assertBool "an excluded section is not spelled out" (not ("CRN 304" `isInfixOf` text))
      , testCase "a slot with nothing to add still lists its full sections with their waitlist figures" $ do
          let text = renderOutline (findOptions query { oqOnly = Just ["phys"] })
          has "NO OPTION this term" text
          has "PHYS 4A  CRN 502  Waitlist  0 of 30 seats open; 4 of 10 waitlist seats open" text
      , testCase "the structured outline leaves out courses with nothing to add and counts exclusions by reason" $ do
          let v = outlineValue (findOptions query { oqOnly = Just ["engr", "calc"] })
              slotNamed i = head ([s | s <- items (field "slots" v), field "id" s == String i] ++ [Null])
              calc = slotNamed "calc"
              engr = slotNamed "engr"
          assertEqual "detail" (String "outline") (field "detail" v)
          assertEqual "engr lists no course" [] (items (field "courses" engr))
          assertEqual "engr counts its exclusion" (Number 1) (field "prerequisite-not-met" (field "excluded_by_reason" engr))
          assertEqual "no excluded list" [Null, Null] (map (field "excluded") (items (field "courses" calc)))
      ]
  , testGroup "slots the registered sections fill"
      [ testCase "a slot a registered section fills is said to be covered, and the outline lists nothing to add for it" $ do
          -- the student is registered in MATH 1B, which fills "quant" outright; MATH 1BH could fill it too
          let q = query { oqSlots = [slot "quant" ["MATH 1B", "MATH 1BH"], slot "engr" ["ENGR 11"]]
                        , oqChosen = either (error . show) id (resolveCommitments term [Commitment "302" Registered]), oqAvoid = [] }
              r = findOptions q
              text = renderOutline r
          quant <- slotOf "quant" r
          assertEqual "covered by" [Chosen "MATH 1B" "302" Registered] (soCovered quant)
          has "-- quant  the quant requirement (needs 1; covered by what is registered)" text
          has "   MATH 1B  CRN 302  registered: fills this slot if it is passed" text
          assertBool ("nothing offered for a covered slot\n" ++ text) (not ("MATH 1BH" `isInfixOf` text))
          let v = head ([s | s <- items (field "slots" (outlineValue r)), field "id" s == String "quant"] ++ [Null])
          assertEqual "still needed" (Number 0) (field "still_needed" v)
          assertEqual "no course listed" [] (items (field "courses" v))
          assertEqual "who covers it" [String "302"] (map (field "crn") (items (field "covered_by" v)))
      , testCase "asked for by id, a covered slot still lists every section" $ do
          let q = query { oqSlots = [slot "quant" ["MATH 1B", "MATH 1BH"]], oqOnly = Just ["quant"]
                        , oqChosen = either (error . show) id (resolveCommitments term [Commitment "302" Registered]), oqAvoid = [] }
              text = renderOptions (findOptions q)
          has "covered by what is registered" text
          has "CRN 312  MATH-001BH-02W" text
      , testCase "a waitlisted section covers nothing" $ do
          let q = query { oqSlots = [slot "hist" ["HIST 4A"]] }
          hist <- slotOf "hist" (findOptions q)
          assertEqual "covered by" [] (soCovered hist)
          has "-- hist  the hist requirement (needs 1; 0 courses, 0 sections could be added)" (renderOutline (findOptions q))
      , testCase "a registered course counts once among slots of one kind, and a slot needing two is half covered" $ do
          let two = (slot "pair" ["CHEM 1A", "PHYS 4A"]) { slCount = 2 }
              q = query { oqSlots = [slot "chem" ["CHEM 1A"], slot "science" ["CHEM 1A", "PHYS 4A"]] }
              r = findOptions q
          covered <- mapM (\i -> soCovered <$> slotOf i r) ["chem", "science"]
          assertEqual "one of the two" 1 (length (concat covered))
          has "-- pair  the pair requirement (needs 2, 1 more beyond what is registered; 0 courses, 0 sections could be added)"
            (renderOutline (findOptions query { oqSlots = [two] }))
      ]
  ]
