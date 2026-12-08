module PlannerSpec (plannerTests) where

import TestPaths (foothillXml, ucscXml, privateDir, realCase)
import Data.Aeson (eitherDecode)
import qualified Data.ByteString.Lazy.Char8 as BL
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)

import Planner
import PlanReport (World (..), loadWorld, passingCodes, programSlots, scenario)
import Prereq
import Requirements
import Schedule

meeting :: String -> String -> Meeting
meeting ty raw = parseMeeting ty raw

section :: String -> String -> [Meeting] -> Section
section name dates ms = Section name "0" "Open" "" "In-person" (parseDates dates) ms

offering :: String -> Rational -> String -> [Section] -> Offering
offering i u pre ss = Offering i i u "" "" pre "" "" ss

prefs :: Prefs
prefs = Prefs 12 [("math", 20), ("writing", 20), ("ge", 2)] 0.01 0.01 [] True True

slot :: String -> String -> [String] -> Slot
slot i g cs = Slot i i g 1 False cs Nothing Nothing Nothing

full :: String
full = "1/4/2027 - 3/26/2027"

plannerTests :: TestTree
plannerTests = testGroup "schedule logic"
  [ testGroup "meetings"
      [ testCase "TTh 10:00 AM-12:15 PM" $ do
          let m = parseMeeting "Lecture" "TTh 10:00 AM-12:15 PM"
          assertEqual "days" [Tue, Thu] (mDays m)
          assertEqual "time" (Just (600, 735)) (mTime m)
      , testCase "12:30 PM is 750 minutes, 12:15 AM is 15" $ do
          assertEqual "pm" (Just (750, 810)) (mTime (parseMeeting "x" "M 12:30 PM-1:30 PM"))
          assertEqual "am" (Just (15, 75)) (mTime (parseMeeting "x" "M 12:15 AM-1:15 AM"))
      , testCase "TBA has no days or time; 'ThF TBA' has days but no time" $ do
          assertEqual "tba" ([], Nothing) (let m = parseMeeting "x" "TBA TBA" in (mDays m, mTime m))
          assertEqual "thf" ([Thu, Fri], Nothing) (let m = parseMeeting "x" "ThF TBA" in (mDays m, mTime m))
      , testCase "overlap needs a shared day, overlapping time and overlapping dates" $ do
          let a = section "a" full [meeting "L" "MW 10:00 AM-11:00 AM"]
              b = section "b" full [meeting "L" "W 10:30 AM-11:30 AM"]
              c = section "c" full [meeting "L" "W 11:00 AM-12:00 PM"]
              d = section "d" full [meeting "L" "T 10:00 AM-11:00 AM"]
              late = section "e" "2/15/2027 - 3/26/2027" [meeting "L" "MW 10:00 AM-11:00 AM"]
              early = section "f" "1/4/2027 - 2/12/2027" [meeting "L" "MW 10:00 AM-11:00 AM"]
          assertBool "a/b clash" (sectionsConflict a b)
          assertBool "a/c touch but do not overlap" (not (sectionsConflict a c))
          assertBool "a/d different days" (not (sectionsConflict a d))
          assertBool "late-start vs early-ending do not meet" (not (sectionsConflict late early))
      , testCase "units parse" $ do
          assertEqual "4" 4 (parseUnits "4 units")
          assertEqual "4.5" (9 / 2) (parseUnits "4.5 units")
      , testCase "decoding keeps room, raw units and transferability without changing timing" $ do
          let json = BL.pack $ concat
                [ "{\"id\":\"ACTG 1A\",\"units\":\"0 units\",\"transferability\":\"None\",\"sections\":[{"
                , "\"crn\":\"31168\",\"dates\":\"1/4/2027 - 3/26/2027\",\"modality\":\"IN-PERSON some wkly online\","
                , "\"meetings\":[{\"type\":\"Lecture\",\"room\":\"5613\",\"when\":\"TTh 10:00 AM-11:50 AM\"},"
                , "{\"type\":\"Lecture\",\"room\":\"Online\",\"when\":\"TBA TBA\"}]}]}" ]
          case eitherDecode json :: Either String Offering of
            Left e -> assertBool ("decode: " ++ e) False
            Right o -> do
              assertEqual "units text" "0 units" (ofUnitsRaw o)
              assertEqual "units" 0 (ofUnits o)
              assertEqual "transferability" "None" (ofTransferability o)
              let sec = head (ofSections o)
                  noRooms = sec { secMeetings = [m { mRoom = "" } | m <- secMeetings sec] }
              assertEqual "one section" 1 (length (ofSections o))
              assertEqual "rooms" ["5613", "Online"] (map mRoom (secMeetings sec))
              assertEqual "timed meeting" (parseMeetingInRoom "5613" "Lecture" "TTh 10:00 AM-11:50 AM") (head (secMeetings sec))
              assertEqual "same timing as without rooms" (sectionTime noRooms) (sectionTime sec)
              assertBool "same overlap as without rooms" (sectionsConflict sec noRooms)
      ]
  , testGroup "prerequisites"
      [ testCase "codes, including a bare number after 'or'" $ do
          assertEqual "anth" ["ANTH 1", "ANTH 1H"] (codesIn "Completion of or concurrent enrollment in ANTH 1 or 1H.")
          assertEqual "math" ["MATH 47", "MATH 48C"] (codesIn "MATH 47 or MATH 48C or equivalent.")
      , testCase "held course satisfies; none listed is OK" $ do
          assertEqual "ok" PrOK (prereqStatus (S.fromList ["MATH 48B"]) "MATH 48B.")
          assertEqual "none" PrOK (prereqStatus S.empty "")
      , testCase "'or equivalent' never counts: without the named course the prerequisite is unmet" $ do
          assertEqual "unmet" (PrUnmet ["MATH 47", "MATH 48C"]) (prereqStatus (S.fromList ["MATH 48B"]) "MATH 47 or MATH 48C or equivalent.")
          assertEqual "ok when held" PrOK (prereqStatus (S.fromList ["MATH 48C"]) "MATH 47 or MATH 48C or equivalent.")
      , testCase "plain named prerequisite not held is unmet" $
          assertEqual "unmet" (PrUnmet ["THTR 20A"]) (prereqStatus S.empty "THTR 20A.")
      , testCase "placement and audition are CHECK" $ do
          assertBool "placement" (case prereqStatus S.empty "Placement as determined by the college's multiple measures assessment process." of PrCheck _ -> True; _ -> False)
          assertBool "audition" (case prereqStatus S.empty "Requires a pre-arranged audition and instructor selection." of PrCheck _ -> True; _ -> False)
      ]
  , testGroup "planner"
      [ testCase "chains MATH 48C (Winter) into MATH 1A (Spring) instead of relying on 'equivalent'" $ do
          let w = [offering "MATH 48C" 5 "MATH 48B." [section "w" full [meeting "L" "MW 9:00 AM-10:15 AM"]]]
              s = [offering "MATH 1A" 5 "MATH 47 or MATH 48C or equivalent." [section "s" full [meeting "L" "MW 9:00 AM-10:15 AM"]]]
              slots = [slot "2" "math" ["MATH 48C", "MATH 1A"], slot "growth-math" "growth" ["MATH 1A"]]
              p = plan (Config slots prefs { pGoalSlots = [] } (S.fromList ["MATH 48B"]) [w, s])
          assertEqual "picks" [("MATH 48C", 0), ("MATH 1A", 1)] [(ofId (pkOffer k), pkTerm k) | k <- plPicks p]
          assertEqual "no unverified prerequisite" [] [() | k <- plPicks p, PrCheck _ <- [pkStatus k]]
          assertEqual "fills" [("2", "MATH 48C"), ("growth-math", "MATH 1A")] [(slId (siSlot (fiSlot f)), fiCourse f) | f <- plFills p]
      , testCase "a long chain beats a one-term substitute: 48C now unlocks the major's calculus sequence" $ do
          let w = [ offering "STAT C1000" 5 "Placement." [section "st" full [meeting "L" "TTh 10:00 AM-12:15 PM"]]
                  , offering "MATH 48C" 5 "MATH 48B." [section "c" full [meeting "L" "TTh 1:30 PM-3:45 PM"]] ]
              s = [ offering "MATH 1A" 5 "MATH 47 or MATH 48C or equivalent." [section "a" full [meeting "L" "MW 9:00 AM-11:15 AM"]]
                  , offering "MATH 1B" 5 "MATH 1A or 1AH." [section "b" full [meeting "L" "MW 1:00 PM-3:15 PM"]] ]
              area2 = slot "2" "math" ["STAT C1000", "MATH 48C", "MATH 1A"]
              calc1 = slot "math1a" "major" ["MATH 1A"]
              calc2 = slot "math1b" "major" ["MATH 1B"]
              p = plan (Config [area2, calc1, calc2] prefs { pWeights = ("major", 6) : pWeights prefs } (S.fromList ["MATH 48B"]) [w, s])
          assertEqual "picks" [("MATH 48C", 0), ("MATH 1A", 1)] [(ofId (pkOffer k), pkTerm k) | k <- plPicks p]
      , realCase "real data: engineering starts with MATH 48C in Winter when MATH 48B is held" $ do
          world <- loadWorld foothillXml ucscXml
                     [("Winter 2027", "../data/schedule-2027W.json"), ("Spring 2027", "../data/schedule-2027S.json")]
          assertBool "MATH 48B counts as held" (S.member "MATH 48B" (passingCodes (wFoothill world)))
          eng <- programSlots world "../data" "engineering"
          let (cfg, _) = scenario world eng False
              p = plan cfg
          assertBool ("MATH 48C planned for Winter; plan was " ++ show [(ofId (pkOffer k), pkTerm k) | k <- plPicks p])
                     (("MATH 48C", 0) `elem` [(ofId (pkOffer k), pkTerm k) | k <- plPicks p])
      , realCase "real data: MATH 48C carries a large unlock value for engineering" $ do
          world <- loadWorld foothillXml ucscXml
                     [("Winter 2027", "../data/schedule-2027W.json"), ("Spring 2027", "../data/schedule-2027S.json")]
          eng <- programSlots world "../data" "engineering"
          let (cfg, _) = scenario world eng False
              u = M.findWithDefault 0 "MATH 48C" (unlockValues cfg)
          assertBool ("unlock value of MATH 48C was " ++ show u) (u > 5)
      , realCase "real data, Area 2 + engineering slots only: 48C in Winter" $ do
          world <- loadWorld foothillXml ucscXml
                     [("Winter 2027", "../data/schedule-2027W.json"), ("Spring 2027", "../data/schedule-2027S.json")]
          eng <- programSlots world "../data" "engineering"
          let (cfg0, _) = scenario world eng False
              cfg = cfg0 { cfgSlots = [s | s <- cfgSlots cfg0, slId s == "2" || slGroup s == "major"] }
              p = plan cfg
              picks = [(ofId (pkOffer k), pkTerm k) | k <- plPicks p]
          assertBool ("plan was " ++ show picks) (("MATH 48C", 0) `elem` picks)
      , testCase "never plans a course alongside its own prerequisite in the same term" $ do
          let t = [ offering "ENGL C1000" 5 "Placement." [section "a" full [meeting "L" "MW 9:00 AM-10:15 AM"]]
                  , offering "ENGL C1003" 5 "ENGL C1000 or equivalent." [section "b" full [meeting "L" "TTh 9:00 AM-10:15 AM"]] ]
              slots = [slot "1A" "writing" ["ENGL C1000"], slot "1B" "writing" ["ENGL C1003"]]
              p = plan (Config slots prefs S.empty [t, t])
          -- both fit in the cap together (10 units), but 1B must wait for 1A's term
          assertEqual "terms" [("ENGL C1000", 0), ("ENGL C1003", 1)] [(ofId (pkOffer k), pkTerm k) | k <- plPicks p]
      , testCase "a class that meets two requirements is not joined by another taken for one of them" $ do
          let t = [ offering "GEOG 1" 5 "" [section "g1" full [meeting "L" "MW 9:00 AM-10:15 AM"]]
                  , offering "GEOG 20" 4 "" [section "g20" full [meeting "L" "TTh 9:00 AM-10:15 AM"]]
                  , offering "ANTH 1L" 1 "" [section "l1" full [meeting "L" "F 9:00 AM-10:15 AM"]] ]
              slots = [slot "5-phys" "ge" ["GEOG 1", "GEOG 20"], slot "5-lab" "ge" ["GEOG 1", "ANTH 1L"]]
              p = plan (Config slots prefs S.empty [t])
          -- GEOG 1 alone is 5 units and one class; GEOG 20 with ANTH 1L is 5 units and two; both with GEOG 1 is 6
          assertEqual "picks" ["GEOG 1"] [ofId (pkOffer k) | k <- plPicks p]
          assertEqual "both filled" 2 (length (plFills p))
      , testCase "the shortlist for a general-education slot keeps a class that would meet another requirement too" $ do
          let fillers pre u n = [offering (pre ++ show i) u "" [section (pre ++ "s" ++ show i) full [meeting "L" "MW 9:00 AM-10:15 AM"]] | i <- [1 .. n :: Int]]
              xs = fillers "X " 3 8
              ls = fillers "L " 1 8
              t = xs ++ ls ++ [offering "GEOG 1" 5 "" [section "g1" full [meeting "L" "TTh 9:00 AM-10:15 AM"]]]
              slots = [slot "5-phys" "ge" ("GEOG 1" : map ofId xs), slot "5-lab" "ge" ("GEOG 1" : map ofId ls)]
              p = plan (Config slots prefs S.empty [t])
          assertEqual "picks" ["GEOG 1"] [ofId (pkOffer k) | k <- plPicks p]
      , testCase "respects the unit cap and avoids time conflicts" $ do
          let w = [ offering "A 1" 5 "" [section "a1" full [meeting "L" "MW 9:00 AM-10:15 AM"]]
                  , offering "B 1" 5 "" [section "b1" full [meeting "L" "MW 9:30 AM-10:45 AM"], section "b2" full [meeting "L" "MW 1:00 PM-2:15 PM"]]
                  , offering "C 1" 5 "" [section "c1" full [meeting "L" "TTh 9:00 AM-10:15 AM"]] ]
              slots = [slot "x" "writing" ["A 1"], slot "y" "writing" ["B 1"], slot "z" "writing" ["C 1"]]
              p = plan (Config slots prefs { pMaxUnits = 10 } S.empty [w])
          assertEqual "units" [10] (plUnits p)
          let secs = [secName (pkSection k) | k <- plPicks p, secName (pkSection k) `elem` ["a1", "b1"]]
          assertBool "a1 and b1 never together" (length secs < 2)
      , testCase "a closed section is never chosen" $ do
          let closed = (section "c" full [meeting "L" "MW 9:00 AM-10:15 AM"]) { secStatus = "Closed" }
              w = [offering "A 1" 5 "" [closed]]
              p = plan (Config [slot "x" "writing" ["A 1"]] prefs S.empty [w])
          assertEqual "none" [] (map (ofId . pkOffer) (plPicks p))
      ]
  , testGroup "committed data"
      [ realCase "requirement slots copied from the audit" $ do
          slots <- loadSlots (privateDir ++ "/requirements.json")
          let get i = head [s | s <- slots, slId s == i]
              majors = [s | s <- slots, slGroup s == "major"]
          assertEqual "area 2 eligible codes" 18 (length (slCodes (get "2")))
          assertEqual "1A codes" ["ENGL C1000", "ENGL C1000H", "ESLL 26"] (slCodes (get "1A"))
          -- the major slots are whatever the audit named, under the one neutral group
          assertEqual "the heaviest major slot" (4, 9)
            (maximum [(slCount s, length (slCodes s)) | s <- majors])
          assertEqual "area 4 needs 2 distinct subjects" (2, True) (slCount (get "4"), slDistinct (get "4"))
      , testCase "schedule snapshots match the section counts the pages declared" $ do
          w <- loadSchedule "../data/schedule-2027W.json"
          s <- loadSchedule "../data/schedule-2027S.json"
          assertEqual "winter" 1200 (sum (map (length . ofSections) w))
          assertEqual "spring" 1062 (sum (map (length . ofSections) s))
      ]
  ]