module FreshnessSpec (freshnessTests) where

import Data.Functor.Identity (Identity (..))
import Data.List (isInfixOf)
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Time (UTCTime (..), addUTCTime, fromGregorian)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import Freshness
import Ingest.Schedule (readSchedulePage)
import Planner
import PlanReport (TermLabel (..), renderPlan)
import Requirements
import Schedule

-- | Two courses cut from the college's public Winter 2027 schedule page, instructors replaced: CHEM 25
-- with seven sections (two closed, two open, two waitlisted, one dual enrollment) and ENGR 10 with one.
pageFile :: FilePath
pageFile = "test/fixtures/schedule/page-2027W-two-courses.html"

at :: Integer -> Int -> Int -> UTCTime
at y m d = UTCTime (fromGregorian y m d) 0

noon :: UTCTime
noon = addUTCTime (12 * 3600) (at 2026 12 16)

running :: String
running = "1/4/2027 - 3/26/2027"

sec :: String -> String -> String -> String -> Section
sec crn status seats when = Section ("S-" ++ crn) crn status seats "In-person" (parseDates running) [parseMeeting "Lecture" when]

course :: String -> [Section] -> Offering
course i = Offering i i 5 "5 units" "" "" "" ""

-- | A snapshot taken three weeks before 'noon': one section of X 1, open, and one of Y 1.
saved :: TermSchedule
saved = TermSchedule "2027W" (Saved NotLookedUp) (Just (at 2026 11 27)) "saved.json"
  [ course "X 1" [sec "100" "Open" "3 of 30 seats open" "MW 9:00 AM-10:15 AM"]
  , course "Y 1" [sec "200" "Open" "9 of 30 seats open" "TTh 9:00 AM-10:15 AM"] ]

-- | Today's page: X 1's section has filled, Y 1's has moved, and Z 1 is new.
today :: TermSchedule
today = TermSchedule "2027W" Live (Just noon) "https://college.example/schedule"
  [ course "X 1" [sec "100" "Closed" "0 of 30 seats open" "MW 9:00 AM-10:15 AM"]
  , course "Y 1" [sec "200" "Open" "2 of 30 seats open" "TTh 1:00 PM-2:15 PM"]
  , course "Z 1" [sec "300" "Waitlist" "0 of 30 seats open" "F 9:00 AM-12:00 PM"] ]

slot :: String -> [String] -> Slot
slot i cs = Slot i i "writing" 1 False cs Nothing Nothing Nothing

prefs :: Prefs
prefs = Prefs 12 [("writing", 20)] 0.01 0.01 [] True True

freshnessTests :: TestTree
freshnessTests = testGroup "schedule freshness"
  [ testGroup "reading the college's page"
      [ testCase "a page becomes a live reading with every section's status and seats" $ do
          page <- TIO.readFile pageFile
          case readSchedulePage "2027W" "the page" noon page of
            Left why -> assertFailure why
            Right reading -> do
              assertEqual "basis" Live (tsBasis reading)
              assertEqual "read at" (Just noon) (tsFetched reading)
              assertEqual "courses" ["CHEM 25", "ENGR 10"] (map ofId (tsOfferings reading))
              assertEqual "statuses"
                [("30753", "Closed"), ("30976", "Closed"), ("32524", "Open"), ("32309", "Open"), ("30724", "Waitlist"), ("30725", "Waitlist"), ("31240", "Waitlist"), ("30956", "Waitlist")]
                [(secCrn s, secStatus s) | o <- tsOfferings reading, s <- ofSections o]
              assertEqual "seats" ["1 of 32 seats open; 5 of 5 waitlist seats open"]
                [secSeats s | o <- tsOfferings reading, s <- ofSections o, secCrn s == "32524"]
      , testCase "a page whose sections do not add up to the count it declares is refused, with the two counts" $ do
          page <- T.replace (T.pack "8 classes scheduled") (T.pack "9 classes scheduled") <$> TIO.readFile pageFile
          case readSchedulePage "2027W" "the page" noon page of
            Left why -> assertBool why ("8" `isInfixOf` why && "9" `isInfixOf` why)
            Right _ -> assertFailure "a page that lost a section was read as a schedule"
      , testCase "a page that is not a schedule is refused rather than read as a term with no classes" $
          case readSchedulePage "2027W" "the page" noon (T.pack "<html><body><h1>Just a moment...</h1></body></html>") of
            Left _ -> pure ()
            Right reading -> assertFailure ("read " ++ show (length (tsOfferings reading)) ++ " courses off a page with none")
      ]
  , testGroup "when a newer reading is looked for"
      [ testCase "a running term takes today's page" $
          assertEqual "basis" Live (tsBasis (runIdentity (refreshed (utctDay noon) (const (pure (Right today))) saved)))
      , testCase "a lookup that fails leaves the snapshot, marked with why" $ do
          let kept = runIdentity (refreshed (utctDay noon) (const (pure (Left "the server answered 503"))) saved)
          assertEqual "basis" (Saved (LookupFailed "the server answered 503")) (tsBasis kept)
          assertEqual "offerings" (tsOfferings saved) (tsOfferings kept)
      , testCase "a term that has ended is not looked up at all" $ do
          let afterTerm = fromGregorian 2027 4 1
              kept = runIdentity (refreshed afterTerm (\_ -> error "an ended term was looked up") saved)
          assertEqual "basis" (Saved TermOver) (tsBasis kept)
      ]
  , testGroup "how a reading is described"
      [ testCase "a live reading says it is live and when it was read" $ do
          let text = describeReading (addUTCTime 240 noon) defaultStaleAfter today
          assertBool text ("live schedule, read 2026-12-16 12:00 UTC (4 minutes ago)" `isInfixOf` text)
      , testCase "a snapshot of a running term past the limit warns that seats and times may have changed" $ do
          let text = describeReading noon defaultStaleAfter saved
          assertBool text ("saved snapshot of 2026-11-27 00:00 UTC (19 days ago)" `isInfixOf` text)
          assertBool text ("older than 24 hours" `isInfixOf` text && "may have changed" `isInfixOf` text)
          assertBool "stale" (isStale noon defaultStaleAfter saved)
      , testCase "the limit is the caller's: the same snapshot is not stale under a thirty-day one" $
          assertBool "not stale" (not (isStale noon (30 * 86400) saved))
      , testCase "a failed lookup is named in the description" $ do
          let text = describeReading noon defaultStaleAfter saved { tsBasis = Saved (LookupFailed "the server answered 503") }
          assertBool text ("a live reading was tried and failed: the server answered 503" `isInfixOf` text)
      , testCase "the snapshot of an ended term is not stale: its seats no longer move" $
          assertBool "not stale" (not (isStale (at 2027 6 1) defaultStaleAfter saved { tsBasis = Saved TermOver }))
      , testCase "a live reading is never stale and a snapshot never reads as live" $ do
          assertBool "live" (not (isStale (at 2028 1 1) defaultStaleAfter today))
          assertBool (seatStamp saved) ("snapshot of 2026-11-27" `isInfixOf` seatStamp saved)
          assertBool (seatStamp today) ("live, read 2026-12-16" `isInfixOf` seatStamp today)
      ]
  , testGroup "what changed since the snapshot"
      [ testCase "a status change, a moved meeting and a new section are each reported, seat drift is not" $
          assertEqual "changes"
            [ "X 1 CRN 100: snapshot Open, live Closed"
            , "Y 1 CRN 200: snapshot met Lecture TTh 9:00 AM-10:15 AM, live meets Lecture TTh 1:00 PM-2:15 PM"
            , "Z 1 CRN 300: not in the snapshot, live Waitlist" ]
            (map renderChange (sectionChanges saved today))
      , testCase "a section today's page no longer lists is reported as gone" $
          assertEqual "changes" ["Y 1 CRN 200: snapshot Open, no longer listed"]
            (map renderChange (sectionChanges saved today { tsOfferings = take 1 (tsOfferings saved) }))
      , testCase "a lookup names the sections found, their changes, and what the reading does not list" $ do
          let check = checkSections "live" today (Just saved) ["100", "999"] ["z 1", "Q 9"]
              text = renderCheck check
          assertEqual "found" ["100", "300"] (map (secCrn . snd) (scFound check))
          assertEqual "missing" ["999", "Q 9"] (scMissing check)
          assertBool text ("Closed (0 of 30 seats open)" `isInfixOf` text)
          assertBool text ("X 1 CRN 100: snapshot Open, live Closed" `isInfixOf` text)
          assertBool text (not ("Y 1" `isInfixOf` text))
      ]
  , testGroup "planning over a reading"
      [ testCase "a section that has closed since the snapshot is planned from the snapshot and not from today's page" $ do
          let planOver reading = plan (Config [slot "x" ["X 1"]] prefs S.empty [tsOfferings reading] [])
              live = runIdentity (refreshed (utctDay noon) (const (pure (Right today))) saved)
          assertEqual "snapshot" ["100"] (map (secCrn . pkSection) (plPicks (planOver saved)))
          assertEqual "live" [] (map (secCrn . pkSection) (plPicks (planOver live)))
      , testCase "a plan prints each term's reading under its heading and beside every seat count" $ do
          let p = plan (Config [slot "y" ["Y 1"]] prefs S.empty [tsOfferings today] [])
              label = TermLabel "Winter 2027" (describeReading noon defaultStaleAfter today) (seatStamp today)
              text = renderPlan 12 [label] p
          assertBool text ("   schedule data: live schedule, read 2026-12-16 12:00 UTC" `isInfixOf` text)
          assertBool text ("Open (2 of 30 seats open)  [live, read 2026-12-16 12:00 UTC]" `isInfixOf` text)
      ]
  ]
