module PatSpec (patTests) where

import Data.Maybe (isJust)
import Test.Tasty (TestTree, testGroup, withResource)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)
import Text.XML.Light (parseXMLDoc)

import Capacity
import PlanReport
import Requirements (Prefs (..))
import River
import RoadPage

-- A fictional student, Pat Example, whose files are in test/fixtures/pat. Every figure below is Pat's, so
-- these tests need nothing private. Pat holds MATH 48B, COMM 4, ART 4A, THTR 1, THTR 20A and two PE classes
-- at Foothill (24 units, one quarter with a withdrawal), and three UCSC courses the planner can count.
pat :: FilePath
pat = "test/fixtures/pat"

world :: IO World
world = loadWorld "../data" (pat ++ "/foothill.pesc.xml") (pat ++ "/ucsc.pesc.xml") (horizonTermsFor 5 "../data")

patTests :: TestTree
patTests = withResource world (const (pure ())) $ \w -> testGroup "Pat Example, a fictional student"
  [ testGroup "capacity, from the record"
      [ testCase "the heaviest quarter that went well is 14 units, and the quarter with a withdrawal does not count" $ do
          c <- wCapacity <$> w
          assertEqual "units" (Just 14) (capUnits c)
          assertEqual "evidence" ["Fall 2023", "Winter 2024"] (map tlTerm (capWell c))
      , testCase "preferences set no cap, so the planner plans at 14" $ do
          p <- wPrefs <$> w
          assertEqual "fixed" False (pCapFixed p)
          assertEqual "cap" 14 (pMaxUnits p)
      ]
  , testGroup "the engineering ladder, as things stand"
      [ testCase "24 units earned, in the three quarters Pat took them" $ do
          r <- w >>= \x -> buildRiver x "../data" ("engineering", "Engineering AS")
          assertEqual "earned" 24 (rvEarned r)
          assertEqual "quarters" ["Fall 2023", "Winter 2024", "Spring 2024"] (map scQuarter (rvPast r))
      , testCase "nothing Pat already holds is planned again, and no quarter is over the cap" $ do
          r <- w >>= \x -> buildRiver x "../data" ("engineering", "Engineering AS")
          let planned = concatMap (map fst . scCourses) (rvSlices r)
          assertEqual "repeats" [] [c | c <- ["MATH 48B", "COMM 4", "ART 4A", "THTR 1", "THTR 20A"], c `elem` planned]
          assertEqual "over" [] [s | s <- rvSlices r, sliceUnits s > 14]
      , testCase "MATH 48C comes first: Pat holds 48B, and the calculus chain waits on it" $ do
          r <- w >>= \x -> buildRiver x "../data" ("engineering", "Engineering AS")
          assertEqual "first quarter" "Winter 2027" (scQuarter (head (rvSlices r)))
          assertBool "48C" ("MATH 48C" `elem` map fst (scCourses (head (rvSlices r))))
      ]
  , testGroup "if Foothill accepts the UCSC courses its equivalency list matches"
      [ testCase "the three courses Pat passed count: 15 more units" $ do
          a <- w >>= \x -> buildRiver x "../data" ("engineering", "Engineering AS")
          r <- w >>= \x -> buildRiverAccepting x "../data" ("engineering", "Engineering AS")
          assertEqual "accepted" ["KRSG 80A", "WRIT 2", "PHIL 9"] (rvAccepted r)
          assertEqual "earned" (rvEarned a + 15) (rvEarned r)
      , testCase "ENGL C1000 and C1001 are no longer planned: the UCSC courses stand in" $ do
          r <- w >>= \x -> buildRiverAccepting x "../data" ("engineering", "Engineering AS")
          let planned = concatMap (map fst . scCourses) (rvSlices r)
          assertEqual "writing" [] [c | c <- ["ENGL C1000", "ENGL C1001"], c `elem` planned]
      ]
  , testCase "the printable page is well-formed and names the programme" $ do
      x <- w
      a <- buildRiver x "../data" ("engineering", "Engineering AS")
      b <- buildRiverAccepting x "../data" ("engineering", "Engineering AS")
      let svg = renderRoadPage (RoadPage (fromToday a) (fromToday b) (pMaxUnits (wPrefs x)))
      assertBool "parses" (isJust (parseXMLDoc svg))
      assertBool "title" ("Engineering AS" `elem` map (takeWhile (/= '<') . drop 1 . dropWhile (/= '>')) (lines (replaceTags svg)))
  ]
  where
    -- one text element per line, so the title can be found without parsing
    replaceTags = concatMap (\c -> if c == '<' then "\n<" else [c])
