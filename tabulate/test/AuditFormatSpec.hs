-- | What Ingest.Audit reads, on fictional audits only (test/fixtures/pat).
--
-- No major is named in the parser, so these tests check the two things that must hold for every
-- programme: the General Education areas come from the rules file (data/audit-slot-rules.json) and
-- every other requirement is read off the audit's own label under the neutral group "major". Both
-- shapes of audit text are read: the printed `pdftotext -layout` worksheet and the column-free text
-- copied out of the Degree Works web worksheet.
module AuditFormatSpec (auditFormatTests) where

import Data.Char (isSpace)
import Data.List (nub, sort)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, assertFailure, testCase, (@?=))

import Ingest.Audit (AuditReading (..), Printed (..), Row (..), SlotRule, foothillDoc, header, loadSlotRules, parseRows, readAudit, reconcile, requirementSlots, slotRulesPath, unmatchedRules)
import Ingest.Pesc (PescDoc (..), PescSession (..))
import Requirements (DegreeUnits (..), Slot (..))
import TestPaths (testData)

fixture :: FilePath -> IO String
fixture name = readFile ("test/fixtures/pat/" ++ name)

rules :: IO [SlotRule]
rules = loadSlotRules (slotRulesPath testData)

theatreLayout, mediaLayout, mediaWeb :: FilePath
theatreLayout = "audit-theatre-layout.txt"
mediaLayout = "audit-media-layout.txt"
mediaWeb = "audit-media-web.txt"

-- | The same text with its left margin removed: the page's words survive, its column geometry does not.
unaligned :: String -> String
unaligned = unlines . map (dropWhile isSpace) . lines

codesOf :: [Slot] -> String -> [String]
codesOf ss sid = concat [slCodes s | s <- ss, slId s == sid]

geIds :: [String]
geIds = ["1A", "1B", "2", "3-arts", "3-hum", "4", "5-phys", "5-bio", "5-lab", "6"]

auditFormatTests :: TestTree
auditFormatTests = testGroup "Degree Works audit formats (fictional audits)"
  [ testGroup "pdftotext -layout, a Theatre major"
      [ testCase "the GE areas come from the rules, the major requirements from the audit's own labels" $ do
          ss <- slots theatreLayout
          assertEqual "general education" geIds [slId s | s <- ss, slGroup s /= "major"]
          assertEqual "the major, named by the audit and grouped neutrally"
            [ ("major-intro-to-theatre-dramatic-lit", "major")
            , ("major-acting-i", "major")
            , ("major-performance-technical-theatre-production", "major")
            , ("major-support-courses-16-18-units", "major") ]
            [(slId s, slGroup s) | s <- ss, slGroup s == "major"]
      , testCase "no slot carries the student's major as its group" $ do
          ss <- slots theatreLayout
          assertEqual "groups" ["ge", "major", "math", "writing"] (sort (nub (map slGroup ss)))
      , testCase "Area 2 keeps the codes that wrapped onto the indented continuation line" $ do
          ss <- slots theatreLayout
          assertEqual "codes"
            ["C S 18", "MATH 1A", "MATH 1AH", "MATH 48C", "PSYC 7", "STAT C1000"]
            (codesOf ss "2")
      , testCase "Support Courses needs four classes" $ do
          ss <- slots theatreLayout
          assertEqual "count" [4] [slCount s | s <- ss, slId s == "major-support-courses-16-18-units"]
      , testCase "the audit's own NOTE, not a slot id, says two disciplines are needed" $ do
          ss <- slots theatreLayout
          assertEqual "distinct" ["4"] [slId s | s <- ss, slDistinct s]
      , testCase "the audit's prose rows name no courses, so they are not requirements" $ do
          ss <- slots theatreLayout
          assertEqual "no Major Units or Cal-GETC slot" [] [slId s | s <- ss, null (slCodes s)]
      , testCase "the course history reconciles against the audit's own totals" $ do
          text <- fixture theatreLayout
          let (rows, printed) = parseRows text
              (bad, _) = reconcile rows printed
          assertEqual "rows" 7 (length rows)
          assertEqual "sections" [("Area 1C", 1), ("Electives", 5), ("Not Counted", 1)]
            [(s, length [r | r <- rows, rwSection r == s]) | s <- ["Area 1C", "Electives", "Not Counted"]]
          assertEqual "discrepancies" [] bad
      , testCase "the degree's own unit line is on the reading, with the in-progress units beside it" $ do
          rs <- rules
          printed <- fixture theatreLayout
          arDegree (readAudit rs printed) @?= Just (DegreeUnits 90 23 0)
          copied <- fixture mediaWeb
          fmap (\d -> (duRequired d, duApplied d)) (arDegree (readAudit rs copied)) @?= Just (90, 23)
          taking <- readFile "test/fixtures/students/priya-raman-inprogress/audit-layout.txt"
          arDegree (readAudit rs taking) @?= Just (DegreeUnits 90 33 11)
          arDegree (readAudit rs "Area 1A: English Composition   Still needed: 1 Class in ENGL C1000") @?= Nothing
      , testCase "the history becomes a PESC document with one session per quarter" $ do
          text <- fixture theatreLayout
          let (rows, _) = parseRows text
          doc <- either (assertFailure . ("header: " ++)) pure (flip foothillDoc rows <$> header text)
          assertEqual "person" "99000001" (pdPersonId doc)
          assertEqual "sessions" ["Fall 2023", "Winter 2024", "Spring 2024"] (map ssName (pdSessions doc))
      ]
  , testGroup "the same text without the column geometry"
      [ testCase "the requirements are still found; only a wrapped continuation is lost" $ do
          text <- fixture theatreLayout
          rs <- rules
          ss <- either (assertFailure . ("requirementSlots: " ++)) pure (requirementSlots rs (unaligned text))
          assertEqual "general education" geIds [slId s | s <- ss, slGroup s /= "major"]
          assertEqual "Area 2 loses the codes that had wrapped"
            ["C S 18", "MATH 1A", "MATH 1AH", "MATH 48C"]
            (codesOf ss "2")
      ]
  , testGroup "a Media major in the same printed layout"
      [ testCase "it parses: the major rows are read off the audit, not matched against a table" $ do
          ss <- slots mediaLayout
          assertEqual "general education" geIds [slId s | s <- ss, slGroup s /= "major"]
          assertEqual "the major"
            [ "major-mass-communication", "major-introduction-to-film-studies"
            , "major-screenwriting-for-narrative-media", "major-list-a-one-course-from-each-area"
            , "major-list-b-one-course", "major-list-c-one-course" ]
            [slId s | s <- ss, slGroup s == "major"]
          assertEqual "List A needs two classes" [2] [slCount s | s <- ss, slId s == "major-list-a-one-course-from-each-area"]
          assertEqual "List B's codes" ["MDIA 2A", "MDIA 3"] (codesOf ss "major-list-b-one-course")
      ]
  , testGroup "text copied out of the Degree Works web worksheet"
      [ testCase "the same requirements are read from the column-free text" $ do
          web <- slots mediaWeb
          printed <- slots mediaLayout
          assertEqual "the same slots, with the same codes"
            [(slId s, slCount s, slCodes s) | s <- printed]
            [(slId s, slCount s, slCodes s) | s <- web]
      , testCase "an area the audit does not still need is reported, not fatal" $ do
          ss <- slots mediaWeb
          rs <- rules
          assertEqual "Area 1C is met, so no rule matched it" ["1C"] (unmatchedRules rs ss)
      , testCase "the course history is recovered too: one cell per line, and no field separators" $ do
          text <- fixture mediaWeb
          let (rows, printed) = parseRows text
              (bad, _) = reconcile rows printed
          assertEqual "rows" 6 (length rows)
          assertEqual "sections" [("Area 1C", 1), ("Electives", 5)]
            [(s, length [r | r <- rows, rwSection r == s]) | s <- ["Area 1C", "Electives"]]
          assertEqual "the section totals the copy prints" [("Electives", (18, 5))] (prSections printed)
          assertEqual "discrepancies" [] bad
      ]
  ]
  where
    slots name = do
      text <- fixture name
      rs <- rules
      either (assertFailure . ("requirementSlots: " ++)) pure (requirementSlots rs text)
