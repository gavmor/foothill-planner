-- | What Ingest.Audit can and cannot read, on fictional audits only (test/fixtures/pat).
--
-- The parser is written against `pdftotext -layout` output of the printed Degree Works worksheet:
-- a two-column page whose continuation lines are indented past column 40 (Ingest.Audit.rightColumn),
-- with a requirement table (Ingest.Audit.slotTable) that names Theatre Arts requirements only.
-- These tests pin both limits, so the extension work has a failing-to-passing target to aim at.
module AuditFormatSpec (auditFormatTests) where

import Data.Char (isSpace)
import Data.List (isInfixOf)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import Ingest.Audit (Row (..), foothillDoc, parseRows, reconcile, requirementSlots)
import Ingest.Pesc (PescDoc (..), PescSession (..))
import Requirements (Slot (..))

fixture :: FilePath -> IO String
fixture name = readFile ("test/fixtures/pat/" ++ name)

theatreLayout, mediaLayout, mediaWeb :: FilePath
theatreLayout = "audit-theatre-layout.txt"
mediaLayout = "audit-media-layout.txt"
mediaWeb = "audit-media-web.txt"

-- | The same text with its left margin removed: the page's words survive, its column geometry does not.
unaligned :: String -> String
unaligned = unlines . map (dropWhile isSpace) . lines

codesOf :: [Slot] -> String -> [String]
codesOf ss sid = concat [slCodes s | s <- ss, slId s == sid]

auditFormatTests :: TestTree
auditFormatTests = testGroup "Degree Works audit formats (fictional audits)"
  [ testGroup "pdftotext -layout, theatre major: the format the parser was written for"
      [ testCase "every requirement in the slot table is found" $ do
          ss <- slots theatreLayout
          assertEqual "slots" 14 (length ss)
          assertEqual "ids"
            ["1A", "1B", "2", "3-arts", "3-hum", "4", "5-phys", "5-bio", "5-lab", "6",
             "major-intro", "major-acting", "major-prod", "major-support"]
            (map slId ss)
      , testCase "Area 2 keeps the codes that wrapped onto the indented continuation line" $ do
          ss <- slots theatreLayout
          assertEqual "codes"
            ["C S 18", "MATH 1A", "MATH 1AH", "MATH 48C", "PSYC 7", "STAT C1000"]
            (codesOf ss "2")
      , testCase "Support Courses needs four classes" $ do
          ss <- slots theatreLayout
          assertEqual "count" [4] [slCount s | s <- ss, slId s == "major-support"]
      , testCase "the course history reconciles against the audit's own totals" $ do
          text <- fixture theatreLayout
          let (rows, printed) = parseRows text
              (bad, _) = reconcile rows printed text
          assertEqual "rows" 7 (length rows)
          assertEqual "sections" [("Area 1C", 1), ("Electives", 5), ("Not Counted", 1)]
            [(s, length [r | r <- rows, rwSection r == s]) | s <- ["Area 1C", "Electives", "Not Counted"]]
          assertEqual "discrepancies" [] bad
      , testCase "the history becomes a PESC document with one session per quarter" $ do
          text <- fixture theatreLayout
          let (rows, _) = parseRows text
          doc <- either (assertFailure . ("foothillDoc: " ++)) pure (foothillDoc text rows)
          assertEqual "person" "99000001" (pdPersonId doc)
          assertEqual "sessions" ["Fall 2023", "Winter 2024", "Spring 2024"] (map ssName (pdSessions doc))
      ]
  , testGroup "the same text without the column geometry"
      [ testCase "a wrapped course list is lost: continuation lines are read from column 40 on" $ do
          text <- fixture theatreLayout
          ss <- either (assertFailure . ("requirementSlots: " ++)) pure (requirementSlots (unaligned text))
          assertEqual "Area 2 loses PSYC 7 and STAT C1000"
            ["C S 18", "MATH 1A", "MATH 1AH", "MATH 48C"]
            (codesOf ss "2")
      ]
  , testGroup "a Media major in the same printed layout"
      [ testCase "the parse stops at the first theatre-only requirement label" $ do
          text <- fixture mediaLayout
          case requirementSlots text of
            Right ss -> assertFailure ("expected a failure, got " ++ show (map slId ss))
            Left err -> assertBool ("unexpected error: " ++ err) ("major-intro" `isInfixOf` err)
      ]
  , testGroup "text copied out of the Degree Works web worksheet"
      [ testCase "the requirement parse never starts: no block header and status share a line" $ do
          text <- fixture mediaWeb
          case requirementSlots text of
            Right ss -> assertFailure ("expected a failure, got " ++ show (map slId ss))
            Left err -> assertBool ("unexpected error: " ++ err) ("ENGLISH COMMUNICATION" `isInfixOf` err)
      , testCase "no course history is recovered either: one cell per line, no field separators" $ do
          text <- fixture mediaWeb
          let (rows, printed) = parseRows text
          assertEqual "rows" 0 (length rows)
          assertEqual "section totals" [] printed
      ]
  ]
  where
    slots name = do
      text <- fixture name
      either (assertFailure . ("requirementSlots: " ++)) pure (requirementSlots text)
