module IngestSpec (ingestTests) where

import TestPaths (privateDir, realCase, testData)
import Data.List (isInfixOf)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import Ingest.Audit (codesFrom, loadSlotRules, normNumber, requirementSlots, slotRulesPath)
import Ingest.Pdf (pdfText)
import Requirements (Slot (..))

auditPdf :: FilePath
auditPdf = privateDir ++ "/foothill_degree_audit_2026-10-24.pdf"

slotsFromAudit :: IO [Slot]
slotsFromAudit = do
  text <- pdfText auditPdf
  rs <- loadSlotRules (slotRulesPath testData)
  either (assertFailure . ("requirementSlots: " ++)) pure (requirementSlots rs text)

ingestTests :: TestTree
ingestTests = testGroup "ingest"
  [ testCase "normNumber strips the F prefix and leading zeros, keeps C numbers" $
      assertEqual "numbers" [Just "4A", Just "1AH", Just "12", Just "C1000", Nothing, Nothing]
        (map normNumber ["F004A", "F01AH", "F012.", "C1000", "PSYC", "REASONING"])
  , testCase "codesFrom: a bare number inherits the last department" $
      assertEqual "codes"
        ["C S 18", "MATH 1A", "MATH 1AH", "MATH 48C", "PSYC 7", "STAT C1000"]
        (codesFrom "C_S F018. or MATH F001A or F01AH or F048C or PSYC F007. or STAT C1000")
  , realCase "audit Area 2: every MATH course is MATH, none is attributed to a wrapped label's words" $ do
      slots <- slotsFromAudit
      case [s | s <- slots, slId s == "2"] of
        [s] -> do
          assertEqual "count" 1 (slCount s)
          assertBool ("MATH 48C missing from " ++ show (slCodes s)) ("MATH 48C" `elem` slCodes s)
          assertBool ("MATH 1C missing from " ++ show (slCodes s)) ("MATH 1C" `elem` slCodes s)
          assertBool ("stray REASONING in " ++ show (slCodes s)) (not (any ("REASONING" `isInfixOf`) (slCodes s)))
        other -> assertFailure ("expected one Area 2 slot, got " ++ show (length other))
  , realCase "audit: no requirement code has a subject longer than five letters" $ do
      slots <- slotsFromAudit
      let subject c = unwords (init (words c))
          bad = [(slId s, c) | s <- slots, c <- slCodes s, length (subject c) > 5]
      assertEqual "codes whose 'subject' is really wrapped label text" [] bad
  ]
