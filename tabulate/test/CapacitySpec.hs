module CapacitySpec (capacityTests) where

import TestPaths (foothillXml, ucscXml, realCase)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import Capacity
import Transcript

-- A course with a grade, units attempted, units earned and quality points.
course :: String -> Rational -> Rational -> Maybe Rational -> Course
course g att earned pts = Course "X" "1" "t" g att earned pts

-- A term whose graded units were all earned at the given grade point average.
graded :: String -> Rational -> Rational -> Term
graded name units gpa = Term name [course "B" units units (Just (units * gpa))] Nothing

load :: String -> Rational -> Rational -> Int -> Gpa -> TermLoad
load = TermLoad

capacityTests :: TestTree
capacityTests = testGroup "Academic capacity"
  [ testGroup "what a term shows"
      [ testCase "units attempted and earned, withdrawals counted apart, GPA over graded units only" $ do
          let t = Term "Winter 2024"
                    [ course "B" 5 5 (Just 15), course "W" 0 0 Nothing, course "P" 4 4 Nothing ] Nothing
          assertEqual "load" [TermLoad "Winter 2024" 9 9 1 (Gpa 3)] (loads (Transcript "x" [t] Nothing))
      , testCase "where the transcript prints no quality points, the GPA comes from the letter grades" $ do
          let t = Term "Fall 2023" [course "B-" 5 5 Nothing, course "C" 5 5 Nothing, course "P" 2 2 Nothing] Nothing
          assertEqual "gpa" [Gpa 2.35] (map tlGpa (loads (Transcript "x" [t] Nothing)))
      , testCase "an F counts as zero points over its units" $ do
          let t = Term "Fall 2024" [course "A" 4 4 Nothing, course "F" 4 0 Nothing] Nothing
          assertEqual "gpa" [Gpa 2] (map tlGpa (loads (Transcript "x" [t] Nothing)))
      , testCase "a grade the table does not know makes the GPA unknown, and says which grade" $ do
          let t = Term "Fall 2024" [course "A" 4 4 Nothing, course "Z" 4 4 Nothing] Nothing
          assertEqual "gpa" [Unknown "Z"] (map tlGpa (loads (Transcript "x" [t] Nothing)))
      , testCase "a term with only pass/no-pass units has no GPA" $ do
          let t = Term "Fall 2024" [course "P" 4 4 Nothing] Nothing
          assertEqual "gpa" [NoGradedUnits] (map tlGpa (loads (Transcript "x" [t] Nothing)))
      , testCase "a term of withdrawals alone is still listed, with nothing attempted" $ do
          let t = Term "Spring 2024" [course "W" 0 0 Nothing, course "W" 0 0 Nothing] Nothing
          assertEqual "load" [TermLoad "Spring 2024" 0 0 2 NoGradedUnits] (loads (Transcript "x" [t] Nothing))
      ]
  , testGroup "a term that went well"
      [ testCase "nine tenths completed, no withdrawals, GPA of 3.0 or better" $
          assertBool "well" (wentWell defaultRules (load "t" 13 13 0 (Gpa 3.3)))
      , testCase "pass/no-pass only: completion alone decides" $
          assertBool "well" (wentWell defaultRules (load "t" 9 9 0 NoGradedUnits))
      , testCase "a low GPA is not" $
          assertBool "not well" (not (wentWell defaultRules (load "t" 12 12 0 (Gpa 2.5))))
      , testCase "units not earned are not" $
          assertBool "not well" (not (wentWell defaultRules (load "t" 10 8 0 (Gpa 3.5))))
      , testCase "a withdrawal is not, however good the rest" $
          assertBool "not well" (not (wentWell defaultRules (load "t" 6 6 1 (Gpa 4))))
      , testCase "a GPA that cannot be worked out is not a pass: it never counts as a quarter that went well" $
          assertBool "not well" (not (wentWell defaultRules (load "t" 12 12 0 (Unknown "Z"))))
      , testCase "nothing attempted is not" $
          assertBool "not well" (not (wentWell defaultRules (load "t" 0 0 0 NoGradedUnits)))
      ]
  , testGroup "the estimate"
      [ testCase "the heaviest term that went well, with the terms it rests on" $ do
          let ts = [load "Winter 2024" 13 13 0 (Gpa 3.3), load "Winter 2025" 9 9 0 (Gpa 3.2), load "Spring 2025" 16 10 1 (Gpa 2)]
              c = estimateCapacity defaultRules ts
          assertEqual "units" (Just 13) (capUnits c)
          assertEqual "evidence" ["Winter 2024", "Winter 2025"] (map tlTerm (capWell c))
      , testCase "a heavier term that went badly does not raise it" $ do
          let ts = [load "a" 12 12 0 (Gpa 3.4), load "b" 12 12 0 (Gpa 3.1), load "c" 18 18 0 (Gpa 2.1)]
          assertEqual "units" (Just 12) (capUnits (estimateCapacity defaultRules ts))
      , testCase "one good term is not enough to say" $ do
          let c = estimateCapacity defaultRules [load "a" 13 13 0 (Gpa 3.3), load "b" 9 4 2 (Gpa 1)]
          assertEqual "units" Nothing (capUnits c)
          assertBool ("the note says why: " ++ capNote c) ("2" `elem` words (capNote c))
      , testCase "quarters long ago do not count: only the last five years of the record" $ do
          let old = load "Fall 2009" 16 16 0 (Gpa 3.6)
              ts = [old, load "Winter 2024" 13 13 0 (Gpa 3.3), load "Winter 2025" 9 9 0 (Gpa 3.2)]
              c = estimateCapacity defaultRules ts
          assertEqual "units" (Just 13) (capUnits c)
          assertEqual "evidence" ["Winter 2024", "Winter 2025"] (map tlTerm (capWell c))
      , testCase "old quarters alone are not evidence" $ do
          let ts = [load "Fall 2009" 16 16 0 (Gpa 3.6), load "Winter 2010" 15 15 0 (Gpa 3.4), load "Winter 2024" 13 13 0 (Gpa 3.3)]
          assertEqual "units" Nothing (capUnits (estimateCapacity defaultRules ts))
      , testCase "no record, no estimate" $
          assertEqual "units" Nothing (capUnits (estimateCapacity defaultRules []))
      , testCase "terms are weighed together across transcripts: a load of 12 at one school and 13 at another" $ do
          let c = estimateCapacity defaultRules (loads (Transcript "a" [graded "A1" 12 3.5] Nothing) ++ loads (Transcript "b" [graded "B1" 13 3.2] Nothing))
          assertEqual "units" (Just 13) (capUnits c)
      ]
  , realCase "on the real Foothill record: Winter 2024 was 13 units at 3.3, and Spring 2024 was three withdrawals" $ do
      src <- readFile foothillXml
      t <- either assertFailure pure (parseTranscript src)
      let ls = loads t
          find n = [l | l <- ls, tlTerm l == n]
      assertEqual "winter" [13] (map tlAttempted (find "Winter 2024"))
      assertEqual "spring withdrawals" [3] (map tlWithdrawn (find "Spring 2024"))
  ]
