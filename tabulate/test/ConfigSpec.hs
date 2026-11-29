module ConfigSpec (configTests) where

import TestPaths (privateDir, realCase)
import Data.List (sort)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

import Requirements

-- Expected values are the ones the JSON files held before the move to TOML.
configTests :: TestTree
configTests = testGroup "TOML config"
  [ realCase "preferences.toml" $ do
      p <- loadPrefs (privateDir ++ "/preferences.toml")
      assertEqual "cap left to the record" False (pCapFixed p)
      assertEqual "unit cost" 0.01 (pUnitCost p)
      assertEqual "course cost" 0.01 (pCourseCost p)
      assertEqual "double count" True (pDoubleCount p)
      assertEqual "weights" [("ge", 2), ("major", 6), ("math", 20), ("theatre", 6), ("writing", 20)] (sort (pWeights p))
      assertEqual "goal slots" [("growth-math", 12, 6), ("growth-writing", 10, 5)]
        [(slId s, maybe 0 id (slWeight s), length (slCodes s)) | s <- pGoalSlots p]
  , testCase "with no max_units_per_term the cap is left to the record" $
      assertEqual "fixed" (Right False) (pCapFixed <$> parsePrefs "[weights]\nge = 2\n")
  , testCase "a max_units_per_term in preferences overrides the record" $
      assertEqual "cap" (Right (True, 9)) ((\p -> (pCapFixed p, pMaxUnits p)) <$> parsePrefs "max_units_per_term = 9\n[weights]\nge = 2\n")
  , realCase "ucsc-assumptions.toml" $ do
      a <- loadAssumptions (privateDir ++ "/ucsc-assumptions.toml")
      assertEqual "entries"
        [ ("KRSG 80A", ["1A"], ["ENGL C1000"])
        , ("WRIT 2", ["1B"], ["ENGL C1001"])
        , ("PHIL 9", [], ["PHIL 7"]) ]
        [(asUcsc x, asSlots x, asEquivalent x) | x <- a]
      assertEqual "note kept" "Foothill TES: UCSC WRIT 2 = ENGL 1C Argumentative Writing & Critical Thinking" (asNote (a !! 1))
  ]
