{-# LANGUAGE OverloadedStrings #-}
-- | Plan.Highs reads the solution file HiGHS writes. The samples are the shapes HiGHS 1.16.1 wrote for the
-- planner's own models, cut down to a few columns.
module PlanHighsSpec (planHighsTests) where

import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Numeric.Optimization.MIP (Solution (..), Status (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

import Plan.Highs (parseHighsSolution)

-- | A solution file with a feasible point: the lines after @Objective@ are the ones the @MIP@ package's
-- own reader rejects.
withPoint :: T.Text -> T.Text
withPoint status = T.unlines
  [ "Model status", status, ""
  , "# Primal solution values", "Feasible"
  , "Objective 14", "Objective_bound 12", "MIP_rel_gap 0.1428571428571"
  , "# Columns 3", "T 14", "x1_3 0", "e2 2.5"
  , "# Rows 2", "HiGHS_R0 1", "HiGHS_R1 10", ""
  , "# Dual solution values", "None", ""
  , "# Basis", "HiGHS v1", "None"
  ]

planHighsTests :: TestTree
planHighsTests = testGroup "HiGHS solution file"
  [ testCase "an optimal solution is read past the bound and gap lines, rows left out" $
      case parseHighsSolution (withPoint "Optimal") of
        Right sol -> do
          solStatus sol @?= StatusOptimal
          solObjectiveValue sol @?= Just 14
          solVariables sol @?= M.fromList [("T", 14), ("x1_3", 0), ("e2", 2.5)]
        Left err -> assertFailure err
  , testCase "a run stopped by its time limit proves nothing but keeps the plan it held" $
      case parseHighsSolution (withPoint "Time limit reached") of
        Right sol -> do
          solStatus sol @?= StatusUnknown
          M.lookup "T" (solVariables sol) @?= Just 14
        Left err -> assertFailure err
  , testCase "an infeasible model has a status and no point" $
      case parseHighsSolution "Model status\nInfeasible\n\n# Primal solution values\nNone\n\n# Dual solution values\nNone\n\n# Basis\nHiGHS v1\nNone\n" of
        Right sol -> do
          solStatus sol @?= StatusInfeasible
          solVariables sol @?= M.empty
        Left err -> assertFailure err
  , testCase "a file cut off inside its columns is an error, not a shorter solution" $
      case parseHighsSolution "Model status\nOptimal\n\n# Primal solution values\nFeasible\nObjective 3\n# Columns 3\nT 3\nx1_1 1\n" of
        Left _ -> pure ()
        Right sol -> assertFailure ("read a truncated file as " ++ show (solVariables sol))
  , testCase "a point HiGHS marks infeasible is not a solution" $
      case parseHighsSolution "Model status\nTime limit reached\n\n# Primal solution values\nInfeasible\nObjective 0\n# Columns 1\nT 0\n" of
        Right sol -> solVariables sol @?= M.empty
        Left err -> assertFailure err
  ]
