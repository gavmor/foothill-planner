{-# LANGUAGE OverloadedStrings #-}
module PlanHorizonSpec (planHorizonTests) where

import Data.IORef (modifyIORef, newIORef, readIORef)
import qualified Data.Map.Strict as M
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, assertFailure, testCase, (@?=))

import Plan.IR
import Plan.Solve

fake :: Int -> PlanSolution
fake c = PlanSolution c 0 0 Nothing [] M.empty

runSearch :: Int -> [HorizonCheck] -> IO HorizonAnswer
runSearch n xs = searchHorizons (\k -> pure (xs !! k)) n

-- | The same search, with the horizons it asked about in the order it asked.
tracedSearch :: Int -> [HorizonCheck] -> IO (HorizonAnswer, [Int])
tracedSearch n xs = do
  asked <- newIORef []
  answer <- searchHorizons (\k -> modifyIORef asked (k :) >> pure (xs !! k)) n
  order <- readIORef asked
  pure (answer, reverse order)

planHorizonTests :: TestTree
planHorizonTests = testGroup "iterative horizon proof semantics"
  [ testCase "K=0 feasible proves completion 0" $ do
      r <- runSearch 0 [HorizonFeasible (fake 0)]
      r @?= HorizonsProven (fake 0)
  , testCase "K=0 infeasible and K=1 feasible proves 1" $ do
      r <- runSearch 1 [HorizonInfeasible, HorizonFeasible (fake 1)]
      r @?= HorizonsProven (fake 1)
  , testCase "empty gap term is valid: K=2 infeasible and K=3 feasible proves 3" $ do
      r <- runSearch 3 [HorizonInfeasible, HorizonInfeasible, HorizonInfeasible, HorizonFeasible (fake 3)]
      r @?= HorizonsProven (fake 3)
  , testCase "an unknown shorter horizon is resolved by a later infeasible horizon" $ do
      r <- runSearch 3 [HorizonInfeasible, HorizonUnknown Nothing "time", HorizonInfeasible, HorizonFeasible (fake 3)]
      case r of
        HorizonsProven p -> assertEqual "completion" 3 (solCompletionQuarter p)
        other -> assertFailure ("expected a proof, got " ++ show other)
  , testCase "unknown at K=2 leaves a feasible K=3 unproven" $ do
      r <- runSearch 3 [HorizonInfeasible, HorizonInfeasible, HorizonUnknown Nothing "time", HorizonFeasible (fake 3)]
      case r of
        HorizonsProven _ -> assertFailure "claimed a proof despite the unknown shorter horizon"
        HorizonsCandidate p lower _ -> do
          assertEqual "completion" 3 (solCompletionQuarter p)
          assertEqual "lower bound" 2 lower
        other -> assertFailure ("expected a candidate, got " ++ show other)
  , testCase "incumbent found at K=3 finishing at 2 is proven when K=1 is infeasible" $ do
      r <- runSearch 3 [HorizonInfeasible, HorizonInfeasible, HorizonUnknown Nothing "time", HorizonFeasible (fake 2)]
      case r of
        HorizonsProven p -> assertEqual "completion" 2 (solCompletionQuarter p)
        other -> assertFailure ("expected a proof, got " ++ show other)
  , testCase "incumbent found at K=2 with K=1 unknown is not proven" $ do
      r <- runSearch 2 [HorizonInfeasible, HorizonUnknown Nothing "time", HorizonFeasible (fake 2)]
      case r of
        HorizonsProven _ -> assertFailure "claimed a proof despite the unknown K=1"
        HorizonsCandidate p lower _ -> do
          assertEqual "completion" 2 (solCompletionQuarter p)
          assertEqual "lower bound" 1 lower
        other -> assertFailure ("expected a candidate, got " ++ show other)
  , testCase "all horizons infeasible" $ do
      r <- runSearch 2 [HorizonInfeasible, HorizonInfeasible, HorizonInfeasible]
      r @?= HorizonsInfeasible
  , testCase "an unknown horizon is resolved by a later infeasible horizon" $ do
      r <- runSearch 2 [HorizonUnknown Nothing "time", HorizonInfeasible, HorizonInfeasible]
      r @?= HorizonsInfeasible
  , testCase "no plan and an unknown horizon is unknown" $ do
      r <- runSearch 1 [HorizonInfeasible, HorizonUnknown Nothing "time"]
      r @?= HorizonsUnknown "time"
  , testCase "the first unsettled horizon sends the search to the longest one for an upper bound" $ do
      -- Horizons 2, 3 and 4 are all too hard to settle; only the longest yields a plan. Asking them in
      -- order would spend the budget on 2, 3 and 4 and answer nothing.
      let hard = HorizonUnknown Nothing "time"
      (r, order) <- tracedSearch 5 [HorizonInfeasible, HorizonInfeasible, hard, hard, hard, HorizonFeasible (fake 4)]
      order @?= [0, 1, 2, 5, 3]
      case r of
        HorizonsCandidate p lower _ -> do
          assertEqual "a plan by quarter" 4 (solCompletionQuarter p)
          assertEqual "none sooner than" 2 lower
        other -> assertFailure ("expected a bracketed candidate, got " ++ show other)
  , testCase "a probe that finds no plan sends the search back to where it left off" $ do
      let hard = HorizonUnknown Nothing "time"
      (r, order) <- tracedSearch 4 [HorizonInfeasible, hard, HorizonInfeasible, HorizonFeasible (fake 3), hard]
      order @?= [0, 1, 4, 2, 3]
      r @?= HorizonsProven (fake 3)
  , testCase "an infeasible probe settles every shorter horizon at once" $ do
      (r, order) <- tracedSearch 4 [HorizonInfeasible, HorizonUnknown Nothing "time", HorizonInfeasible, HorizonInfeasible, HorizonInfeasible]
      order @?= [0, 1, 4]
      r @?= HorizonsInfeasible
  , testCase "a feasible plan below a proven lower bound is a failure" $ do
      r <- runSearch 2 [HorizonInfeasible, HorizonInfeasible, HorizonFeasible (fake 1)]
      case r of
        HorizonFailure _ -> pure ()
        other -> assertFailure ("expected a failure, got " ++ show other)
  ]
