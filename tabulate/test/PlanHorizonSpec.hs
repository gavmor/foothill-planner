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

-- | What the search asked: a cheap probe of a prefix, or the one solve of the whole horizon and the lower
-- bound on the completion quarter it was given.
data Asked = Probe Int | Whole Int
  deriving (Eq, Show)

-- | Search horizons @0..n@ over scripted answers: @probes !! k@ is what the probe of prefix @k@ says, and
-- @whole@ what the solve of the whole horizon says, whatever bound it is given.
search :: Int -> [HorizonCheck] -> HorizonCheck -> IO (HorizonAnswer, [Asked])
search n probes whole = do
  asked <- newIORef []
  answer <- searchHorizon
    (\k -> modifyIORef asked (Probe k :) >> pure (probes !! k))
    (\lower -> modifyIORef asked (Whole lower :) >> pure whole)
    n
  order <- readIORef asked
  pure (answer, reverse order)

hard :: HorizonCheck
hard = HorizonUnknown Nothing "time"

unasked :: HorizonCheck
unasked = HorizonCheckFailure "the whole horizon was solved though a probe had settled the answer"

planHorizonTests :: TestTree
planHorizonTests = testGroup "horizon search semantics"
  [ testCase "a plan in the first prefix a probe cannot rule out is proven, and nothing else is solved" $ do
      (r, asked) <- search 4 [HorizonInfeasible, HorizonInfeasible, HorizonOptimal (fake 2)] unasked
      r @?= HorizonsProven (fake 2)
      asked @?= [Probe 0, Probe 1, Probe 2]
  , testCase "an empty requirement set is proven at quarter 0" $ do
      (r, _) <- search 3 [HorizonOptimal (fake 0)] unasked
      r @?= HorizonsProven (fake 0)
  , testCase "the first prefix a probe cannot settle ends the probing: the whole horizon is solved once, bounded below by it" $ do
      -- Prefixes 2 and 3 are both too hard for a probe. Probing 3 as well would spend the budget twice on
      -- models the solve of the whole horizon covers.
      (r, asked) <- search 5 [HorizonInfeasible, HorizonInfeasible, hard, hard, hard] (HorizonOptimal (fake 4))
      asked @?= [Probe 0, Probe 1, Probe 2, Whole 2]
      r @?= HorizonsProven (fake 4)
  , testCase "a plan the solver stopped on, above the bound, is a candidate with that bound" $ do
      (r, _) <- search 5 [HorizonInfeasible, HorizonInfeasible, hard] (HorizonUnknown (Just (fake 4)) "time")
      case r of
        HorizonsCandidate p lower _ -> do
          assertEqual "a plan by quarter" 4 (solCompletionQuarter p)
          assertEqual "none sooner than" 2 lower
        other -> assertFailure ("expected a bracketed candidate, got " ++ show other)
  , testCase "a plan that meets the bound is proven even though the solver stopped before saying so" $ do
      (r, _) <- search 5 [HorizonInfeasible, HorizonInfeasible, hard] (HorizonUnknown (Just (fake 2)) "time")
      r @?= HorizonsProven (fake 2)
  , testCase "a probe that stops holding a plan at its own prefix has proven it" $ do
      (r, asked) <- search 5 [HorizonInfeasible, HorizonUnknown (Just (fake 1)) "time"] unasked
      r @?= HorizonsProven (fake 1)
      asked @?= [Probe 0, Probe 1]
  , testCase "every prefix ruled out leaves the whole horizon, bounded below by its own length" $ do
      (r, asked) <- search 2 [HorizonInfeasible, HorizonInfeasible] (HorizonOptimal (fake 2))
      asked @?= [Probe 0, Probe 1, Whole 2]
      r @?= HorizonsProven (fake 2)
  , testCase "no plan in the whole horizon is infeasible" $ do
      (r, _) <- search 2 [HorizonInfeasible, HorizonInfeasible] HorizonInfeasible
      r @?= HorizonsInfeasible
      (r', _) <- search 4 [HorizonInfeasible, hard] HorizonInfeasible
      r' @?= HorizonsInfeasible
  , testCase "a solve that stops with no plan claims nothing" $ do
      (r, _) <- search 3 [HorizonInfeasible, hard] (HorizonUnknown Nothing "whole: time")
      r @?= HorizonsUnknown "whole: time"
  , testCase "a plan below a proven lower bound is a failure, not an answer" $ do
      (r, _) <- search 4 [HorizonInfeasible, HorizonInfeasible, hard] (HorizonOptimal (fake 1))
      case r of
        HorizonFailure _ -> pure ()
        other -> assertFailure ("expected a failure, got " ++ show other)
  , testCase "a failed check ends the search" $ do
      (r, asked) <- search 3 [HorizonInfeasible, HorizonCheckFailure "invalid plan"] unasked
      r @?= HorizonFailure "invalid plan"
      asked @?= [Probe 0, Probe 1]
  ]
