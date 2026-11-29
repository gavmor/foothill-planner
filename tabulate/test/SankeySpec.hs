module SankeySpec (sankeyTests) where

import Data.List (sortOn)
import qualified Data.Map.Strict as M
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import Sankey

-- The four-path graph from the infographic: Winter course -> path -> Spring course, flow = units.
nodes4 :: [SNode]
nodes4 =
  [ SNode "w48c" 0 0, SNode "wc1000" 0 1, SNode "wstat" 0 2, SNode "wc1003" 0 3
  , SNode "ta" 1 0, SNode "tb" 1 1, SNode "ea" 1 2, SNode "eb" 1 3
  , SNode "s20a" 2 0, SNode "s45a" 2 1, SNode "s1" 2 2, SNode "sc1003" 2 3, SNode "smath1a" 2 4, SNode "schem" 2 5 ]

links4 :: [SLink]
links4 =
  [ SLink "w48c" "ta" 5, SLink "w48c" "tb" 5, SLink "w48c" "ea" 5, SLink "w48c" "eb" 5
  , SLink "wc1000" "ta" 5, SLink "wc1000" "ea" 5, SLink "wstat" "tb" 5, SLink "wc1003" "eb" 5
  , SLink "ta" "s20a" 4, SLink "ta" "sc1003" 5
  , SLink "tb" "s20a" 4, SLink "tb" "s45a" 4, SLink "tb" "s1" 4
  , SLink "ea" "sc1003" 5, SLink "ea" "smath1a" 5
  , SLink "eb" "smath1a" 5, SLink "eb" "schem" 5 ]

params :: Params
params = (defaultParams (0, 0, 400, 300)) { pNodeWidth = 12, pNodePadding = 10 }

placed4 :: IO Placed
placed4 = either (assertFailure . ("layout: " ++)) pure (layout params nodes4 links4)

eps :: Double
eps = 1e-6

near :: Double -> Double -> Bool
near a b = abs (a - b) < eps

sankeyTests :: TestTree
sankeyTests = testGroup "Sankey layout"
  [ testCase "a single link fills the extent: height = value x scale" $
      case layout params [SNode "a" 0 0, SNode "b" 1 0] [SLink "a" "b" 7] of
        Right p -> do
          assertBool "scale" (near (pdScale p) (300 / 7))
          assertEqual "heights" [300, 300] [pnY1 n - pnY0 n | n <- pdNodes p]
        Left e -> assertFailure e
  , testCase "node value is the larger of inflow and outflow" $ do
      p <- placed4
      let v n = head [pnValue x | x <- pdNodes p, pnId x == n]
      assertEqual "path ta: in 10, out 9" 10 (v "ta")
      assertEqual "path tb: in 10, out 12" 12 (v "tb")
      assertEqual "48C feeds four paths" 20 (v "w48c")
  , testCase "heights and link widths share one scale" $ do
      p <- placed4
      assertBool "node heights" (and [near (pnY1 n - pnY0 n) (pnValue n * pdScale p) | n <- pdNodes p])
      assertBool "link widths" (and [near (plWidth l) (plValue l * pdScale p) | l <- pdLinks p])
  , testCase "first layer at the left edge, last layer at the right edge, fixed node width" $ do
      p <- placed4
      assertBool "layer 0" (and [near (pnX0 n) 0 | n <- pdNodes p, pnLayer n == 0])
      assertBool "last layer" (and [near (pnX1 n) 400 | n <- pdNodes p, pnLayer n == 2])
      assertBool "width" (and [near (pnX1 n - pnX0 n) 12 | n <- pdNodes p])
  , testCase "everything stays inside the extent" $ do
      p <- placed4
      assertBool "inside" (and [pnY0 n >= -eps && pnY1 n <= 300 + eps | n <- pdNodes p])
  , testCase "each column keeps its order and its padding, with no overlap" $ do
      p <- placed4
      let col ly = sortOn pnY0 [n | n <- pdNodes p, pnLayer n == ly]
          order ly = map pnId (col ly)
          want ly = [snId n | n <- sortOn snOrder [x | x <- nodes4, snLayer x == ly]]
          gaps ly = zipWith (\a b -> pnY0 b - pnY1 a) (col ly) (drop 1 (col ly))
      mapM_ (\ly -> assertEqual ("order of layer " ++ show ly) (want ly) (order ly)) [0, 1, 2]
      mapM_ (\ly -> assertBool ("padding in layer " ++ show ly ++ ": " ++ show (gaps ly)) (all (>= 10 - eps) (gaps ly))) [0, 1, 2]
  , testCase "link ends sit inside their nodes, and bands at one node do not overlap" $ do
      p <- placed4
      let node i = head [n | n <- pdNodes p, pnId n == i]
          inside y n w = y - w / 2 >= pnY0 n - eps && y + w / 2 <= pnY1 n + eps
          bandsAt end n = sortOn fst [ (end l - plWidth l / 2, end l + plWidth l / 2) | l <- pdLinks p, key l == pnId n ]
            where key = if end (head (pdLinks p)) == plY0 (head (pdLinks p)) then plSource else plTarget
          disjoint bs = and (zipWith (\(_, hi) (lo, _) -> hi <= lo + eps) bs (drop 1 bs))
      assertBool "source ends" (and [inside (plY0 l) (node (plSource l)) (plWidth l) | l <- pdLinks p])
      assertBool "target ends" (and [inside (plY1 l) (node (plTarget l)) (plWidth l) | l <- pdLinks p])
      assertBool "out bands disjoint" (and [disjoint (bandsAt plY0 n) | n <- pdNodes p])
      assertBool "in bands disjoint" (and [disjoint (sortOn fst [ (plY1 l - plWidth l / 2, plY1 l + plWidth l / 2) | l <- pdLinks p, plTarget l == pnId n ]) | n <- pdNodes p])
  , testCase "links run from a source's right edge to a target's left edge" $ do
      p <- placed4
      let m = M.fromList [(pnId n, n) | n <- pdNodes p]
      assertBool "x ends" (and [near (plX0 l) (pnX1 (m M.! plSource l)) && near (plX1 l) (pnX0 (m M.! plTarget l)) | l <- pdLinks p])
  , testCase "relaxation straightens links: a node fed by one source lines up with it" $
      case layout params [SNode "a" 0 0, SNode "b" 0 1, SNode "c" 1 0] [SLink "a" "c" 1, SLink "b" "c" 1] of
        Right p -> assertBool "c is centred between its sources"
          (let y n = let x = head [q | q <- pdNodes p, pnId q == n] in (pnY0 x + pnY1 x) / 2
           in abs (y "c" - (y "a" + y "b") / 2) < 1.5)
        Left e -> assertFailure e
  , testCase "bad input is reported, not crashed on" $ do
      assertBool "no nodes" (either (const True) (const False) (layout params [] []))
      assertBool "unknown endpoint" (either (const True) (const False) (layout params [SNode "a" 0 0] [SLink "a" "zzz" 1]))
      assertBool "duplicate ids" (either (const True) (const False) (layout params [SNode "a" 0 0, SNode "a" 1 0] []))
      assertBool "parallel links" (either (const True) (const False)
        (layout params [SNode "a" 0 0, SNode "b" 1 0] [SLink "a" "b" 1, SLink "a" "b" 2]))
  ]
