{-# LANGUAGE OverloadedStrings #-}
module SankeyJsonSpec (sankeyJsonTests) where

import Data.Aeson (Value (..), decode, encode)
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Vector as V
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, assertFailure, testCase)

import Sankey
import SankeyJson
import SankeySvg

style :: Style
style = Style
  { stWidth = 500, stHeight = 220
  , stNodeFill = \i -> if i == "a" then Color 255 0 0 1 else Color 10 20 30 (if i == "b" then 0.35 else 1)
  , stLinkFill = \l -> if plSource l == "a" then Color 0 0 255 0.55 else Color 0 128 0 0.55
  , stLabel = \i -> Label ("node " ++ i) ("sub " ++ i) (i == "b")
  , stAnnotations = [AText 10 20 "Title" 24 True "#1d2733" "start", ARect 5 6 7 8 (Color 29 39 51 1)] }

doc :: IO Value
doc = do
  placed <- either (assertFailure . ("layout: " ++)) pure
    (layout (defaultParams (150, 10, 350, 210))
       [SNode "a" 0 0, SNode "b" 0 1, SNode "m" 1 0, SNode "c" 2 0]
       [SLink "a" "m" 3, SLink "b" "m" 2, SLink "m" "c" 4])
  -- through the encoder and back, so the test sees what a file reader would
  maybe (assertFailure "output is not JSON") pure (decode (encode (sankeyJson style placed)))

field :: String -> Value -> Value
field k (Object o) = maybe Null id (KM.lookup (K.fromString k) o)
field _ _ = Null

items :: Value -> [Value]
items (Array a) = V.toList a
items _ = []

sankeyJsonTests :: TestTree
sankeyJsonTests = testGroup "Sankey JSON"
  [ testCase "page size, then one object per node, link and annotation" $ do
      d <- doc
      assertEqual "width" (Number 500) (field "width" d)
      assertEqual "height" (Number 220) (field "height" d)
      assertEqual "nodes" 4 (length (items (field "nodes" d)))
      assertEqual "links" 3 (length (items (field "links" d)))
      assertEqual "annotations" 2 (length (items (field "annotations" d)))
  , testCase "nodes carry geometry, colour as hex, and label text" $ do
      d <- doc
      let a = head (items (field "nodes" d))
      assertEqual "id" (String "a") (field "id" a)
      assertEqual "fill" (String "#ff0000") (field "fill" a)
      assertEqual "title" (String "node a") (field "title" a)
      assertEqual "sub" (String "sub a") (field "sub" a)
      assertEqual "layer" (Number 0) (field "layer" a)
      assertEqual "value" (Number 3) (field "value" a)
      assertEqual "no flag on a" (Bool False) (field "flag" a)
  , testCase "a node's opacity is its own field, apart from the hex colour" $ do
      d <- doc
      let nodes = items (field "nodes" d)
      assertEqual "opacity" [Number 1, Number 0.35] (map (field "opacity") (take 2 nodes))
  , testCase "the flagged node says so" $ do
      d <- doc
      assertEqual "b flag" (Bool True) (field "flag" (items (field "nodes" d) !! 1))
  , testCase "links name their endpoints and carry colour and opacity separately" $ do
      d <- doc
      let l0 = head (items (field "links" d))
          l2 = items (field "links" d) !! 2
      assertEqual "source" (String "a") (field "source" l0)
      assertEqual "target" (String "m") (field "target" l0)
      assertEqual "fill" (String "#0000ff") (field "fill" l0)
      assertEqual "opacity" (Number 0.55) (field "opacity" l0)
      assertEqual "other colour" (String "#008000") (field "fill" l2)
      assertEqual "value" (Number 3) (field "value" l0)
  , testCase "annotations are tagged text or rect" $ do
      d <- doc
      case items (field "annotations" d) of
        [t, r] -> do
          assertEqual "kind t" (String "text") (field "kind" t)
          assertEqual "text" (String "Title") (field "text" t)
          assertEqual "bold" (Bool True) (field "bold" t)
          assertEqual "anchor" (String "start") (field "anchor" t)
          assertEqual "kind r" (String "rect") (field "kind" r)
          assertEqual "rect fill" (String "#1d2733") (field "fill" r)
        other -> assertFailure ("expected a text and a rect, got " ++ show (length other) ++ " annotations")
  ]
