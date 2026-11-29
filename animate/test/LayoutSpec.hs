{-# LANGUAGE OverloadedStrings #-}
module LayoutSpec (layoutTests) where

import qualified Data.ByteString.Lazy.Char8 as BL8
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import Animate.Layout

-- Written by hand in the shape tabulate's `viz OUT.json` emits.
fixture :: String
fixture = concat
  [ "{\"width\":500,\"height\":220,"
  , "\"nodes\":["
  , "{\"id\":\"W:MATH 48C\",\"layer\":0,\"value\":5,\"x0\":150,\"x1\":165,\"y0\":10,\"y1\":60,\"title\":\"MATH 48C\",\"sub\":\"in person\",\"flag\":true,\"fill\":\"#2563eb\"},"
  , "{\"id\":\"P:0\",\"layer\":1,\"value\":5,\"x0\":250,\"x1\":265,\"y0\":10,\"y1\":60,\"title\":\"Theatre AA-T\",\"sub\":\"audit as is\",\"flag\":false,\"fill\":\"#46566b\",\"opacity\":0.35},"
  , "{\"id\":\"S:THTR 20A\",\"layer\":2,\"value\":5,\"x0\":350,\"x1\":365,\"y0\":10,\"y1\":60,\"title\":\"THTR 20A\",\"sub\":\"\",\"flag\":false,\"fill\":\"#b4235a\"}],"
  , "\"links\":["
  , "{\"source\":\"W:MATH 48C\",\"target\":\"P:0\",\"value\":5,\"width\":50,\"x0\":165,\"y0\":35,\"x1\":250,\"y1\":35,\"fill\":\"#b4235a\",\"opacity\":0.55},"
  , "{\"source\":\"P:0\",\"target\":\"S:THTR 20A\",\"value\":5,\"width\":50,\"x0\":265,\"y0\":35,\"x1\":350,\"y1\":35,\"fill\":\"#b4235a\",\"opacity\":0.55}],"
  , "\"annotations\":["
  , "{\"kind\":\"text\",\"x\":10,\"y\":20,\"text\":\"Title\",\"size\":24,\"bold\":true,\"fill\":\"#1d2733\",\"anchor\":\"start\"},"
  , "{\"kind\":\"rect\",\"x\":5,\"y\":6,\"w\":7,\"h\":8,\"fill\":\"#1d2733\",\"opacity\":1}]}" ]

parsed :: IO Layout
parsed = either (assertFailure . ("decode: " ++)) pure (decodeLayout (BL8.pack fixture))

layoutTests :: TestTree
layoutTests = testGroup "Layout JSON"
  [ testCase "reads the page, nodes, links and annotations" $ do
      l <- parsed
      assertEqual "size" (500, 220) (layoutWidth l, layoutHeight l)
      assertEqual "nodes" ["W:MATH 48C", "P:0", "S:THTR 20A"] (map nodeId (layoutNodes l))
      assertEqual "links" 2 (length (layoutLinks l))
      assertEqual "annotations" 2 (length (layoutAnnotations l))
  , testCase "node fields survive: geometry, label, flag, colour" $ do
      l <- parsed
      let n = head (layoutNodes l)
      assertEqual "title" "MATH 48C" (nodeTitle n)
      assertEqual "flag" True (nodeFlag n)
      assertEqual "fill" "#2563eb" (nodeFill n)
      assertEqual "box" (150, 165, 10, 60) (nodeX0 n, nodeX1 n, nodeY0 n, nodeY1 n)
  , testCase "a node's opacity survives, and is opaque when the file says nothing (older layouts)" $ do
      l <- parsed
      assertEqual "opacity" [1, 0.35, 1] (map nodeOpacity (layoutNodes l))
  , testCase "link fields survive: endpoints, centre line, width, opacity" $ do
      l <- parsed
      let k = head (layoutLinks l)
      assertEqual "ends" ("W:MATH 48C", "P:0") (linkSource k, linkTarget k)
      assertEqual "line" ((165, 35), (250, 35)) ((linkX0 k, linkY0 k), (linkX1 k, linkY1 k))
      assertEqual "width and opacity" (50, 0.55) (linkWidth k, linkOpacity k)
  , testCase "annotations come back tagged" $ do
      l <- parsed
      case layoutAnnotations l of
        [AnnText x y s size bold fill anchor, AnnRect rx ry w h rfill ropacity] -> do
          assertEqual "text" ((10, 20), "Title", 24) ((x, y), s, size)
          assertEqual "style" (True, "#1d2733", "start") (bold, fill, anchor)
          assertEqual "rect" ((5, 6), (7, 8)) ((rx, ry), (w, h))
          assertEqual "rect style" ("#1d2733", 1) (rfill, ropacity)
        other -> assertFailure ("unexpected annotations: " ++ show other)
  , testCase "a link belongs to the path node at one end" $ do
      l <- parsed
      assertEqual "paths" [Just "P:0", Just "P:0"] (map pathOfLink (layoutLinks l))
  , testCase "a link between two courses belongs to no path" $
      assertEqual "none" Nothing (pathOfLink (Link "W:a" "S:b" 1 1 0 0 0 0 "#000000" 1))
  , testCase "bad input is a Left, not an exception" $
      assertBool "Left" (either (const True) (const False) (decodeLayout "{\"width\":1}"))
  ]
