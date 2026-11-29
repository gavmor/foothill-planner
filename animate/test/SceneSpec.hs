{-# LANGUAGE OverloadedStrings #-}
module SceneSpec (sceneTests) where

import Data.Char (toLower)
import Data.List (isInfixOf, isPrefixOf, tails)
import Data.Text (Text)
import qualified Data.Text as T
import Reanimate (Animation, duration, frameAt)
import Reanimate.Animation (renderSvg)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)

import Animate.Layout
import Animate.Scene

-- Winter courses, Spring courses, degree paths, in the shape tabulate writes. Three bands run Winter -> Spring
-- (blue) and three run Spring -> degree (pink): path 0 gets two of them and path 1 gets one.
layout3 :: Layout
layout3 = Layout 1000 800
  [ node "W:a" 0 100 50, node "W:b" 0 100 250
  , node "S:c" 1 450 50, node "S:d" 1 450 250
  , node "P:0" 2 800 50, node "P:1" 2 800 250 ]
  [ link "W:a" "S:c" 115 450 50 "#2563eb" 0.35, link "W:a" "S:d" 115 450 80 "#2563eb" 0.35, link "W:b" "S:d" 115 450 250 "#2563eb" 0.35
  , link "S:c" "P:0" 465 800 50 "#b4235a" 0.55, link "S:d" "P:0" 465 800 80 "#b4235a" 0.55, link "S:d" "P:1" 465 800 250 "#b4235a" 0.55 ]
  [ AnnText 20 30 "Title" 24 True "#1d2733" "start", AnnRect 20 40 30 8 "#999999" 0.55 ]
  where
    node i layer x y = Node i ("title " <> i) "sub" False "#2563eb" layer x (x + 15) y (y + 60) 1
    link s t x0 x1 y fill op = Link s t 5 30 x0 y x1 y fill op

anim :: Animation
anim = scene layout3

-- A bare node and a bare stream between two columns, for layouts that are not the three-column fixture.
plain :: Text -> Int -> Double -> Node
plain i layer x = Node i "" "" False "#2563eb" layer x (x + 15) 100 200 1

stream :: Text -> Text -> Double -> Double -> Link
stream s t x0 x1 = Link s t 5 30 x0 150 x1 150 "#2563eb" 0.4

frameSvg :: Double -> String
frameSvg t = renderSvg Nothing Nothing (frameAt t anim)

-- How many times a tag opens in the rendered frame at time t.
count :: String -> Double -> Int
count tag t = length [() | rest <- tails (frameSvg t), ("<" ++ tag) `isPrefixOf` rest]

-- Is a link of this colour drawn in the frame at time t?
drawn :: String -> Double -> Bool
drawn colour t = ("stroke=\"" ++ map toLower colour ++ "\"") `isInfixOf` map toLower (frameSvg t)

-- The second half starts here, and not a frame earlier.
halfway :: Double
halfway = introSecs + pathSecs

sceneTests :: TestTree
sceneTests = testGroup "Scene"
  [ testCase "runs for the intro, one slot for the first half, one slot per path for the second, then a hold" $
      assertEqual "duration" (introSecs + 3 * pathSecs + holdSecs) (duration anim)
  , testCase "opens with no links drawn, only the diagram's furniture" $ do
      assertEqual "paths" 0 (count "path" 0)
      assertBool "labels are there from the start" (count "text" 0 > 0)
  , testCase "the first half draws all its links together" $ do
      assertEqual "mid-slot" 3 (count "path" (introSecs + pathSecs / 2))
      assertEqual "end of slot" 3 (count "path" (halfway - 0.01))
  , testCase "no second-half link is drawn until the first half is complete" $
      mapM_ (\t -> assertBool ("a pink link at t=" ++ show t) (not (drawn "#b4235a" t)))
        [0, 0.5, introSecs, introSecs + 0.1, introSecs + pathSecs / 2, halfway - 0.01]
  , testCase "the second half then starts, with the first half still on screen" $ do
      assertBool "pink appears" (drawn "#b4235a" (halfway + 0.1))
      assertEqual "3 blue + path 0's 2 pink" 5 (count "path" (halfway + pathSecs / 2))
  , testCase "the second half goes path by path" $
      assertEqual "3 blue + all 3 pink" 6 (count "path" (halfway + pathSecs * 1.5))
  , testCase "ends with every link drawn and nothing lost" $ do
      let end = duration anim
      assertEqual "paths" 6 (count "path" end)
      assertBool "node and annotation rects survive" (count "rect" end >= 6 + 1)
  , testCase "a river-shaped layout, with no degree paths, gets one slot per column, left to right" $ do
      let l = Layout 1000 800
            [ plain "a" 0 100, plain "b" 1 300, plain "c" 2 500, plain "d" 3 700 ]
            [ stream "a" "b" 115 300, stream "b" "c" 315 500, stream "c" "d" 515 700 ]
            []
          river = scene l
          countAt t = length [() | rest <- tails (renderSvg Nothing Nothing (frameAt t river)), "<path" `isPrefixOf` rest]
      assertEqual "duration" (introSecs + 3 * pathSecs + holdSecs) (duration river)
      assertEqual "first column drawing" 1 (countAt (introSecs + pathSecs / 2))
      assertEqual "second column drawing, first kept" 2 (countAt (introSecs + pathSecs * 1.5))
      assertEqual "third" 3 (countAt (introSecs + pathSecs * 2.5))
      assertEqual "end" 3 (countAt (duration river))
  , testCase "a long layout speeds up its columns so the whole drawing stays within 14 seconds" $ do
      let cols = 12
          ns = [plain (T.pack ("n" ++ show i)) i (fromIntegral i * 50) | i <- [0 .. cols]]
          ks = [stream (T.pack ("n" ++ show i)) (T.pack ("n" ++ show (i + 1))) (fromIntegral i * 50 + 15) (fromIntegral i * 50 + 50) | i <- [0 .. cols - 1]]
          long = scene (Layout 1000 800 ns ks [])
      assertBool ("duration " ++ show (duration long)) (abs (duration long - (introSecs + 14 + holdSecs)) < 1e-6)
  , testCase "a node with no label text puts no empty text on the page" $ do
      let l = Layout 100 100 [Node "n" "" "" False "#2563eb" 0 10 25 10 60 1] [] []
          svg = renderSvg Nothing Nothing (frameAt 0 (scene l))
      assertEqual "text elements" 0 (length [() | rest <- tails svg, "<text" `isPrefixOf` rest])
  , testCase "a pale node is drawn pale" $ do
      let l = Layout 100 100 [Node "n" "" "" False "#2563eb" 0 10 25 10 60 0.35] [] []
          svg = renderSvg Nothing Nothing (frameAt 0 (scene l))
      assertBool ("no 0.35 fill-opacity in: " ++ take 600 svg) ("0.35" `isInfixOf` svg)
  , testCase "bold annotation text is drawn heavier than regular text" $ do
      let at b = Layout 100 100 [] [] [AnnText 10 50 "Title" 24 b "#1d2733" "start"]
          svg b = renderSvg Nothing Nothing (frameAt 0 (scene (at b)))
      let count needle s = length [() | rest <- tails s, needle `isPrefixOf` rest]
      assertBool "bold has an outline the regular text lacks" (count "stroke" (svg True) > count "stroke" (svg False))
  , testCase "a layout with no links still animates" $
      assertEqual "duration" (introSecs + holdSecs) (duration (scene (Layout 100 100 [] [] [])))
  , testCase "a layout with only first-half links gets just the first slot" $ do
      let l = layout3 { layoutLinks = take 3 (layoutLinks layout3) }
      assertEqual "duration" (introSecs + pathSecs + holdSecs) (duration (scene l))
  , testCase "the final frame uses the layout's colours: backdrop, link and node fills" $ do
      let svg = frameSvg (duration anim)
          has c = map toLower c `isInfixOf` map toLower svg
      assertBool ("link colour missing; frame began: " ++ take 700 svg) (has "#b4235a")
      assertBool "node colour missing" (has "#2563eb")
      assertBool "backdrop colour missing" (has "#fbf9f4")
  , testCase "page text such as headings has no halo: it may sit on a dark bar" $ do
      let l = Layout 100 100 [] [] [AnnText 10 10 "HEADING" 11 True "#ffffff" "start"]
          svg = renderSvg Nothing Nothing (frameAt (duration (scene l)) (scene l))
      assertBool "no halo" (not ("stroke=\"#FBF9F4\"" `isInfixOf` svg))
      assertBool "text is there" ("HEADING" `isInfixOf` svg)
  , testCase "labels are sans-serif and carry a backdrop-coloured halo so they stay legible over the bands" $ do
      let svg = frameSvg (duration anim)
          has c = map toLower c `isInfixOf` map toLower svg
      assertBool ("font family missing; frame was: " ++ take 1500 svg) (has "dejavu sans")
      assertBool "halo missing" (has "stroke=\"#fbf9f4\"")
  ]
