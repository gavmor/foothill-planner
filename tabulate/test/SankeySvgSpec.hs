module SankeySvgSpec (sankeySvgTests) where

import Data.List (isInfixOf)
import Data.Maybe (mapMaybe)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Text.Read (readMaybe)
import Text.XML.Light

import Sankey
import SankeySvg

nodes3 :: [SNode]
nodes3 = [SNode "a" 0 0, SNode "b" 0 1, SNode "m" 1 0, SNode "c" 2 0]

links3 :: [SLink]
links3 = [SLink "a" "m" 3, SLink "b" "m" 2, SLink "m" "c" 4]

style :: Style
style = Style
  { stWidth = 500, stHeight = 220
  , stNodeFill = \i -> if i == "a" then Color 255 0 0 1 else Color 10 20 30 1
  , stLinkFill = \l -> if plSource l == "a" then Color 0 0 255 0.55 else Color 0 128 0 0.55
  , stLabel = \i -> Label (if i == "a" then "ENGL & WRIT" else "node " ++ i) ("sub " ++ i) (i == "b")
  , stAnnotations = [] }

placed3 :: IO Placed
placed3 = either (assertFailure . ("layout: " ++)) pure (layout (defaultParams (150, 10, 350, 210)) nodes3 links3)

rendered :: IO Element
rendered = do
  txt <- renderSankey style <$> placed3
  maybe (assertFailure ("not well-formed XML:\n" ++ txt)) pure (parseXMLDoc txt)

named :: String -> Element -> [Element]
named n = filterElementsName ((== n) . qName)

attr :: String -> Element -> Maybe String
attr k = findAttrBy ((== k) . qName)

sankeySvgTests :: TestTree
sankeySvgTests = testGroup "Sankey SVG"
  [ testCase "well-formed, sized to the style" $ do
      e <- rendered
      assertEqual "root" "svg" (qName (elName e))
      assertEqual "viewBox" (Just "0 0 500 220") (attr "viewBox" e)
  , testCase "one rect per node, one path per link, two text lines per node" $ do
      e <- rendered
      assertEqual "rects" 4 (length (named "rect" e))
      assertEqual "paths" 3 (length (named "path" e))
      assertEqual "texts" 8 (length (named "text" e))
  , testCase "each link is stroked as wide as its flow, with the style's colour and opacity" $ do
      e <- rendered
      placed <- placed3
      let ps = named "path" e
          widths = mapMaybe (\p -> attr "stroke-width" p >>= readMaybe) ps :: [Double]
      assertEqual "count" 3 (length widths)
      assertBool ("widths " ++ show widths) (and (zipWith (\w l -> abs (w - plWidth l) < 1e-3) widths (pdLinks placed)))
      assertBool "no fill on links" (all ((== Just "none") . attr "fill") ps)
      assertEqual "colours" [Just "#0000ff", Just "#008000", Just "#008000"] (map (attr "stroke") ps)
      assertEqual "opacity" [Just "0.55", Just "0.55", Just "0.55"] (map (attr "stroke-opacity") ps)
  , testCase "node colours come from the style" $ do
      e <- rendered
      assertEqual "fills" [Just "#ff0000", Just "#0a141e", Just "#0a141e", Just "#0a141e"] (map (attr "fill") (named "rect" e))
  , testCase "label text is escaped and survives a round trip" $ do
      e <- rendered
      assertBool ("ampersand kept: " ++ show (map strContent (named "text" e))) (any (("ENGL & WRIT" `isInfixOf`) . strContent) (named "text" e))
  , testCase "flagged nodes carry the flag mark, others do not" $ do
      e <- rendered
      let flagged = [t | t <- named "text" e, "\9873" `isInfixOf` strContent t]
      assertEqual "one flag" 1 (length flagged)
      assertBool "on node b" ("node b" `isInfixOf` strContent (head flagged))
  , testCase "annotations (title, legend swatches) are drawn after the diagram" $ do
      placed <- placed3
      let ann = [ AText 10 24 "Two quarters, four paths" 22 True "#1d2733" "start"
                , ARect 10 40 22 9 (Color 180 35 90 0.75), AText 38 48 "Theatre" 10 False "#1d2733" "start" ]
          txt = renderSankey style { stAnnotations = ann } placed
      e <- maybe (assertFailure txt) pure (parseXMLDoc txt)
      assertEqual "rects: 4 nodes + 1 swatch" 5 (length (named "rect" e))
      assertEqual "texts: 8 labels + 2 annotations" 10 (length (named "text" e))
      assertBool "title text" (any ((== "Two quarters, four paths") . strContent) (named "text" e))
      assertBool "swatch colour" (any ((== Just "#b4235a") . attr "fill") (named "rect" e))
  , testCase "side labels sit outside the diagram, centre labels on it" $ do
      e <- rendered
      let anchors = [ (strContent t, a) | t <- named "text" e, Just a <- [attr "text-anchor" t] ]
      assertEqual "left layer ends at the node" (Just "end") (lookup "ENGL & WRIT" anchors)
      assertEqual "middle layer centred" (Just "middle") (lookup "node m" anchors)
      assertEqual "right layer starts at the node" (Just "start") (lookup "node c" anchors)
  ]
