{-# LANGUAGE OverloadedStrings #-}
-- | The Sankey as an animation: the nodes and labels fade in, then the links are drawn on a slot at a time,
-- left to right, so one watches where a Winter course can lead.
--
-- reanimate's canvas is 16 x 9 with the origin at the centre and y pointing up; layout coordinates are
-- pixels with the origin at the top left and y pointing down. 'Canvas' is the one place that converts.
module Animate.Scene
  ( scene
  , introSecs
  , pathSecs
  , holdSecs
  ) where

import Codec.Picture (PixelRGBA8 (..))
import Control.Lens ((&), (.~))
import Data.List (nub, sort)
import qualified Data.Map.Strict as M
import Numeric (readHex)
import Data.Text (Text)
import qualified Data.Text as T
import Graphics.SvgTree (TextAnchor (..), fontFamily, textAnchor)
import Reanimate hiding (scene)

import Animate.Layout

introSecs, pathSecs, holdSecs :: Double
introSecs = 1
pathSecs = 2
holdSecs = 2

-- | Layout pixels to reanimate units.
data Canvas = Canvas { cx :: Double -> Double, cy :: Double -> Double, cs :: Double }

canvasFor :: Layout -> Canvas
canvasFor l = Canvas (\px -> (px - layoutWidth l / 2) * s) (\py -> (layoutHeight l / 2 - py) * s) s
  where s = min (16 / layoutWidth l) (9 / layoutHeight l)

-- | Intro, then one slot for everything leaving the first column, then one slot per degree path for the
-- links that reach it, then a hold. A slot starts only when the one before it is finished, so the second
-- half of the diagram never moves before the first half is complete.
scene :: Layout -> Animation
scene l = pauseAtEnd holdSecs (foldl seqA intro (zipWith drawSlot [0 :: Int ..] slots))
  where
    layerOf = M.fromList [(nodeId n, nodeLayer n) | n <- layoutNodes l]
    sourceLayer k = M.lookup (linkSource k) layerOf
    columns = sort (nub [ly | k <- layoutLinks l, Just ly <- [sourceLayer k]])
    -- one slot per column the links leave, left to right; within a column, one slot per degree path
    -- when the links reach one, and one slot for the rest
    slots = concatMap inColumn columns
    inColumn ly =
      let ks = [k | k <- layoutLinks l, sourceLayer k == Just ly]
          paths = nub [p | k <- ks, Just p <- [pathOfLink k]]
      in filter (not . null) ([[k | k <- ks, pathOfLink k == Nothing]] ++ [[k | k <- ks, pathOfLink k == Just p] | p <- paths])
    intro = mkAnimation introSecs (\t -> frame l t [])
    -- each slot takes pathSecs, but a long layout speeds up so the drawing as a whole stays within 14 seconds
    slotSecs = min pathSecs (14 / fromIntegral (max 1 (length slots)))
    drawSlot i group = mkAnimation slotSecs $ \t ->
      frame l 1 ([(k, 1) | k <- concat (take i slots)] ++ [(k, smooth t) | k <- group])

smooth :: Double -> Double
smooth t = t * t * (3 - 2 * t)

-- | One frame: backdrop, links (each drawn to a fraction), then nodes, labels and annotations.
frame :: Layout -> Double -> [(Link, Double)] -> SVG
frame l fade drawn = mkGroup
  [ withStrokeWidth 0 (withFillColorPixel (colour "#fbf9f4") (mkRect 16 9))
  , mkGroup [linkTree c k portion | (k, portion) <- drawn]
  , withGroupOpacity fade (mkGroup (map (nodeTree c) (layoutNodes l)))
  , withGroupOpacity fade (mkGroup (concatMap (labelTrees c l) (layoutNodes l)))
  , mkGroup (map (annotationTree c) (layoutAnnotations l)) ]
  where c = canvasFor l

linkTree :: Canvas -> Link -> Double -> SVG
linkTree c k portion = partialSvg portion $
  withFillOpacity 0 $ withStrokeOpacity (linkOpacity k) $ withStrokeWidth (linkWidth k * cs c) $
  withStrokeColorPixel (colour (linkFill k)) $
  mkPathString ("M " ++ pt x0 y0 ++ " C " ++ pt xm y0 ++ ", " ++ pt xm y1 ++ ", " ++ pt x1 y1)
  where
    x0 = cx c (linkX0 k); y0 = cy c (linkY0 k); x1 = cx c (linkX1 k); y1 = cy c (linkY1 k)
    xm = (x0 + x1) / 2
    pt x y = show x ++ " " ++ show y

nodeTree :: Canvas -> Node -> SVG
nodeTree c n = translate ((x0 + x1) / 2) ((y0 + y1) / 2) $ withFillOpacity (nodeOpacity n) $ withFillColorPixel (colour (nodeFill n)) $ mkRect (x1 - x0) (y0 - y1)
  where x0 = cx c (nodeX0 n); x1 = cx c (nodeX1 n); y0 = cy c (nodeY0 n); y1 = cy c (nodeY1 n)

-- | Title and subtitle beside the node: left of the first column, right of the last, centred in between.
labelTrees :: Canvas -> Layout -> Node -> [SVG]
labelTrees c l n =
  [ textAt True False c anchor px y size fill s
  | (y, size, fill, s) <- [ (mid - 2, 11, "#1d2733", nodeTitle n <> if nodeFlag n then " ⚑" else "")
                          , (mid + 11, 9, "#5b6673", nodeSub n) ]
  , not (T.null s) ]
  where
    layers = map nodeLayer (layoutNodes l)
    mid = (nodeY0 n + nodeY1 n) / 2
    (anchor, px)
      | nodeLayer n == minimum layers = (TextAnchorEnd, nodeX0 n - 8)
      | nodeLayer n == maximum layers = (TextAnchorStart, nodeX1 n + 8)
      | otherwise = (TextAnchorMiddle, (nodeX0 n + nodeX1 n) / 2)

annotationTree :: Canvas -> Annotation -> SVG
annotationTree c (AnnText x y s size bold fill anchor) = textAt False bold c (anchorOf anchor) x y size fill s
annotationTree c (AnnRect x y w h fill opacity) =
  translate (cx c (x + w / 2)) (cy c (y + h / 2)) $
    withFillOpacity opacity $ withFillColorPixel (colour fill) $ mkRect (w * cs c) (h * cs c)

anchorOf :: Text -> TextAnchor
anchorOf a = case a of
  "end" -> TextAnchorEnd
  "middle" -> TextAnchorMiddle
  _ -> TextAnchorStart

-- | Text with its baseline at pixel (x, y) and the given pixel font size; mkText is 2 units tall, centred.
-- Node labels are haloed (they sit over bands); page text is not (it may sit on a dark bar).
textAt :: Bool -> Bool -> Canvas -> TextAnchor -> Double -> Double -> Double -> Text -> Text -> SVG
textAt haloed bold c anchor x y size fill t =
  translate (cx c x) (cy c y) $ scale (size * cs c / 2) $ mkGroup ([halo | haloed] ++ [glyphs])
  where
    plain = mkText t & textAnchor .~ pure anchor & fontFamily .~ pure ["DejaVu Sans"]
    -- reanimate has no font weight, so bold is a hairline outline in the text colour
    glyphs = (if bold then withStrokeColorPixel (colour fill) . withStrokeWidth (0.9 / size) else id) (withFillColorPixel (colour fill) plain)
    -- A backdrop-coloured outline 4 px wide, drawn under the glyphs. Stroke widths scale with the text.
    halo = withStrokeColorPixel (colour "#fbf9f4") $ withStrokeWidth (8 / size) $ withFillColorPixel (colour "#fbf9f4") plain

-- | "#rrggbb" as an opaque pixel. reanimate's own string colours are names only: it silently turns anything
-- else into a default blue, so hex strings must not reach it. Malformed input is black, not a crash.
colour :: Text -> PixelRGBA8
colour t = case T.unpack t of
  '#' : [r1, r2, g1, g2, b1, b2] | Just r <- byte r1 r2, Just g <- byte g1 g2, Just b <- byte b1 b2 -> PixelRGBA8 r g b 255
  _ -> PixelRGBA8 0 0 0 255
  where
    byte a b = case readHex [a, b] of
      [(v, "")] -> Just v
      _ -> Nothing
