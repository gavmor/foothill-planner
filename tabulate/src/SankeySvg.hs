-- | Draw a laid-out Sankey diagram ("Sankey") as SVG: links as stroked cubic curves, nodes as rects, and
-- two text lines per node. The SVG is built with the @xml@ package; rasterise it with rsvg-convert.
module SankeySvg
  ( Style (..)
  , Label (..)
  , Color (..)
  , Annotation (..)
  , renderSankey
  , colourHex
  ) where

import Text.XML.Light

import Sankey
import SvgKit

-- | Red, green, blue (0-255) and opacity (0-1).
data Color = Color Int Int Int Double deriving (Eq, Show)

data Label = Label
  { lbTitle :: String
  , lbSub   :: String
  , lbFlag  :: Bool    -- append a flag mark to the title
  } deriving (Eq, Show)

-- | Free-standing page furniture: titles, legends, notes.
data Annotation
  = AText Double Double String Double Bool String String   -- x, y, text, font size, bold, colour, anchor (start/middle/end)
  | ARect Double Double Double Double Color                 -- x, y, width, height, fill
  deriving (Eq, Show)

data Style = Style
  { stWidth, stHeight :: Double
  , stNodeFill :: String -> Color
  , stLinkFill :: PLink -> Color
  , stLabel    :: String -> Label
  , stAnnotations :: [Annotation]
  }

-- | A complete SVG document.
renderSankey :: Style -> Placed -> String
renderSankey st placed = ppTopElement root
  where
    root = el "svg"
      [ ("xmlns", "http://www.w3.org/2000/svg")
      , ("viewBox", unwords ["0", "0", num (stWidth st), num (stHeight st)])
      , ("width", num (stWidth st)), ("height", num (stHeight st))
      , ("font-family", "DejaVu Sans, Helvetica, Arial, sans-serif") ]
      [ group (map linkPath (pdLinks placed)), group (map nodeRect (pdNodes placed)), group (concatMap nodeLabel (pdNodes placed))
      , group (map annotation (stAnnotations st)) ]

    annotation (AText x y s size bold color anchor) =
      txt ([("x", num x), ("y", num y), ("font-size", num size), ("fill", color), ("text-anchor", anchor)]
             ++ [("font-weight", "bold") | bold]) s
    annotation (ARect x y w h (Color r g b a)) =
      el "rect" [("x", num x), ("y", num y), ("width", num w), ("height", num h), ("rx", "3"), ("fill", hex r g b), ("fill-opacity", num a)] []

    layers = map pnLayer (pdNodes placed)
    firstLayer = minimum layers
    lastLayer = maximum layers

    linkPath l =
      let xm = (plX0 l + plX1 l) / 2
          Color r g b a = stLinkFill st l
      in el "path"
           [ ("d", unwords ["M", num (plX0 l), num (plY0 l), "C", num xm, num (plY0 l), num xm, num (plY1 l), num (plX1 l), num (plY1 l)])
           , ("fill", "none"), ("stroke", hex r g b), ("stroke-opacity", num a), ("stroke-width", num (plWidth l)) ] []

    nodeRect n =
      let Color r g b a = stNodeFill st (pnId n)
      in el "rect"
           [ ("x", num (pnX0 n)), ("y", num (pnY0 n)), ("width", num (pnX1 n - pnX0 n)), ("height", num (max 2 (pnY1 n - pnY0 n)))
           , ("rx", "2"), ("fill", hex r g b), ("fill-opacity", num a) ] []

    nodeLabel n =
      let lb = stLabel st (pnId n)
          mid = (pnY0 n + pnY1 n) / 2
          (x, anchor)
            | pnLayer n == firstLayer && firstLayer /= lastLayer = (pnX0 n - 8, "end")
            | pnLayer n == lastLayer = (pnX1 n + 8, "start")
            | otherwise = ((pnX0 n + pnX1 n) / 2, "middle")
          halo = [("paint-order", "stroke"), ("stroke", "#fbf9f4"), ("stroke-width", "4"), ("stroke-linejoin", "round")]
          common y = [("x", num x), ("y", num y), ("text-anchor", anchor)]
      in [ txt (common (mid - 2) ++ [("font-size", "11"), ("font-weight", "bold"), ("fill", "#1d2733")] ++ halo)
               (lbTitle lb ++ if lbFlag lb then "  \9873" else "")
         , txt (common (mid + 10) ++ [("font-size", "9"), ("fill", "#5b6673")] ++ halo) (lbSub lb) ]

-- | "#rrggbb"; the opacity is not part of it.
colourHex :: Color -> String
colourHex (Color r g b _) = hex r g b
