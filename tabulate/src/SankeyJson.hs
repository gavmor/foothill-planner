{-# LANGUAGE OverloadedStrings #-}
-- | The laid-out Sankey as JSON, for renderers that are not this package (the animation reads it).
-- Geometry is exactly what "Sankey" computed; colours are hex strings, opacity is its own field.
module SankeyJson (sankeyJson) where

import Data.Aeson (Value, object, (.=))

import Sankey
import SankeySvg

sankeyJson :: Style -> Placed -> Value
sankeyJson st placed = object
  [ "width" .= stWidth st
  , "height" .= stHeight st
  , "nodes" .= map node (pdNodes placed)
  , "links" .= map link (pdLinks placed)
  , "annotations" .= map annotation (stAnnotations st) ]
  where
    node n =
      let Label title sub flag = stLabel st (pnId n)
      in object
        [ "id" .= pnId n, "layer" .= pnLayer n, "value" .= pnValue n
        , "x0" .= pnX0 n, "x1" .= pnX1 n, "y0" .= pnY0 n, "y1" .= pnY1 n
        , "title" .= title, "sub" .= sub, "flag" .= flag
        , "fill" .= colourHex (stNodeFill st (pnId n))
        , "opacity" .= (let Color _ _ _ a = stNodeFill st (pnId n) in a) ]
    link l =
      let c@(Color _ _ _ a) = stLinkFill st l
      in object
        [ "source" .= plSource l, "target" .= plTarget l, "value" .= plValue l, "width" .= plWidth l
        , "x0" .= plX0 l, "y0" .= plY0 l, "x1" .= plX1 l, "y1" .= plY1 l
        , "fill" .= colourHex c, "opacity" .= a ]
    annotation (AText x y s size bold colour anchor) = object
      [ "kind" .= ("text" :: String), "x" .= x, "y" .= y, "text" .= s, "size" .= size
      , "bold" .= bold, "fill" .= colour, "anchor" .= anchor ]
    annotation (ARect x y w h c@(Color _ _ _ a)) = object
      [ "kind" .= ("rect" :: String), "x" .= x, "y" .= y, "w" .= w, "h" .= h
      , "fill" .= colourHex c, "opacity" .= a ]
