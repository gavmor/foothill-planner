-- | Small helpers for building SVG with the @xml@ package, shared by the diagrams.
module SvgKit
  ( el
  , group
  , txt
  , hex
  , num
  ) where

import Numeric (showFFloat, showHex)
import Text.XML.Light

el :: String -> [(String, String)] -> [Element] -> Element
el name attrs kids = Element (unqual name) [Attr (unqual k) v | (k, v) <- attrs] (map Elem kids) Nothing

group :: [Element] -> Element
group = el "g" []

txt :: [(String, String)] -> String -> Element
txt attrs s = (el "text" attrs []) { elContent = [Text (CData CDataText s Nothing)] }

-- | "#rrggbb" from red, green and blue (0-255).
hex :: Int -> Int -> Int -> String
hex r g b = '#' : concatMap byte [r, g, b]
  where byte v = let h = showHex (max 0 (min 255 v)) "" in replicate (2 - length h) '0' ++ h

-- | At most three decimals, no trailing zeros: 500 -> "500", 0.55 -> "0.55".
num :: Double -> String
num d = let s = showFFloat (Just 3) d "" in reverse (dropDot (dropWhile (== '0') (reverse s)))
  where dropDot ('.' : r) = r
        dropDot r = r
