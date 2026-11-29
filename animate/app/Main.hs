module Main (main) where

import qualified Data.ByteString.Lazy as BL
import System.Environment (getEnv)
import System.Exit (die)

import Reanimate (reanimate)

import Animate.Layout (decodeLayout)
import Animate.Scene (scene)

-- | The layout JSON comes from the environment because reanimate parses the command line itself:
--
-- > viz DATA foothill.pesc.xml ucsc.pesc.xml layout.json
-- > ANIMATE_LAYOUT=layout.json animate render --raster rsvg --format mp4 --fps 30 -o sankey.mp4
main :: IO ()
main = do
  path <- getEnv "ANIMATE_LAYOUT"
  json <- BL.readFile path
  either (die . (("cannot read " ++ path ++ ": ") ++)) (reanimate . scene) (decodeLayout json)
