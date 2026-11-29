module Main (main) where

import Data.Aeson (encode)
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as M
import Data.List (isSuffixOf)
import Data.Maybe (fromMaybe)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Raster (rasterise)

import PlanReport (loadWorld)
import Sankey
import SankeyPlan
import SankeyJson (sankeyJson)
import SankeySvg

usage :: String
usage = "usage: viz DATA_DIR FOOTHILL.pesc.xml UCSC.pesc.xml OUT.svg|OUT.png|OUT.pdf\n"
     ++ "  Draws the Winter -> path -> Spring Sankey for the theatre and engineering plans.\n"
     ++ "  PNG and PDF are made from the SVG with rsvg-convert."

pageW, pageH :: Double
pageW = 1056
pageH = 816

ink, muted :: String
ink = "#1d2733"
muted = "#5b6673"

-- | Dark and light shades of pink (theatre) and blue (engineering): audit as is, then if UCSC counts.
pathColours :: [Color]
pathColours = [Color 180 35 90 0.55, Color 229 138 174 0.55, Color 37 99 235 0.55, Color 126 168 245 0.55]

kindColour :: Kind -> Color
kindColour k = case k of
  KMath -> Color 37 99 235 1
  KWrite -> Color 217 119 6 1
  KTheatre -> Color 180 35 90 1
  KScience -> Color 21 128 61 1
  KPath -> Color 70 86 107 1
  KOther -> Color 107 114 128 1

main :: IO ()
main = do
  args <- getArgs
  case args of
    [dataDir, foothill, ucsc, out] -> run dataDir foothill ucsc out
    _ -> hPutStrLn stderr usage >> exitFailure

run :: FilePath -> FilePath -> FilePath -> FilePath -> IO ()
run dataDir foothill ucsc out = do
  w <- loadWorld dataDir foothill ucsc
         [("Winter 2027", dataDir ++ "/schedule-2027W.json"), ("Spring 2027", dataDir ++ "/schedule-2027S.json")]
  plans <- programPlans w dataDir [("theatre", "Theatre AA-T"), ("engineering", "Engineering AS")]
  let g = pathGraph plans
      extent = (310, 150, 900, 640)
  placed <- either (\e -> hPutStrLn stderr ("layout: " ++ e) >> exitFailure) pure (layout (defaultParams extent) (pgNodes g) (pgLinks g))
  let pathIndex l = case [read (drop 2 i) :: Int | i <- [plTarget l], take 2 i == "P:"] of
        n : _ -> Just n
        [] -> Nothing
      st = Style
        { stWidth = pageW, stHeight = pageH
        , stNodeFill = \i -> kindColour (fromMaybe KOther (M.lookup i (pgKinds g)))
        , stLinkFill = \l -> maybe (faded (kindColour (fromMaybe KOther (M.lookup (plSource l) (pgKinds g))))) (\n -> pathColours !! (n `mod` length pathColours)) (pathIndex l)
        , stLabel = \i -> fromMaybe (Label i "" False) (M.lookup i (pgLabels g))
        , stAnnotations = furniture }
      svg = renderSankey st placed
      svgPath = if ".svg" `isSuffixOf` out then out else out ++ ".svg"
  if ".json" `isSuffixOf` out
    then BL.writeFile out (encode (sankeyJson st placed)) >> putStrLn ("wrote " ++ out)
    else rasterise out svgPath svg

-- | Title, legend, column headings and notes around the diagram.
furniture :: [Annotation]
furniture =
  [ AText 28 40 "Two quarters, four paths" 24 True ink "start"
  , AText 28 60 "Band width = units. Left to right: Winter courses, the Spring courses a plan takes with them (pale bands), and the degree path each Spring course serves." 11.5 False muted "start"
  , AText 28 76 "Winter 2027 (Jan 4 – Mar 26), Spring 2027 (Apr 5 – Jun 25), 12-unit cap per quarter." 11.5 False muted "start" ]
  ++ concat [ [ARect x 92 22 9 c, AText (x + 28) 100 t 10.5 False ink "start"]
            | (x, c, t) <- [ (28, pathColours !! 0, "Theatre AA-T · audit as is"), (232, pathColours !! 1, "Theatre AA-T · if UCSC counts")
                           , (460, pathColours !! 2, "Engineering AS · audit as is"), (692, pathColours !! 3, "Engineering AS · if UCSC counts") ] ]
  ++ [ AText 1028 76 "⚑ placement check needed" 10 True "#8a5a00" "end"
     , ARect 28 118 1000 22 (Color 29 39 51 1)
     , AText 40 133 "WINTER 2027: register for one of these" 11 True "#ffffff" "start"
     , AText 597 133 "SPRING 2027: what it opens" 11 True "#ffffff" "middle"
     , AText 1016 133 "DEGREE PATH: depends on Foothill's UCSC ruling" 11 True "#ffffff" "end"
     , AText 28 672 "Read it left to right. MATH 48C feeds all four paths, so register for it first. The dark bands need nothing from UCSC; the light bands assume Foothill accepts" 10 False ink "start"
     , AText 28 686 "Kresge 80A as ENGL 1A and WRIT 2 as ENGL 1C, which its own equivalency table lists but has not evaluated for you." 10 False ink "start"
     , AText 28 706 "Caveats: seats are from Foothill's schedule page, Nov 27; MATH 48C is the only Winter section. Reading ENGL 1A/1C as today's C1000/C1001 is my inference." 10 False muted "start"
     , AText 28 722 "Course ranking uses guessed weights. Courses missing from the equivalency table (THEA 20, ASTR 16, EART 7 ...) are unreviewed, not rejected, and are assumed not to count." 10 False muted "start"
     , AText 28 790 "Sources: Foothill audit (Oct 24, 2026), UCSC transcript, Foothill schedule 2027W/2027S, Foothill TES (saved Nov 27, 2026). Layout and SVG in Haskell (Sankey, SankeySvg)." 8.5 False "#7a8591" "start" ]

-- | Winter-to-Spring bands take their Winter course's colour, paler than the degree paths so the paths stand out.
faded :: Color -> Color
faded (Color r g b _) = Color r g b 0.35
