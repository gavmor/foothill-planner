module Main (main) where

import Data.Aeson (encode)
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as M
import Data.Char (toUpper)
import Data.List (isSuffixOf, nub)
import Data.Maybe (fromMaybe)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Raster (rasterise)

import PlanReport (World (..), horizonTermsFor, loadWorld)
import Planner (Pick (..), Plan (..))
import Programs (resolvePrograms)
import Requirements (Assumption (..), Prefs (..))
import Sankey
import SankeyPlan
import SankeyJson (sankeyJson)
import SankeySvg
import Schedule (Offering (..), Section (..), TimePattern (..), sectionTime)

usage :: String
usage = "usage: viz DATA_DIR FOOTHILL.pesc.xml UCSC.pesc.xml OUT.svg|OUT.png|OUT.pdf [--program SLUG]...\n"
     ++ "  Draws the first-quarter -> path -> second-quarter Sankey for every programme planned.\n"
     ++ "  With no --program, every programme under DATA_DIR/programs/ plus the audit's own major.\n"
     ++ "  PNG and PDF are made from the SVG with rsvg-convert."

pageW, pageH :: Double
pageW = 1056
pageH = 816

ink, muted :: String
ink = "#1d2733"
muted = "#5b6673"

-- | One colour per path, cycled. The diagram does not know which majors these are.
pathColours :: [Color]
pathColours =
  [ Color 180 35 90 0.55, Color 229 138 174 0.55, Color 37 99 235 0.55, Color 126 168 245 0.55
  , Color 31 122 94 0.55, Color 122 190 170 0.55, Color 126 66 150 0.55, Color 184 150 206 0.55 ]

-- | Colour by what a course is doing in the plan (the group of the slot it fills), not by subject.
kindColour :: Kind -> Color
kindColour k = case k of
  KMath -> Color 37 99 235 1
  KWrite -> Color 217 119 6 1
  KMajor -> Color 180 35 90 1
  KGe -> Color 21 128 61 1
  KGrowth -> Color 147 112 36 1
  KPath -> Color 70 86 107 1
  KOther -> Color 107 114 128 1

main :: IO ()
main = do
  args0 <- getArgs
  let (named, rest) = pick args0
  case rest of
    [dataDir, foothill, ucsc, out] -> run named dataDir foothill ucsc out
    _ -> hPutStrLn stderr usage >> exitFailure
  where
    pick ("--program" : p : more) = let (ps, r) = pick more in (p : ps, r)
    pick (a : more) = let (ps, r) = pick more in (ps, a : r)
    pick [] = ([], [])

run :: [String] -> FilePath -> FilePath -> FilePath -> FilePath -> IO ()
run named dataDir foothill ucsc out = do
  progs <- resolvePrograms dataDir named >>= either (\e -> hPutStrLn stderr e >> exitFailure) pure
  terms <- horizonTermsFor 2 dataDir
  w <- loadWorld foothill ucsc terms
  plans <- programPlans w dataDir progs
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
        , stAnnotations = furniture w plans }
      svg = renderSankey st placed
      svgPath = if ".svg" `isSuffixOf` out then out else out ++ ".svg"
  if ".json" `isSuffixOf` out
    then BL.writeFile out (encode (sankeyJson st placed)) >> putStrLn ("wrote " ++ out)
    else rasterise out svgPath svg

-- | Title, legend, column headings and notes around the diagram. Everything here is read off the
-- world and the plans: no course, programme, date or count is written down in this file.
furniture :: World -> [PathPlan] -> [Annotation]
furniture w plans =
  [ AText 28 40 (plural (length (wTermNames w)) "quarter" ++ ", " ++ plural (length plans) "path") 24 True ink "start"
  , AText 28 60 "Band width = units. Left to right: the first quarter's courses, the second-quarter courses a plan takes with them (pale bands), and the degree path each one serves." 11.5 False muted "start"
  , AText 28 76 (termLine ++ unitCap) 11.5 False muted "start" ]
  ++ legend
  ++ [ AText 1028 76 "⚑ check it yourself before you register" 10 True "#8a5a00" "end"
     , ARect 28 118 1000 22 (Color 29 39 51 1)
     , AText 40 133 (map toUpper first' ++ ": register for one of these") 11 True "#ffffff" "start"
     , AText 597 133 (map toUpper second' ++ ": what it opens") 11 True "#ffffff" "middle"
     , AText 1016 133 "DEGREE PATH: depends on Foothill's UCSC ruling" 11 True "#ffffff" "end" ]
  ++ [ AText 28 (672 + 14 * fromIntegral i) t 10 False ink "start" | (i, t) <- zip [0 :: Int ..] body ]
  ++ [ AText 28 (706 + 16 * fromIntegral i) t 10 False muted "start" | (i, t) <- zip [0 :: Int ..] caveats ]
  ++ [ AText 28 790 ("Sources: this student's Degree Works audit and PESC transcripts, and the bundled Foothill schedule snapshots for "
                     ++ commas (wTermNames w) ++ ". Layout and SVG in Haskell (Sankey, SankeySvg).") 8.5 False "#7a8591" "start" ]
  where
    (first', second') = case wTermNames w of
      a : b : _ -> (a, b)
      [a] -> (a, a)
      [] -> ("", "")
    plural n word = show n ++ " " ++ word ++ (if n == 1 then "" else "s")
    termLine = commas [n ++ " (" ++ datesOf i ++ ")" | (i, n) <- zip [0 :: Int ..] (wTermNames w)] ++ ". "
    unitCap = show (round (pMaxUnits (wPrefs w)) :: Int) ++ "-unit cap per quarter."
    datesOf i = case [secDates s | offs <- take 1 (drop i (wOfferings w)), o <- offs, s <- ofSections o, fst (secDates s) > 0] of
      [] -> "dates not published"
      ds -> showDate (minimum (map fst ds)) ++ " - " ++ showDate (maximum (map snd ds))
    showDate n = let (y, md) = n `divMod` 10000
                     (m, d) = md `divMod` 100
                 in show m ++ "/" ++ show d ++ "/" ++ show y
    -- the course every path takes: derived from the plans, never named here
    common = [c | p0 <- take 1 plans, c <- firstTerm p0, all (\p -> c `elem` firstTerm p) plans]
    firstTerm p = nub [ofId (pkOffer k) | k <- plPicks (ppPlan p), pkTerm k == 0]
    body =
      [ "Read it left to right." ++ (if null common then "" else " " ++ commas common ++ " " ++ verb (length common) ++ " in every path, so register for " ++ (if length common == 1 then "it" else "them") ++ " first.")
      , if null (wAssumptions w) then "No outside credit is assumed: every band is what the audit already shows."
        else "The pale bands assume Foothill accepts " ++ commas [asUcsc a ++ " as " ++ unwords (asEquivalent a) | a <- wAssumptions w]
             ++ ", which its own equivalency table lists but has not evaluated for you." ]
    verb 1 = "is"
    verb _ = "are"
    caveats =
      [ "Seats and times are whatever the bundled schedule snapshots say; check them against the registration system before you register."
      , if tbaCount == 0 then "Every section in this plan publishes a meeting time, so its time conflicts are checked."
        else show tbaCount ++ " of the " ++ show (length picks) ++ " sections in these plans publish no meeting time (TBA), so conflicts with them could NOT be checked."
      , "Course ranking uses the weights in preferences.toml, which are guesses." ]
    picks = [pkSection k | p <- plans, k <- plPicks (ppPlan p)]
    tbaCount = length [() | s <- picks, sectionTime s == TimeUnknown]
    -- one legend band per path, spread across the page
    legend = concat
      [ [ARect x 92 22 9 (pathColours !! (i `mod` length pathColours)), AText (x + 28) 100 (ppName p ++ " · " ++ ppSub p) 10.5 False ink "start"]
      | (i, p) <- zip [0 ..] plans
      , let x = 28 + fromIntegral i * (1000 / fromIntegral (max 1 (length plans))) ]

commas :: [String] -> String
commas [] = ""
commas [x] = x
commas [x, y] = x ++ " and " ++ y
commas (x : xs) = x ++ ", " ++ commas xs

-- | Bands between the quarters take their first-quarter course's colour, paler than the degree
-- paths so the paths stand out.
faded :: Color -> Color
faded (Color r g b _) = Color r g b 0.35
