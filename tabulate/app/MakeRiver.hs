module Main (main) where

import Data.Aeson (encode)
import qualified Data.ByteString.Lazy as BL
import Data.List (isSuffixOf)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import PlanReport (horizonTerms, loadWorld)
import Programs (ProgramRef (..), auditSlug, resolvePrograms)
import Raster (rasterise)
import River
import Sankey
import SankeyJson (sankeyJson)
import SankeySvg (renderSankey)

usage :: String
usage = "usage: river DATA_DIR FOOTHILL.pesc.xml UCSC.pesc.xml PROGRAM_SLUG [--assume-ucsc] [--from-today] OUT.svg|OUT.png|OUT.pdf|OUT.json\n"
     ++ "  The units still to go, flowing through every quarter to the degree, as a Sankey.\n"
     ++ "  PROGRAM_SLUG is '" ++ auditSlug ++ "' (the major your own degree audit describes) or any program under\n"
     ++ "  DATA_DIR/programs/; `plan DATA_DIR --list` prints them.\n"
     ++ "  --from-today: drop the history and the UCSC columns; start from what you hold now.\n"
     ++ "  --assume-ucsc: the optimistic reading, where Foothill accepts the UCSC courses its equivalency list matches.\n"
     ++ "  OUT.json is the layout the animation reads; PNG and PDF are made from the SVG with rsvg-convert."

main :: IO ()
main = do
  args0 <- getArgs
  let assume = "--assume-ucsc" `elem` args0
      today = "--from-today" `elem` args0
      args = filter (`notElem` ["--assume-ucsc", "--from-today"]) args0
  case args of
    [dataDir, foothill, ucsc, prog, out] -> do
      every <- resolvePrograms dataDir [] >>= either fail pure
      case [(i, p) | (i, p) <- zip [0 ..] every, prSlug p == prog] of
        [] -> hPutStrLn stderr ("unknown program " ++ prog ++ "; known: " ++ unwords (map prSlug every)) >> exitFailure
        (i, p) : _ -> do
          terms <- horizonTerms dataDir
          w <- loadWorld foothill ucsc terms
          r0 <- withPalette i <$> (if assume then buildRiverAccepting else buildRiver) w dataDir p
          let r = if today then fromToday r0 else r0
              (nodes, links) = riverGraph r
          placed0 <- either (\e -> hPutStrLn stderr ("layout: " ++ e) >> exitFailure) pure
                      (layout (riverParams riverExtent) nodes links)
          let placed = riverPlaced r placed0
              st = riverStyle r placed
          if ".json" `isSuffixOf` out
            then BL.writeFile out (encode (sankeyJson st placed)) >> putStrLn ("wrote " ++ out)
            else rasterise out (if ".svg" `isSuffixOf` out then out else out ++ ".svg") (renderSankey st placed)
    _ -> hPutStrLn stderr usage >> exitFailure
