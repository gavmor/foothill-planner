module Main (main) where

import Data.List (isSuffixOf)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import PlanReport (World (..), horizonTerms, loadWorld)
import Raster (pdfPages)
import Requirements (Prefs (..))
import River
import RoadPage

usage :: String
usage = "usage: roadmap DATA_DIR FOOTHILL.pesc.xml UCSC.pesc.xml OUT.pdf\n"
     ++ "  A printable letter-portrait PDF: one page per programme, two paths down the page from today to the\n"
     ++ "  degree (as things stand, and if Foothill accepts the UCSC courses its equivalency list matches).\n"
     ++ "  The page SVGs are kept beside OUT as OUT-theatre.svg and OUT-engineering.svg."

programs :: [(String, String)]
programs = [("theatre", "Theatre AA-T"), ("engineering", "Engineering AS")]

main :: IO ()
main = do
  args <- getArgs
  case args of
    [dataDir, foothill, ucsc, out] | ".pdf" `isSuffixOf` out -> do
      w <- loadWorld dataDir foothill ucsc
             (horizonTerms dataDir)
      pages <- mapM (\(prog, name) -> do
                       a <- fromToday <$> buildRiver w dataDir (prog, name)
                       b <- fromToday <$> buildRiverAccepting w dataDir (prog, name)
                       pure (prog, renderRoadPage (RoadPage a b (pMaxUnits (wPrefs w)))))
                    programs
      pdfPages out [(take (length out - 4) out ++ "-" ++ prog ++ ".svg", svg) | (prog, svg) <- pages]
    _ -> hPutStrLn stderr usage >> exitFailure
