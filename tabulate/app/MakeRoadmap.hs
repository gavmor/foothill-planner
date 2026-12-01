module Main (main) where

import Data.List (isSuffixOf)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import PlanReport (World (..), horizonTerms, loadWorld)
import Programs (ProgramRef (..), resolvePrograms)
import Raster (pdfPages)
import Requirements (Prefs (..))
import River
import RoadPage

usage :: String
usage = "usage: roadmap DATA_DIR FOOTHILL.pesc.xml UCSC.pesc.xml OUT.pdf [--program SLUG]...\n"
     ++ "  A printable letter-portrait PDF: one page per programme, two paths down the page from today to the\n"
     ++ "  degree (as things stand, and if Foothill accepts the UCSC courses its equivalency list matches).\n"
     ++ "  With no --program, every programme under DATA_DIR/programs/ plus the audit's own major.\n"
     ++ "  The page SVGs are kept beside OUT as OUT-SLUG.svg, one per programme."

main :: IO ()
main = do
  args0 <- getArgs
  let (named, rest) = pick args0
  case rest of
    [dataDir, foothill, ucsc, out] | ".pdf" `isSuffixOf` out -> do
      progs <- resolvePrograms dataDir named >>= either (\e -> hPutStrLn stderr e >> exitFailure) pure
      terms <- horizonTerms dataDir
      w <- loadWorld foothill ucsc terms
      pages <- mapM (\(i, p) -> do
                       a <- fromToday . withPalette i <$> buildRiver w dataDir p
                       b <- fromToday . withPalette i <$> buildRiverAccepting w dataDir p
                       pure (prSlug p, renderRoadPage (RoadPage a b (pMaxUnits (wPrefs w)))))
                    (zip [0 ..] progs)
      pdfPages out [(take (length out - 4) out ++ "-" ++ prog ++ ".svg", svg) | (prog, svg) <- pages]
    _ -> hPutStrLn stderr usage >> exitFailure
  where
    pick ("--program" : p : more) = let (ps, r) = pick more in (p : ps, r)
    pick (a : more) = let (ps, r) = pick more in (ps, a : r)
    pick [] = ([], [])
