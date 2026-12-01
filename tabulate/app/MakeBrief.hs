module Main (main) where

import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Data.Aeson (encode)
import qualified Data.ByteString.Lazy as BL
import Data.List (isSuffixOf)

import Brief (buildBrief)
import BriefSvg (renderBrief)
import PlanReport (horizonTermsFor)
import Programs (resolvePrograms)
import Raster (rasterise)

usage :: String
usage = "usage: brief DATA_DIR FOOTHILL.pesc.xml UCSC.pesc.xml OUT.svg|OUT.png|OUT.pdf|OUT.json [--program SLUG]...\n"
     ++ "  One page: what to register for now, what depends on the UCSC ruling, how soon each program could finish.\n"
     ++ "  With no --program, every programme under DATA_DIR/programs/ plus the audit's own major.\n"
     ++ "  PNG and PDF are made from the SVG with rsvg-convert."

main :: IO ()
main = do
  args0 <- getArgs
  let (named, rest) = pick args0
  case rest of
    [dataDir, foothill, ucsc, out] -> do
      progs <- resolvePrograms dataDir named >>= either (\e -> hPutStrLn stderr e >> exitFailure) pure
      terms <- horizonTermsFor 2 dataDir
      b <- buildBrief dataDir foothill ucsc terms progs
      if ".json" `isSuffixOf` out
        then BL.writeFile out (encode b) >> putStrLn ("wrote " ++ out)
        else rasterise out (if ".svg" `isSuffixOf` out then out else out ++ ".svg") (renderBrief b)
    _ -> hPutStrLn stderr usage >> exitFailure
  where
    pick ("--program" : p : more) = let (ps, r) = pick more in (p : ps, r)
    pick (a : more) = let (ps, r) = pick more in (ps, a : r)
    pick [] = ([], [])
