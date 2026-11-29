module Main (main) where

import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Data.Aeson (encode)
import qualified Data.ByteString.Lazy as BL
import Data.List (isSuffixOf)

import Brief (buildBrief)
import BriefSvg (renderBrief)
import Raster (rasterise)

usage :: String
usage = "usage: brief DATA_DIR FOOTHILL.pesc.xml UCSC.pesc.xml OUT.svg|OUT.png|OUT.pdf|OUT.json\n"
     ++ "  One page: what to register for now, what depends on the UCSC ruling, how soon each program could finish.\n"
     ++ "  PNG and PDF are made from the SVG with rsvg-convert."

main :: IO ()
main = do
  args <- getArgs
  case args of
    [dataDir, foothill, ucsc, out] -> do
      b <- buildBrief dataDir foothill ucsc
             [("Winter 2027", dataDir ++ "/schedule-2027W.json"), ("Spring 2027", dataDir ++ "/schedule-2027S.json")]
             [("theatre", "Theatre AA-T"), ("engineering", "Engineering AS")]
      if ".json" `isSuffixOf` out
        then BL.writeFile out (encode b) >> putStrLn ("wrote " ++ out)
        else rasterise out (if ".svg" `isSuffixOf` out then out else out ++ ".svg") (renderBrief b)
    _ -> hPutStrLn stderr usage >> exitFailure
