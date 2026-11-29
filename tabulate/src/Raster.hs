-- | Turn an SVG into a PNG or PDF with rsvg-convert (used by the executables that draw pictures).
module Raster (rasterise, pdfPages) where

import Control.Monad (unless)
import Data.List (isSuffixOf)
import System.Exit (ExitCode (..), exitFailure)
import System.IO (hPutStrLn, stderr)
import System.Process (readProcessWithExitCode)

-- | Several SVGs as the pages of one PDF, on white paper (this is for printing, so no tinted background).
-- Each page's SVG is written to its path first and kept.
pdfPages :: FilePath -> [(FilePath, String)] -> IO ()
pdfPages out pages = do
  mapM_ (\(p, svg) -> writeFile p svg >> putStrLn ("wrote " ++ p)) pages
  (code, _, err) <- readProcessWithExitCode "rsvg-convert" (["-f", "pdf", "-o", out] ++ map fst pages) ""
  case code of
    ExitSuccess -> putStrLn ("wrote " ++ out)
    ExitFailure _ -> hPutStrLn stderr ("rsvg-convert failed: " ++ err) >> exitFailure

-- | @rasterise out svgPath svg@ writes the SVG to @svgPath@, then makes @out@ from it unless @out@ is the
-- SVG itself. PNGs are drawn at twice the size.
rasterise :: FilePath -> FilePath -> String -> IO ()
rasterise out svgPath svg = do
  writeFile svgPath svg
  putStrLn ("wrote " ++ svgPath)
  unless (".svg" `isSuffixOf` out) $ do
    let fmt = if ".pdf" `isSuffixOf` out then "pdf" else "png"
    (code, _, err) <- readProcessWithExitCode "rsvg-convert" (["-b", "#fbf9f4", "-f", fmt] ++ (if fmt == "png" then ["-z", "2"] else []) ++ ["-o", out, svgPath]) ""
    case code of
      ExitSuccess -> putStrLn ("wrote " ++ out)
      ExitFailure _ -> hPutStrLn stderr ("rsvg-convert failed: " ++ err) >> exitFailure
