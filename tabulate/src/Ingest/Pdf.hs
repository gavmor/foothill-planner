-- | Extract a PDF's text layer with poppler's pdftotext (-layout keeps columns aligned).
module Ingest.Pdf (pdfText) where

import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)

pdfText :: FilePath -> IO String
pdfText f = do
  (code, out, err) <- readProcessWithExitCode "pdftotext" ["-layout", f, "-"] ""
  case code of
    ExitSuccess -> pure out
    ExitFailure n -> fail ("pdftotext exited " ++ show n ++ " on " ++ f ++ ": " ++ err)
