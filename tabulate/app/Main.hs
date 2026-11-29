module Main (main) where

import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import Report (render, termMismatches)
import Transcript (parseTranscript)

main :: IO ()
main = do
  files <- getArgs
  if null files
    then hPutStrLn stderr "usage: tabulate FILE.pesc.xml..." >> exitFailure
    else mapM_ one files
  where
    one f = do
      src <- readFile f
      case parseTranscript src of
        Left err -> hPutStrLn stderr (f ++ ": " ++ err) >> exitFailure
        Right t -> do
          putStr (render t)
          case termMismatches t of
            [] -> pure ()
            bad -> hPutStrLn stderr (f ++ ": recomputed GPA differs from printed for " ++ show bad) >> exitFailure
