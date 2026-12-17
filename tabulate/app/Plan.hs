module Main (main) where

import Control.Monad (forM_)
import Data.Time (getCurrentTime, utctDay)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Text.Read (readMaybe)

import PlanReport
import Capacity (Capacity (..))
import Freshness (defaultStaleAfter, refreshed)
import Ingest.Schedule (fetchLiveSchedule)
import Planner (planRolling)
import Programs (ProgramRef (..), auditSlug, listPrograms, resolvePrograms)
import Requirements (Assumption (..), Prefs (..))
import Schedule (loadTermSchedule)

data Opts = Opts { oCap :: Maybe Double, oPrograms :: [String], oHorizon :: Maybe Int, oLive :: Bool }

usage :: String
usage = "usage: plan DATA_DIR FOOTHILL.pesc.xml UCSC.pesc.xml [--cap UNITS_PER_TERM] [--horizon | --quarters N] [--live] [--program SLUG]...\n"
     ++ "       plan DATA_DIR --list\n"
     ++ "  --horizon: plan eight quarters; --quarters N: plan N quarters. Quarters without a published\n"
     ++ "  schedule use the same quarter of an earlier year as a stand-in.\n"
     ++ "  --live: read today's seats, status and times from the college's schedule page for each term\n"
     ++ "  that is still running, in place of its saved snapshot. Each term says which it was planned from.\n"
     ++ "  SLUG is '" ++ auditSlug ++ "' (the major your own degree audit describes) or a catalog program saved by\n"
     ++ "  `ingest catalog` under DATA_DIR/programs/. Programs are planned in the order given; with no\n"
     ++ "  --program, every program there is. --list prints them."

parseOpts :: [String] -> Maybe Opts
parseOpts = go (Opts Nothing [] Nothing False)
  where
    go o [] = Just o { oPrograms = reverse (oPrograms o) }
    go o ("--cap" : n : rest) | Just c <- readMaybe n = go o { oCap = Just c } rest
    go o ("--program" : p : rest) = go o { oPrograms = p : oPrograms o } rest
    go o ("--horizon" : rest) = go o { oHorizon = Just 8 } rest
    go o ("--live" : rest) = go o { oLive = True } rest
    go o ("--quarters" : n : rest) | Just q <- readMaybe n, q >= 2 = go o { oHorizon = Just q } rest
    go _ _ = Nothing

-- plan DATA_DIR FOOTHILL.pesc.xml UCSC.pesc.xml [flags]
main :: IO ()
main = do
  args <- getArgs
  case args of
    [dataDir, "--list"] -> listPrograms dataDir >>= mapM_ (\p -> putStrLn (prSlug p ++ "\t" ++ prTitle p))
    dataDir : foothill : ucsc : flags | Just o <- parseOpts flags -> run o dataDir foothill ucsc
    _ -> hPutStrLn stderr usage >> exitFailure

run :: Opts -> FilePath -> FilePath -> FilePath -> IO ()
run o dataDir foothill ucsc = do
  progs <- resolvePrograms dataDir (oPrograms o) >>= either (\e -> hPutStrLn stderr e >> exitFailure) pure
  terms <- horizonTermsFor (maybe 2 id (oHorizon o)) dataDir
  now <- getCurrentTime
  let readTerm file
        | oLive o = loadTermSchedule file >>= refreshed (utctDay now) fetchLiveSchedule
        | otherwise = loadTermSchedule file
      staleAfter = defaultStaleAfter
  w0 <- loadWorldWith readTerm foothill ucsc terms
  let w = maybe w0 (\c -> w0 { wPrefs = (wPrefs w0) { pMaxUnits = c } }) (oCap o)
  putStrLn ("unit cap per term: " ++ show (pMaxUnits (wPrefs w)) ++ if pCapFixed (wPrefs w) || oCap o /= Nothing then " (set by you)" else "  " ++ capNote (wCapacity w))
  forM_ progs $ \prog -> do
    ms <- programSlots w dataDir (prSlug prog)
    putStrLn ("\n######## PROGRAM: " ++ prSlug prog ++ " - " ++ prTitle prog ++ " (" ++ show (length ms) ++ " major slots)")
    forM_ [(False, "SCENARIO A: UCSC credit NOT counted (what the audit shows today)"),
           (True,  "SCENARIO B: UCSC credit counted as guessed in ucsc-assumptions.toml")] $ \(assume, title) -> do
      let (cfg, applied) = scenario w ms assume
          p = planRolling 2 cfg
      putStrLn ("== " ++ title)
      forM_ applied $ \a -> putStrLn ("   assumes " ++ asUcsc a ++ ": " ++ asNote a)
      putStr (renderPlan (pMaxUnits (wPrefs w)) (termLabels now staleAfter w) p)
      putStrLn ""
