module Main (main) where

import Control.Monad (forM_)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Text.Read (readMaybe)

import PlanReport
import Capacity (Capacity (..))
import Planner (planRolling)
import Requirements (Assumption (..), Prefs (..))

data Opts = Opts { oCap :: Maybe Double, oPrograms :: [String], oHorizon :: Maybe Int }

usage :: String
usage = "usage: plan DATA_DIR FOOTHILL.pesc.xml UCSC.pesc.xml [--cap UNITS_PER_TERM] [--horizon | --quarters N] [--program NAME]...\n"
     ++ "  --horizon: plan through Spring 2029 (eight quarters); --quarters N: plan N quarters from Winter 2027.\n"
     ++ "  Quarters without a published schedule use the same quarter of an earlier year as a stand-in.\n"
     ++ "  NAME is 'theatre' (the audit's AA-T major) or a catalog program saved by `ingest catalog` (e.g. engineering).\n"
     ++ "  Programs are planned in the order given; default is theatre."

parseOpts :: [String] -> Maybe Opts
parseOpts = go (Opts Nothing [] Nothing)
  where
    go o [] = Just o { oPrograms = if null (oPrograms o) then ["theatre"] else reverse (oPrograms o) }
    go o ("--cap" : n : rest) | Just c <- readMaybe n = go o { oCap = Just c } rest
    go o ("--program" : p : rest) = go o { oPrograms = p : oPrograms o } rest
    go o ("--horizon" : rest) = go o { oHorizon = Just 8 } rest
    go o ("--quarters" : n : rest) | Just q <- readMaybe n, q >= 2 = go o { oHorizon = Just q } rest
    go _ _ = Nothing

-- plan DATA_DIR FOOTHILL.pesc.xml UCSC.pesc.xml [flags]
main :: IO ()
main = do
  args <- getArgs
  case args of
    dataDir : foothill : ucsc : flags | Just o <- parseOpts flags -> run o dataDir foothill ucsc
    _ -> hPutStrLn stderr usage >> exitFailure

run :: Opts -> FilePath -> FilePath -> FilePath -> IO ()
run o dataDir foothill ucsc = do
  w0 <- loadWorld dataDir foothill ucsc
          (maybe [ ("Winter 2027", dataDir ++ "/schedule-2027W.json")
                 , ("Spring 2027", dataDir ++ "/schedule-2027S.json") ]
                 (\q -> horizonTermsFor q dataDir) (oHorizon o))
  let w = maybe w0 (\c -> w0 { wPrefs = (wPrefs w0) { pMaxUnits = c } }) (oCap o)
  putStrLn ("unit cap per term: " ++ show (pMaxUnits (wPrefs w)) ++ if pCapFixed (wPrefs w) || oCap o /= Nothing then " (set by you)" else "  " ++ capNote (wCapacity w))
  forM_ (oPrograms o) $ \prog -> do
    ms <- programSlots w dataDir prog
    putStrLn ("\n######## PROGRAM: " ++ prog ++ " (" ++ show (length ms) ++ " major slots)")
    forM_ [(False, "SCENARIO A: UCSC credit NOT counted (what the audit shows today)"),
           (True,  "SCENARIO B: UCSC credit counted as guessed in ucsc-assumptions.toml")] $ \(assume, title) -> do
      let (cfg, applied) = scenario w ms assume
          p = planRolling 2 cfg
      putStrLn ("== " ++ title)
      forM_ applied $ \a -> putStrLn ("   assumes " ++ asUcsc a ++ ": " ++ asNote a)
      putStr (renderPlan (wTermNames w) p)
      putStrLn ""
