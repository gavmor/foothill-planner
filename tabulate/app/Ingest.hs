module Main (main) where

import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, hSetEncoding, stderr, stdout, utf8)
import GHC.IO.Encoding (setLocaleEncoding)

import Ingest.Audit (ingestFoothillPesc, ingestRequirements)
import Ingest.Catalog (ingestCatalog, ingestIndex, listPrograms)
import Ingest.Schedule (ingestSchedule)
import Ingest.Tes (ingestTes)
import Ingest.Ucsc (ingestUcsc)

usage :: String
usage = unlines
  [ "usage: ingest COMMAND ..."
  , "  schedule TERM OUT.json [--from FILE_OR_URL]       snapshot the class schedule (TERM e.g. 2027W, 2027S)"
  , "  catalog SLUG [OUT.json] [--from FILE_OR_URL]      catalog program -> requirement slots (default data/programs/SLUG.json)"
  , "  catalog --list [--from FILE_OR_URL]               slug<TAB>title for every catalog program"
  , "  catalog --all [DATA_DIR] [--from SRC]             refresh every program the index lists into DATA_DIR/programs/"
  , "                                                    (default data; SRC may be a directory of saved pages)"
  , "  requirements DATA_DIR AUDIT.pdf OUT.json         unmet requirement slots from a Degree Works audit"
  , "  foothill-pesc AUDIT.pdf OUT.xml XSD               audit course history -> PESC CollegeTranscript XML"
  , "  ucsc-pesc TRANSCRIPT.pdf OUT.xml XSD              UCSC unofficial transcript -> PESC XML"
  , "  tes SAVED.mht OUT.json                            Foothill TES public view (saved as MHTML) -> equivalencies" ]

-- | Peel an optional trailing "--from SRC".
withFrom :: [String] -> ([String], Maybe String)
withFrom args = case break (== "--from") args of
  (a, "--from" : src : _) -> (a, Just src)
  (a, _) -> (a, Nothing)

main :: IO ()
main = do
  setLocaleEncoding utf8
  hSetEncoding stdout utf8
  args <- getArgs
  case args of
    "schedule" : rest | (([term, out]), from) <- withFrom rest -> ingestSchedule term out from
    "catalog" : rest -> case withFrom rest of
      (["--list"], from) -> listPrograms from
      (["--all"], from) -> ingestIndex "data" from
      (["--all", dataDir], from) -> ingestIndex dataDir from
      ([slug], from) -> ingestCatalog slug ("data/programs/" ++ slug ++ ".json") from
      ([slug, out], from) -> ingestCatalog slug out from
      _ -> bad
    ["requirements", dataDir, pdf, out] -> ingestRequirements dataDir pdf out
    ["foothill-pesc", pdf, out, xsd] -> ingestFoothillPesc pdf out xsd
    ["ucsc-pesc", pdf, out, xsd] -> ingestUcsc pdf out xsd
    ["tes", src, out] -> ingestTes src out
    _ -> bad
  where
    bad = hPutStrLn stderr usage >> exitFailure
