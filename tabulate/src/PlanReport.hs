-- | Wire the data files into a planner 'Config' and render a plan as text.
module PlanReport
  ( World (..)
  , loadWorld
  , listSnapshots
  , horizonTerms
  , horizonTermsFor
  , horizonTermsFrom
  , withCap
  , scenario
  , programSlots
  , renderPlan
  , passingCodes
  ) where

import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath (takeDirectory)
import Data.Char (isDigit)
import Data.List (intercalate, isPrefixOf, isSuffixOf, nub, sortOn)
import qualified Data.Set as S

import Capacity (Capacity (..), defaultRules, estimateCapacity, loads)
import Planner
import Prereq
import Programs (auditSlug, programsDir)
import Requirements
import Schedule
import Transcript

data World = World
  { wSlots       :: [Slot]
  , wPrefs       :: Prefs
  , wAssumptions :: [Assumption]
  , wFoothill    :: Transcript
  , wUcsc        :: Transcript
  , wOfferings   :: [[Offering]]
  , wTermNames   :: [String]
  , wCapacity    :: Capacity   -- ^ what the academic record says about units a quarter
  }

-- | The schedule snapshots a data directory holds, as (term code, path), earliest first.
-- @DATA\/schedule-2027W.json@ -> @(\"2027W\", path)@. Nothing is assumed about which terms are there:
-- a deployment that bundles 2028W gets 2028W.
listSnapshots :: FilePath -> IO [(String, FilePath)]
listSnapshots dataDir = do
  there <- doesDirectoryExist dataDir
  if not there then pure [] else do
    names <- listDirectory dataDir
    let codes = [ code
                | n <- names, "schedule-" `isPrefixOf` n, ".json" `isSuffixOf` n
                , let body = drop (length ("schedule-" :: String)) n
                , let code = take (length body - length (".json" :: String)) body
                , not (null code) ]
    pure (sortOn (season . fst) [(c, dataDir ++ "/schedule-" ++ c ++ ".json") | c <- codes])

-- | "2027W" -> (2027, 0, "Winter"): the year, the order within the year, and the name to print.
season :: String -> (Int, Int, String)
season code = (year, idx, name)
  where
    (digits, letters) = span isDigit code
    year = if null digits then 0 else read digits
    (idx, name) = case letters of
      "W" -> (0, "Winter")
      "S" -> (1, "Spring")
      "U" -> (2, "Summer")
      "M" -> (2, "Summer")
      "F" -> (3, "Fall")
      _ -> (4, letters)

-- | The quarters to plan through, from the snapshots a deployment actually bundles. Every season
-- present rotates in calendar order from the latest year any snapshot covers; a season whose own
-- year is older (Foothill publishes no future Fall) stands in for that season in every later year.
-- A forecast of what will be offered, not a schedule.
horizonTermsFrom :: Int -> [(String, FilePath)] -> [(String, FilePath)]
horizonTermsFrom n snaps
  | null rotation = []
  | otherwise =
      [ (name ++ " " ++ show (startYear + i `div` length rotation), path)
      | i <- [0 .. n - 1], let (name, path) = rotation !! (i `mod` length rotation) ]
  where
    byIdx = sortOn (\(c, _) -> let (y, i, _) = season c in (i, negate y)) snaps
    rotation = [ (nm, p) | (idx, (nm, p)) <- firstPerIndex [ (i, (nm, p)) | (c, p) <- byIdx, let (_, i, nm) = season c ]
               , idx >= 0 ]
    firstPerIndex = go []
      where
        go _ [] = []
        go seen ((i, v) : rest) | i `elem` seen = go seen rest
                                | otherwise = (i, v) : go (i : seen) rest
    startYear = maximum (0 : [y | (c, _) <- snaps, let (y, _, _) = season c])

-- | The eight quarters to plan through, from the bundled snapshots.
horizonTerms :: FilePath -> IO [(String, FilePath)]
horizonTerms = horizonTermsFor 8

-- | The first n quarters, as 'horizonTermsFrom' lays them out.
horizonTermsFor :: Int -> FilePath -> IO [(String, FilePath)]
horizonTermsFor n dataDir = horizonTermsFrom n <$> listSnapshots dataDir

-- | Load the schedules and the two PESC transcripts, and, from the folder that holds the transcripts, the audit-derived
-- requirements, preferences and UCSC assumptions.
loadWorld :: FilePath -> FilePath -> [(String, FilePath)] -> IO World
loadWorld foothillXml ucscXml terms = do
  -- your audit, preferences and assumptions sit beside your transcripts, not in the data directory
  let privateDir = takeDirectory foothillXml
  slots <- loadSlots (privateDir ++ "/requirements.json")
  prefs0 <- loadPrefs (privateDir ++ "/preferences.toml")
  ass <- loadAssumptions (privateDir ++ "/ucsc-assumptions.toml")
  fh <- readT foothillXml
  uc <- readT ucscXml
  offs <- mapM (loadSchedule . snd) terms
  let capacity = estimateCapacity defaultRules (loads fh ++ loads uc)
      -- the record sets the cap unless preferences do, or the record cannot say
      prefs = case capUnits capacity of
        Just c | not (pCapFixed prefs0) -> prefs0 { pMaxUnits = c }
        _ -> prefs0
  pure (World slots prefs ass fh uc offs (map fst terms) capacity)
  where
    readT f = readFile f >>= either (\e -> fail (f ++ ": " ++ e)) pure . parseTranscript

-- | Courses passed with a C or better, as "SUBJ NUM" codes.
passingCodes :: Transcript -> S.Set String
passingCodes t = S.fromList
  [ cSubject c ++ " " ++ cNumber c
  | c <- allCourses t
  , cGrade c `elem` ["A", "A-", "B+", "B", "B-", "C+", "C"]
  , cEarned c > 0
  ]

-- | Build a planner config for one target programme. General Education slots come from the audit
-- (everything in it that is not a programme requirement); the programme contributes the major slots.
-- With @assumeUcsc@, UCSC courses named in the assumptions file (and actually passed on the UCSC
-- transcript) reduce the slots they are assumed to satisfy and count as prerequisite equivalents.
-- Returns the config plus the assumptions that were applied.
scenario :: World -> [Slot] -> Bool -> (Config, [Assumption])
scenario w majorSlots assumeUcsc = (Config slots (wPrefs w) held (wOfferings w), applied)
  where
    ucscPassed = passingCodes (wUcsc w)
    applied = [a | assumeUcsc, a <- wAssumptions w, asUcsc a `S.member` ucscPassed]
    granted = concatMap asSlots applied
    reduce s = s { slCount = slCount s - length (filter (== slId s) granted) }
    geSlots = filter (not . isMajor) (wSlots w)
    slots = filter ((> 0) . slCount) (map reduce (geSlots ++ majorSlots)) ++ pGoalSlots (wPrefs w)
    held = S.unions [passingCodes (wFoothill w), S.fromList (concatMap asEquivalent applied)]

-- | Major slots for a target: 'Programs.auditSlug' is the major the student's own audit describes;
-- any other slug is a catalog programme in DATA/programs/SLUG.json (made by `ingest catalog SLUG`).
-- The reserved slug is a constant, so a catalog programme of that name cannot shadow it.
programSlots :: World -> FilePath -> String -> IO [Slot]
programSlots w dataDir name
  | name == auditSlug = pure (filter isMajor (wSlots w))
  | otherwise = loadSlots (programsDir dataDir ++ "/" ++ name ++ ".json")

fmtU :: Double -> String
fmtU u = if u == fromIntegral (round u :: Int) then show (round u :: Int) else show u

meetingStr :: Section -> String
meetingStr sec
  | null ms = note
  | otherwise = intercalate "; " (nub (map (\m -> mType m ++ " " ++ mRaw m) ms)) ++ (if null note then "" else "  [" ++ note ++ "]")
  where
    ms = secMeetings sec
    note = timeNote sec

renderPlan :: [String] -> Plan -> String
renderPlan termNames p = unlines $
  concat
    [ [ "-- " ++ name ++ " (" ++ fmtU (plUnits p !! t) ++ " units)" ]
      ++ concat
           [ [ "   " ++ ofId o ++ "  " ++ ofTitle o ++ "  [" ++ fmtU (fromRational (ofUnits o)) ++ "u]  " ++ secName s ++ "  CRN " ++ secCrn s
             , "      " ++ meetingStr s
             , "      " ++ secModality s ++ " | " ++ secStatus s ++ (if null (secSeats s) then "" else " (" ++ secSeats s ++ ")")
             , "      fills: " ++ (let fs = [slId (siSlot (fiSlot f)) | f <- plFills p, fiCourse f == ofId o] in if null fs then "(none)" else unwords fs)
             , "      prerequisite: " ++ prereqNote o (pkStatus pk)
             ]
           | pk <- plPicks p, pkTerm pk == t, let o = pkOffer pk, let s = pkSection pk ]
    | (t, name) <- zip [0 ..] termNames
    ]
  ++ [ ""
     , "slots filled: " ++ show (length (plFills p)) ++ "   still open after these terms: "
         ++ (let u = [slId (siSlot s) ++ (if slCount (siSlot s) > 1 then "#" ++ show (siIdx s) else "") | s <- plUnfilled p] in if null u then "none" else unwords u)
     , "score: " ++ show (fromIntegral (round (plScore p * 100) :: Int) / 100 :: Double)
     ]
  where
    prereqNote o st = case st of
      PrOK -> if null (ofPrereq o) then "none listed" else "met (" ++ ofPrereq o ++ ")"
      PrCheck t -> "CHECK - " ++ t
      PrUnmet cs -> "met only if earlier-term plan completes " ++ unwords cs

-- | The same world with the cap set: for tests that pin an outcome at a given load.
withCap :: Double -> World -> World
withCap c w = w { wPrefs = (wPrefs w) { pMaxUnits = c } }
