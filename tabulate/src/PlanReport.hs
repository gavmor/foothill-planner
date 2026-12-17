-- | Wire the data files into a planner 'Config' and render a plan as text.
module PlanReport
  ( World (..)
  , loadWorld
  , loadWorldWith
  , TermLabel (..)
  , termNamed
  , termLabels
  , listSnapshots
  , horizonTerms
  , horizonTermsFor
  , horizonTermsFrom
  , horizonIndex
  , withCap
  , withCommitments
  , scenario
  , programSlots
  , renderPlan
  , fmtU
  , passingCodes
  ) where

import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath (takeDirectory)
import Data.Char (isDigit)
import Data.List (intercalate, isPrefixOf, isSuffixOf, nub, sortOn)
import Data.Maybe (isJust)
import qualified Data.Set as S
import Data.Time (NominalDiffTime, UTCTime)

import Capacity (Capacity (..), defaultRules, estimateCapacity, loads)
import Commitment
import Freshness (describeReading, seatStamp)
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
  , wSchedules   :: [TermSchedule]
    -- ^ the reading each term's offerings came from, term for term with 'wOfferings'
  , wTermNames   :: [String]
  , wCapacity    :: Capacity   -- ^ what the academic record says about units a quarter
  , wCommitted   :: [(Int, Committed)]
    -- ^ sections the student already holds, by 0-based term; every plan over this world keeps them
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

-- | Where a snapshot's term code (@\"2027W\"@) falls in a laid-out horizon: the first quarter that reads
-- that snapshot's file. 'Nothing' when no snapshot has the code or the horizon does not reach it.
horizonIndex :: [(String, FilePath)] -> [(String, FilePath)] -> String -> Maybe Int
horizonIndex snaps horizon code = do
  path <- lookup code snaps
  lookup path (zip (map snd horizon) [0 ..])

-- | The eight quarters to plan through, from the bundled snapshots.
horizonTerms :: FilePath -> IO [(String, FilePath)]
horizonTerms = horizonTermsFor 8

-- | The first n quarters, as 'horizonTermsFrom' lays them out.
horizonTermsFor :: Int -> FilePath -> IO [(String, FilePath)]
horizonTermsFor n dataDir = horizonTermsFrom n <$> listSnapshots dataDir

-- | Load the schedules and the two PESC transcripts, and, from the folder that holds the transcripts, the audit-derived
-- requirements, preferences and UCSC assumptions.
loadWorld :: FilePath -> FilePath -> [(String, FilePath)] -> IO World
loadWorld = loadWorldWith loadTermSchedule

-- | 'loadWorld' with the caller's way of reading a term's schedule from its snapshot file: the file
-- as it is, or a newer reading of the same term ('Freshness.refreshed').
loadWorldWith :: (FilePath -> IO TermSchedule) -> FilePath -> FilePath -> [(String, FilePath)] -> IO World
loadWorldWith readTerm foothillXml ucscXml terms = do
  -- your audit, preferences and assumptions sit beside your transcripts, not in the data directory
  let privateDir = takeDirectory foothillXml
  slots <- loadSlots (privateDir ++ "/requirements.json")
  prefs0 <- loadPrefs (privateDir ++ "/preferences.toml")
  ass <- loadAssumptions (privateDir ++ "/ucsc-assumptions.toml")
  fh <- readT foothillXml
  uc <- readT ucscXml
  schedules <- mapM (readTerm . snd) terms
  let capacity = estimateCapacity defaultRules (loads fh ++ loads uc)
      -- the record sets the cap unless preferences do, or the record cannot say
      prefs = case capUnits capacity of
        Just c | not (pCapFixed prefs0) -> prefs0 { pMaxUnits = c }
        _ -> prefs0
  pure (World slots prefs ass fh uc (map tsOfferings schedules) schedules (map fst terms) capacity [])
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
scenario w majorSlots assumeUcsc = (Config slots (wPrefs w) held (wOfferings w) (wCommitted w), applied)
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

-- | A planned term as a plan names it: what it is called, where its schedule was read from, and the
-- few words that go beside each of its seat counts. The last two are empty when nothing is known of the
-- reading, and then nothing is said.
data TermLabel = TermLabel { tlName, tlReading, tlSeatStamp :: String }

-- | A term with only a name.
termNamed :: String -> TermLabel
termNamed name = TermLabel name "" ""

-- | A world's terms, each with the age of its schedule as of @now@, a snapshot older than @limit@ marked.
termLabels :: UTCTime -> NominalDiffTime -> World -> [TermLabel]
termLabels now limit w =
  [ TermLabel name (describeReading now limit schedule) (seatStamp schedule)
  | (name, schedule) <- zip (wTermNames w) (wSchedules w) ]

-- | The plan as text. The unit cap is used only to say where the stated commitments meet it: a term whose
-- registered sections already exceed it, and a term a waitlisted seat would push over it.
renderPlan :: Double -> [TermLabel] -> Plan -> String
renderPlan cap terms p = unlines $
  concat
    [ [ "-- " ++ tlName term ++ " (" ++ fmtU (plUnits p !! t) ++ " units" ++ withWaitlist t ++ ")" ]
      ++ [ "   schedule data: " ++ tlReading term | not (null (tlReading term)) ]
      ++ concat
           [ [ "   " ++ courseLine pk ++ standingTag pk ]
               ++ sectionLines term pk
               ++ [ "      fills: " ++ (let fs = [slId (siSlot (fiSlot f)) | f <- plFills p, fiCourse f == ofId (pkOffer pk)] in if null fs then "(none)" else unwords fs)
                  , "      prerequisite: " ++ prereqNote pk
                  ]
           | pk <- plPicks p, pkTerm pk == t ]
      ++ concat
           [ [ "   WAITLISTED, counted in nothing above: " ++ courseLine pk ]
               ++ sectionLines term pk
               ++ [ "      its meeting times are kept free, and " ++ ofId (pkOffer pk) ++ " is not planned again in this term"
                  , "      prerequisite: " ++ prereqNote pk
                  ]
           | pk <- plWaitlisted p, pkTerm pk == t ]
      ++ [ "   ! " ++ note | note <- overlapNotes t ++ capNotes t ]
    | (t, term) <- zip [0 ..] terms
    ]
  ++ [ ""
     , "slots filled: " ++ show (length (plFills p)) ++ "   still open after these terms: "
         ++ (let u = [slId (siSlot s) ++ (if slCount (siSlot s) > 1 then "#" ++ show (siIdx s) else "") | s <- plUnfilled p] in if null u then "none" else unwords u)
     , "score: " ++ show (fromIntegral (round (plScore p * 100) :: Int) / 100 :: Double)
     ]
  ++ [ "registered and waitlisted sections are as the request stated them, matched by CRN to the schedule read for "
         ++ "their quarter: their times, seats and status are that reading's, as old as it is"
     | not (null stated) ]
  where
    stated = [pk | pk <- plPicks p, isJust (pkStanding pk)] ++ plWaitlisted p
    statedIn t = [pk | pk <- stated, pkTerm pk == t]
    courseLine pk =
      let o = pkOffer pk
          s = pkSection pk
      in ofId o ++ "  " ++ ofTitle o ++ "  [" ++ fmtU (fromRational (ofUnits o)) ++ "u]  " ++ secName s ++ "  CRN " ++ secCrn s
    sectionLines term pk =
      let s = pkSection pk
      in [ "      " ++ meetingStr s
         , "      " ++ secModality s ++ " | " ++ secStatus s ++ (if null (secSeats s) then "" else " (" ++ secSeats s ++ ")")
             ++ (if null (tlSeatStamp term) then "" else "  [" ++ tlSeatStamp term ++ "]")
         ]
    standingTag pk = case pkStanding pk of
      Just Registered -> "  REGISTERED, kept as stated"
      _ -> ""
    waitUnits = unitsWithWaitlist p
    withWaitlist t
      | waitUnits !! t /= plUnits p !! t = "; " ++ fmtU (waitUnits !! t) ++ " if the waitlisted seat opens"
      | otherwise = ""
    -- Two stated sections whose published times collide: the planner keeps both and says so.
    overlapNotes t =
      [ "CRN " ++ secCrn (pkSection a) ++ " and CRN " ++ secCrn (pkSection b)
          ++ ", both stated in the request, overlap in their published meeting times"
      | (i, a) <- zip [0 :: Int ..] (statedIn t), b <- drop (i + 1) (statedIn t)
      , sectionOverlap (pkSection a) (pkSection b) == Clash ]
    capNotes t
      | null (statedIn t) = []
      | registeredUnits t > cap =
          ["the registered sections alone carry " ++ fmtU (registeredUnits t) ++ " units, over the cap of " ++ fmtU cap ++ ": nothing is added to this term"]
      | waitUnits !! t > cap =
          ["if the waitlisted seat opens this term carries " ++ fmtU (waitUnits !! t) ++ " units, over the cap of " ++ fmtU cap]
      | otherwise = []
    registeredUnits t = sum [fromRational (ofUnits (pkOffer pk)) | pk <- plPicks p, pkTerm pk == t, pkStanding pk == Just Registered]
    prereqNote pk = case (pkStatus pk, pkStanding pk) of
      (PrOK, _) -> if null (ofPrereq o) then "none listed" else "met (" ++ ofPrereq o ++ ")"
      (PrCheck t, _) -> "CHECK - " ++ t
      (PrUnmet cs, Nothing) -> "met only if earlier-term plan completes " ++ unwords cs
      (PrUnmet cs, Just _) ->
        "NOT SHOWN AS MET - the record and the earlier terms of this plan hold none of " ++ unwords cs
          ++ " (" ++ ofPrereq o ++ ")"
      where o = pkOffer pk

-- | The same world with the cap set: for tests that pin an outcome at a given load.
withCap :: Double -> World -> World
withCap c w = w { wPrefs = (wPrefs w) { pMaxUnits = c } }

-- | The same world with the student's stated commitments for one of its terms, found in that term's
-- snapshot by CRN. Commitments already on the world for other terms stay; this term's are replaced.
withCommitments :: Int -> [Commitment] -> World -> Either [CommitmentError] World
withCommitments t stated w = do
  found <- resolveCommitments (concat (take 1 (drop t (wOfferings w)))) stated
  pure w { wCommitted = [tc | tc@(t', _) <- wCommitted w, t' /= t] ++ [(t, c) | c <- found] }
