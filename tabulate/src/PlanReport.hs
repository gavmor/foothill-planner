-- | Wire the data files into a planner 'Config' and render a plan as text.
module PlanReport
  ( World (..)
  , loadWorld
  , horizonTerms
  , horizonTermsFor
  , withCap
  , scenario
  , programSlots
  , renderPlan
  , passingCodes
  ) where

import System.FilePath (takeDirectory)
import Data.List (intercalate, nub)
import qualified Data.Set as S

import Capacity (Capacity (..), defaultRules, estimateCapacity, loads)
import Planner
import Prereq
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

-- | The eight quarters to plan through, Winter 2027 to Spring 2029. Winter and Spring 2027 are published;
-- for the others the same quarter of an earlier year stands in (Fall 2025 for every Fall, since Fall 2026's
-- page does not add up; Winter and Spring 2027 for the later Winters and Springs). A forecast of what will
-- be offered, not a schedule.
horizonTerms :: FilePath -> [(String, FilePath)]
horizonTerms = horizonTermsFor 8

-- | The first n quarters from Winter 2027, in the order Winter, Spring, Fall (Foothill's summer is not
-- planned), each standing in as described above.
horizonTermsFor :: Int -> FilePath -> [(String, FilePath)]
horizonTermsFor n dataDir =
  [ (season ++ " " ++ show (2027 + i `div` 3), dataDir ++ "/schedule-" ++ file ++ ".json")
  | i <- [0 .. n - 1]
  , let (season, file) = [("Winter", "2027W"), ("Spring", "2027S"), ("Fall", "2025F")] !! (i `mod` 3) ]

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

-- | Build a planner config for one target program. General Education slots come from the audit
-- (everything that is not the audit's own theatre major); the program contributes the major slots.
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
    geSlots = filter ((/= "theatre") . slGroup) (wSlots w)
    slots = filter ((> 0) . slCount) (map reduce (geSlots ++ majorSlots)) ++ pGoalSlots (wPrefs w)
    held = S.unions [passingCodes (wFoothill w), S.fromList (concatMap asEquivalent applied)]

-- | Major slots for a target: "theatre" is the audit's own AA-T major; any other name is a catalog
-- program in DATA/programs/NAME.json (made by `ingest catalog NAME`).
programSlots :: World -> FilePath -> String -> IO [Slot]
programSlots w dataDir name
  | name == "theatre" = pure (filter ((== "theatre") . slGroup) (wSlots w))
  | otherwise = loadSlots (dataDir ++ "/programs/" ++ name ++ ".json")

fmtU :: Double -> String
fmtU u = if u == fromIntegral (round u :: Int) then show (round u :: Int) else show u

meetingStr :: Section -> String
meetingStr sec
  | null ms = "no meeting times listed"
  | otherwise = intercalate "; " (nub (map (\m -> mType m ++ " " ++ mRaw m) ms))
  where ms = secMeetings sec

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
