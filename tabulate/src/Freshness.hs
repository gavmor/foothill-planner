{-# LANGUAGE OverloadedStrings #-}
-- | What a reading of the class schedule is worth: how old it is, when a newer one should be looked for,
-- and what changed between the saved snapshot and today's page.
--
-- A seat count is only as good as its age, so nothing here lets one be shown without it. A plan or a
-- lookup says of every term whether its figures are a 'Live' reading or the 'Saved' snapshot, when the
-- page was read, and, for a snapshot, why it is not live. A snapshot is never presented as current.
module Freshness
  ( -- * How old a reading is
    describeReading, seatStamp, readingValue, isStale, termOver, defaultStaleAfter
    -- * Getting a newer one
  , refreshed
    -- * What changed since the snapshot
  , SectionChange (..), sectionChanges, renderChange
    -- * Looking sections up
  , SectionCheck (..), checkSections, renderCheck, checkValue
  ) where

import Data.Aeson (Value, object, (.=))
import Data.Char (isSpace, toUpper)
import Data.List (intercalate, nub, sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (mapMaybe)
import Data.Time (NominalDiffTime, UTCTime, defaultTimeLocale, diffUTCTime, formatTime, fromGregorianValid)
import qualified Data.Time as Calendar (Day)

import Schedule

-- | Has the term's last class met? Its seats no longer change, so its snapshot is as good as any reading.
-- A schedule that prints no dates is not over: nothing says so.
termOver :: Calendar.Day -> TermSchedule -> Bool
termOver today schedule = case mapMaybe (day . snd . secDates) (concatMap ofSections (tsOfferings schedule)) of
  [] -> False
  ends -> maximum ends < today
  where
    -- 'parseDates' writes yyyymmdd, and 99999999 for a date it could not read
    day n = fromGregorianValid (fromIntegral (n `div` 10000)) (n `div` 100 `mod` 100) (n `mod` 100)

-- | The best reading there is of a saved term: today's page when the term is still running and the
-- lookup answers, the snapshot otherwise, marked with why. The lookup is the caller's, so that a server
-- can share one reading among many requests and a test can do without a network.
refreshed :: Monad m => Calendar.Day -> (String -> m (Either String TermSchedule)) -> TermSchedule -> m TermSchedule
refreshed today look saved
  | termOver today saved = pure saved { tsBasis = Saved TermOver }
  | otherwise = either (\why -> saved { tsBasis = Saved (LookupFailed why) }) id <$> look (tsTerm saved)

-- | A day: past it, a snapshot of a running term is marked as too old to trust for seats.
defaultStaleAfter :: NominalDiffTime
defaultStaleAfter = 24 * 3600

age :: UTCTime -> TermSchedule -> Maybe NominalDiffTime
age now schedule = diffUTCTime now <$> tsFetched schedule

-- | Is this a snapshot too old to trust for seats? A live reading is not, and neither is the snapshot
-- of a term that has ended. A snapshot that does not say when it was taken is.
isStale :: UTCTime -> NominalDiffTime -> TermSchedule -> Bool
isStale now limit schedule = case tsBasis schedule of
  Live -> False
  Saved TermOver -> False
  Saved _ -> maybe True (> limit) (age now schedule)

-- | One phrase for a person: where a term's seats, status and times come from, and how old they are.
describeReading :: UTCTime -> NominalDiffTime -> TermSchedule -> String
describeReading now limit schedule = case tsBasis schedule of
  Live -> "live schedule, read " ++ stamp ++ old
  Saved why -> "saved snapshot" ++ (if null stamp then ", of unknown date" else " of " ++ stamp ++ old) ++ reason why ++ warning
  where
    stamp = maybe "" (formatTime defaultTimeLocale "%Y-%m-%d %H:%M UTC") (tsFetched schedule)
    old = maybe "" (\a -> " (" ++ ago a ++ ")") (age now schedule)
    reason why = case why of
      NotLookedUp -> "; no live reading was made"
      TermOver -> "; the term has ended, so it is not read again"
      LookupFailed detail -> "; a live reading was tried and failed: " ++ detail
    warning
      | isStale now limit schedule = "; older than " ++ spanOf limit ++ ", so seats, status and meeting times may have changed"
      | otherwise = ""

-- | The few words that go beside a seat count, so that no count is read without its date.
seatStamp :: TermSchedule -> String
seatStamp schedule = kind ++ maybe " of unknown date" ((" " ++) . formatTime defaultTimeLocale "%Y-%m-%d %H:%M UTC") (tsFetched schedule)
  where kind = case tsBasis schedule of
          Live -> "live, read"
          Saved _ -> "snapshot of"

ago :: NominalDiffTime -> String
ago a
  | a < 90 = "just now"
  | otherwise = spanOf a ++ " ago"

spanOf :: NominalDiffTime -> String
spanOf a
  | s < 3600 = count (s `div` 60) "minute"
  | s < 48 * 3600 = count (s `div` 3600) "hour"
  | otherwise = count (s `div` 86400) "day"
  where
    s = max 0 (floor a) :: Integer
    count n unit = show n ++ " " ++ unit ++ (if n == 1 then "" else "s")

-- | 'describeReading' for a program: the same facts, each under its own name.
readingValue :: UTCTime -> NominalDiffTime -> TermSchedule -> Value
readingValue now limit schedule = object
  [ "term" .= tsTerm schedule
  , "basis" .= (case tsBasis schedule of Live -> "live"; Saved _ -> "saved" :: String)
  , "not_live_because" .= (case tsBasis schedule of
      Live -> Nothing
      Saved NotLookedUp -> Just ("no live reading was made" :: String)
      Saved TermOver -> Just "the term has ended"
      Saved (LookupFailed detail) -> Just ("a live reading failed: " ++ detail))
  , "fetched" .= fmap (formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ") (tsFetched schedule)
  , "age_seconds" .= fmap (\a -> floor a :: Integer) (age now schedule)
  , "stale" .= isStale now limit schedule
  , "source" .= tsSource schedule
  , "description" .= describeReading now limit schedule
  ]

-- | A section that is not what the snapshot said it was. Seat counts are left out: nearly every one
-- moves, and a count is shown with its own date wherever it is shown.
data SectionChange
  = StatusChanged String String String String   -- ^ course, CRN, the snapshot's status, today's
  | TimesChanged String String String String    -- ^ course, CRN, the snapshot's meetings, today's
  | SectionAdded String String String           -- ^ course, CRN, today's status
  | SectionGone String String String            -- ^ course, CRN, the snapshot's status
  deriving (Eq, Show)

sectionsByCrn :: TermSchedule -> M.Map String (Offering, Section)
sectionsByCrn schedule = M.fromList [(secCrn s, (o, s)) | o <- tsOfferings schedule, s <- ofSections o, not (null (secCrn s))]

meetingText :: Section -> String
meetingText s = intercalate "; " (nub [unwords (filter (not . null) [mType m, mRaw m]) | m <- secMeetings s])

-- | The snapshot against a later reading of the same term, in course and CRN order.
sectionChanges :: TermSchedule -> TermSchedule -> [SectionChange]
sectionChanges saved live = sortOn place (concatMap changed (M.toList was) ++ added)
  where
    was = sectionsByCrn saved
    is = sectionsByCrn live
    changed (crn, (o, s)) = case M.lookup crn is of
      Nothing -> [SectionGone (ofId o) crn (secStatus s)]
      Just (_, s') ->
        [StatusChanged (ofId o) crn (secStatus s) (secStatus s') | secStatus s /= secStatus s']
          ++ [TimesChanged (ofId o) crn (meetingText s) (meetingText s') | meetingText s /= meetingText s']
    added = [SectionAdded (ofId o) crn (secStatus s) | (crn, (o, s)) <- M.toList is, not (M.member crn was)]
    place c = case c of
      StatusChanged course crn _ _ -> (course, crn)
      TimesChanged course crn _ _ -> (course, crn)
      SectionAdded course crn _ -> (course, crn)
      SectionGone course crn _ -> (course, crn)

-- | @\"ETHN 5 CRN 31648: snapshot Open, live Waitlist\"@.
renderChange :: SectionChange -> String
renderChange c = case c of
  StatusChanged course crn before after -> course ++ " CRN " ++ crn ++ ": snapshot " ++ before ++ ", live " ++ after
  TimesChanged course crn before after -> course ++ " CRN " ++ crn ++ ": snapshot met " ++ orNone before ++ ", live meets " ++ orNone after
  SectionAdded course crn status -> course ++ " CRN " ++ crn ++ ": not in the snapshot, live " ++ status
  SectionGone course crn status -> course ++ " CRN " ++ crn ++ ": snapshot " ++ status ++ ", no longer listed"
  where orNone t = if null t then "(nothing listed)" else t

-- | What a lookup of named sections and courses found in one reading of a term.
data SectionCheck = SectionCheck
  { scReading :: String                     -- ^ the reading, as 'describeReading' puts it
  , scFound   :: [(Offering, Section)]      -- ^ the sections asked for, in course and CRN order
  , scChanges :: [SectionChange]            -- ^ how those sections differ from the snapshot, when the reading is live
  , scMissing :: [String]                   -- ^ CRNs and course codes this reading does not list
  }

-- | Look up sections by CRN, and every section of the named courses. @saved@ is the snapshot the
-- reading replaced, when it replaced one: the differences reported are for the sections found only.
checkSections :: String -> TermSchedule -> Maybe TermSchedule -> [String] -> [String] -> SectionCheck
checkSections reading current saved crns courses = SectionCheck
  { scReading = reading
  , scFound = found
  , scChanges = [c | Just before <- [saved], c <- sectionChanges before current, crnOf c `elem` foundCrns || crnOf c `elem` wanted]
  , scMissing = [crn | crn <- wanted, crn `notElem` foundCrns, crn `notElem` goneCrns]
             ++ [course | course <- named, course `notElem` map (code . ofId . fst) found]
  }
  where
    wanted = nub (map (filter (not . isSpace)) crns)
    named = nub (map code courses)
    code = unwords . words . map toUpper
    found = sortOn (\(o, s) -> (ofId o, secCrn s))
      [ (o, s) | o <- tsOfferings current, s <- ofSections o, secCrn s `elem` wanted || code (ofId o) `elem` named ]
    foundCrns = map (secCrn . snd) found
    -- a CRN the snapshot had and today's page does not is a change, reported as one, not a miss
    goneCrns = [crn | Just before <- [saved], SectionGone _ crn _ <- sectionChanges before current]
    crnOf c = case c of
      StatusChanged _ crn _ _ -> crn
      TimesChanged _ crn _ _ -> crn
      SectionAdded _ crn _ -> crn
      SectionGone _ crn _ -> crn

renderCheck :: SectionCheck -> String
renderCheck check = unlines $
  ["schedule data: " ++ scReading check]
    ++ concat
         [ [ ofId o ++ "  " ++ ofTitle o ++ "  [" ++ ofUnitsRaw o ++ "]  " ++ secName s ++ "  CRN " ++ secCrn s
           , "   " ++ secStatus s ++ (if null (secSeats s) then "" else " (" ++ secSeats s ++ ")")
           , "   " ++ secModality s
           ]
             ++ [ "   " ++ unwords (filter (not . null) [mType m, mRaw m]) ++ (if null (mRoom m) then "" else "  room " ++ mRoom m)
                | m <- secMeetings s ]
             ++ [ "   " ++ note | let note = timeNote s, not (null note) ]
         | (o, s) <- scFound check ]
    ++ (if null (scChanges check) then [] else "changed since the saved snapshot:" : map (("   " ++) . renderChange) (scChanges check))
    ++ (if null (scMissing check) then [] else ["not listed in this reading: " ++ intercalate ", " (scMissing check)])

checkValue :: SectionCheck -> Value
checkValue check = object
  [ "sections" .=
      [ object
          [ "course" .= ofId o, "title" .= ofTitle o, "units" .= (fromRational (ofUnits o) :: Double)
          , "crn" .= secCrn s, "section" .= secName s, "status" .= secStatus s, "seats" .= secSeats s
          , "modality" .= secModality s
          , "meetings" .= [object ["type" .= mType m, "when" .= mRaw m, "room" .= mRoom m] | m <- secMeetings s]
          , "time_note" .= timeNote s
          ]
      | (o, s) <- scFound check ]
  , "changed_since_snapshot" .= map renderChange (scChanges check)
  , "not_listed" .= scMissing check
  ]
