{-# LANGUAGE OverloadedStrings #-}
-- | Foothill class-schedule snapshot (data/schedule-*.json) as typed values, plus meeting-time logic.
module Schedule
  ( Day (..)
  , Meeting (..)
  , Section (..)
  , Offering (..)
  , TermSchedule (..)
  , Basis (..)
  , WhySaved (..)
  , loadSchedule
  , loadTermSchedule
  , parseMeeting
  , parseMeetingInRoom
  , parseUnits
  , parseDates
  , TimePattern (..)
  , Overlap (..)
  , sectionTime
  , sectionOverlap
  , sectionsConflict
  , timeNote
  , meetingDays
  , daysOf
  , SeatFigures (..)
  , seatFigures
  , openSeats
  ) where

import Data.Aeson (FromJSON (..), eitherDecodeFileStrict, withObject, (.:), (.:?), (.!=))
import Data.Time (UTCTime, defaultTimeLocale, parseTimeM)
import Data.Char (isDigit, isSpace, toLower)
import Data.List (nub)
import Numeric (readFloat)

data Day = Mon | Tue | Wed | Thu | Fri | Sat | Sun deriving (Eq, Ord, Show, Enum, Bounded)

data Meeting = Meeting
  { mType :: String
  , mRoom :: String             -- raw "room" ("Online", "5613", ...); "" when absent
  , mDays :: [Day]
  , mTime :: Maybe (Int, Int)   -- minutes since midnight, start/end
  , mRaw  :: String
  } deriving (Eq, Show)

data Section = Section
  { secName     :: String
  , secCrn      :: String
  , secStatus   :: String       -- Open / Waitlist / Closed
  , secSeats    :: String
  , secModality :: String
  , secDates    :: (Int, Int)   -- yyyymmdd start/end
  , secMeetings :: [Meeting]
  } deriving (Eq, Show)

data Offering = Offering
  { ofId              :: String
  , ofTitle           :: String
  , ofUnits           :: Rational
  , ofUnitsRaw        :: String   -- raw "units" text, so "0 units" differs from a parse failure
  , ofTransferability :: String   -- raw "transferability" ("Both", "CSU", "None", "Pending", "")
  , ofPrereq          :: String
  , ofCoreq           :: String
  , ofAdvisory        :: String
  , ofSections        :: [Section]
  } deriving (Eq, Show)

-- | How a term's schedule was read. A saved snapshot says why it is not a live reading, because the
-- two reasons mean different things to a student: one is "nobody looked", the other "we could not".
data Basis
  = Live             -- ^ read from the college's own schedule page for this request
  | Saved WhySaved   -- ^ the snapshot kept with the data files
  deriving (Eq, Show)

data WhySaved
  = NotLookedUp           -- ^ no live reading was asked for
  | TermOver              -- ^ the term has ended: its seats no longer change, so nothing is looked up
  | LookupFailed String   -- ^ a live reading was tried and did not come back; the reason, without the request
  deriving (Eq, Show)

-- | One term's class schedule, and what is known about when and how it was read.
data TermSchedule = TermSchedule
  { tsTerm      :: String          -- ^ @\"2027W\"@; empty when the file does not say
  , tsBasis     :: Basis
  , tsFetched   :: Maybe UTCTime   -- ^ when the college's page was read; 'Nothing' when the file does not say
  , tsSource    :: String          -- ^ the page it was read from
  , tsOfferings :: [Offering]
  } deriving (Eq, Show)

-- | A snapshot document, as "Ingest.Schedule" writes it. Decoded as 'Saved': a caller holding a page
-- it has just fetched says so itself.
instance FromJSON TermSchedule where
  parseJSON = withObject "snapshot" $ \o -> do
    term <- o .:? "term" .!= ""
    fetched <- o .:? "fetched" .!= ""
    source <- o .:? "source" .!= ""
    TermSchedule term (Saved NotLookedUp) (stamp fetched) source <$> o .: "courses"
    where stamp = parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%S%Ez"

instance FromJSON Offering where
  parseJSON = withObject "course" $ \o -> do
    i <- o .: "id"
    t <- o .:? "title" .!= ""
    u <- o .:? "units" .!= ""
    tr <- o .:? "transferability" .!= ""
    p <- o .:? "prerequisite" .!= ""
    co <- o .:? "corequisite" .!= ""
    a <- o .:? "advisory" .!= ""
    s <- o .: "sections"
    pure (Offering i t (parseUnits u) u tr p co a s)

instance FromJSON Section where
  parseJSON = withObject "section" $ \o -> do
    n <- o .:? "section" .!= ""
    c <- o .:? "crn" .!= ""
    st <- o .:? "status" .!= ""
    se <- o .:? "seats" .!= ""
    mo <- o .:? "modality" .!= ""
    d <- o .:? "dates" .!= ""
    ms <- o .:? "meetings" .!= []
    pure (Section n c st se mo (parseDates d) ms)

instance FromJSON Meeting where
  parseJSON = withObject "meeting" $ \o -> do
    ty <- o .:? "type" .!= ""
    rm <- o .:? "room" .!= ""
    w <- o .:? "when" .!= ""
    pure (parseMeetingInRoom rm ty w)

loadSchedule :: FilePath -> IO [Offering]
loadSchedule = fmap tsOfferings . loadTermSchedule

-- | A snapshot file with its own account of where and when it was read.
loadTermSchedule :: FilePath -> IO TermSchedule
loadTermSchedule f = eitherDecodeFileStrict f >>= either (\e -> fail (f ++ ": " ++ e)) pure

-- | "4 units" -> 4, "4.5 units" -> 9/2, "1-3 units" -> 1 (lower bound).
parseUnits :: String -> Rational
parseUnits s = case readFloat (takeWhile (\c -> isDigit c || c == '.') (dropWhile (not . isDigit) s)) of
  [(r, _)] -> r
  _ -> 0

-- | "1/4/2027 - 3/26/2027" -> (20270104, 20270326); unparseable -> whole-year range so it overlaps everything.
parseDates :: String -> (Int, Int)
parseDates s = case words (map (\c -> if c == '-' then ' ' else c) s) of
  [a, b] | Just x <- ymd a, Just y <- ymd b -> (x, y)
  _ -> (0, 99999999)
  where
    ymd str = case splitOn '/' str of
      [m, d, y] | all (all isDigit) [m, d, y], not (null y) -> Just (read y * 10000 + read m * 100 + read d)
      _ -> Nothing

splitOn :: Char -> String -> [String]
splitOn c s = case break (== c) s of
  (a, []) -> [a]
  (a, _ : rest) -> a : splitOn c rest

parseDaysStr :: String -> [Day]
parseDaysStr ('T' : 'h' : r) = Thu : parseDaysStr r
parseDaysStr ('T' : r) = Tue : parseDaysStr r
parseDaysStr ('M' : r) = Mon : parseDaysStr r
parseDaysStr ('W' : r) = Wed : parseDaysStr r
parseDaysStr ('F' : r) = Fri : parseDaysStr r
parseDaysStr ('S' : r) = Sat : parseDaysStr r
parseDaysStr ('U' : r) = Sun : parseDaysStr r
parseDaysStr (_ : r) = parseDaysStr r
parseDaysStr [] = []

-- | "TTh 10:00 AM-12:15 PM", "W 10:00 AM-11:15 AM", "TBA TBA", "ThF TBA"; no room.
parseMeeting :: String -> String -> Meeting
parseMeeting = parseMeetingInRoom ""

-- | 'parseMeeting' for a meeting held in the given room.
parseMeetingInRoom :: String -> String -> String -> Meeting
parseMeetingInRoom room ty raw = Meeting ty room days time raw
  where
    (dayTok, rest) = break isSpace (dropWhile isSpace raw)
    days = if dayTok == "TBA" then [] else nub (parseDaysStr dayTok)
    time = case splitOn '-' (dropWhile isSpace rest) of
      [a, b] -> (,) <$> clock a <*> clock b
      _ -> Nothing
    clock str = case words str of
      [hm, ap] -> case splitOn ':' hm of
        [h, m] | all isDigit h, all isDigit m, not (null h), not (null m) ->
          let h24 = read h `mod` 12 + (if ap == "PM" then 12 else 0)
          in Just (h24 * 60 + read m)
        _ -> Nothing
      _ -> Nothing

meetingDays :: Meeting -> [Day]
meetingDays = mDays

daysOf :: Section -> [Day]
daysOf = nub . concatMap mDays . secMeetings

-- | What can be said about when a section meets.
--
-- A schedule snapshot carries three different things that all look like "no time":
--
--  [@Timed@] every meeting prints days and a clock time, so an overlap is a fact.
--  [@Asynchronous@] the section is fully online with no scheduled meeting. It has no meeting time
--    at all, so it cannot collide with anything and must not be treated as if it might.
--  [@TimeUnknown@] the section meets, but the snapshot prints @TBA@ where the time should be. Nothing
--    can be checked. This is not the same as "free": it is reported, never silently assumed away.
data TimePattern = Timed | Asynchronous | TimeUnknown deriving (Eq, Show)

-- | The result of comparing two sections' times: they do collide, they provably do not, or one of
-- them did not publish a time and nobody can say.
data Overlap = Clear | Unknown | Clash deriving (Eq, Show)

-- | Is this modality one with no scheduled meeting at all? Checked on whole words, because
-- \"asynchronous\" contains \"synchronous\": \"Fully Online synch and async\" is not asynchronous-only.
asyncOnly :: String -> Bool
asyncOnly modality = any (`elem` ws) ["async", "asynchronous"] && not (any (`elem` ws) ["synch", "synchronous"])
  where ws = words (map toLower (map (\c -> if c == '-' then ' ' else c) modality))

sectionTime :: Section -> TimePattern
sectionTime sec
  | not (null ms), all (\m -> mTime m /= Nothing) ms = Timed
  | asyncOnly (secModality sec) = Asynchronous
  | null ms = Asynchronous   -- nothing scheduled and nothing claimed: there is no meeting to collide with
  | otherwise = TimeUnknown
  where ms = secMeetings sec

-- | One line about a section's time, for a plan a human reads. Empty when the times are published
-- and checked.
timeNote :: Section -> String
timeNote sec = case sectionTime sec of
  Timed -> ""
  Asynchronous -> "no meeting time: " ++ secModality sec ++ ", so it cannot clash with anything"
  TimeUnknown -> "meeting time not published (TBA): conflicts with this section could NOT be checked"

-- | Two sections' times compared. Date ranges that do not overlap are 'Clear' whatever the times
-- say. 'Asynchronous' sections have no meeting time, so they never clash and never make a plan
-- unverifiable. A section whose time is TBA is 'Unknown' against anything it could share a day
-- with -- which is anything, when it does not even print days.
sectionOverlap :: Section -> Section -> Overlap
sectionOverlap a b
  | not datesOverlap = Clear
  | sectionsConflict a b = Clash
  | ta == Asynchronous || tb == Asynchronous = Clear
  | ta == TimeUnknown || tb == TimeUnknown, couldShareADay = Unknown
  | otherwise = Clear
  where
    (ta, tb) = (sectionTime a, sectionTime b)
    (s1, e1) = secDates a
    (s2, e2) = secDates b
    datesOverlap = s1 <= e2 && s2 <= e1
    da = daysOf a
    db = daysOf b
    couldShareADay = null da || null db || any (`elem` db) da

-- | A section's seat line as the numbers it prints.
data SeatFigures = SeatFigures
  { sfOpen         :: Int
  , sfCapacity     :: Int
  , sfWaitOpen     :: Int
  , sfWaitCapacity :: Int
  } deriving (Eq, Show)

-- | "3 of 40 seats open; 10 of 10 waitlist seats open" as numbers. A count may be negative: the
-- schedule prints an over-enrolled section as "-1 of 40".
seatFigures :: String -> Maybe SeatFigures
seatFigures s = case break (== ';') s of
  (seats, _ : waitlist) -> do
    (a, b) <- figures "seats" seats
    (c, d) <- figures "waitlist" waitlist
    Just (SeatFigures a b c d)
  _ -> Nothing
  where
    figures :: String -> String -> Maybe (Int, Int)
    figures kind part = case words part of
      a : "of" : b : k : _ | k == kind -> (,) <$> int a <*> int b
      _ -> Nothing
    int w = case w of
      '-' : ds | isNumber ds -> Just (negate (read ds))
      ds | isNumber ds -> Just (read ds)
      _ -> Nothing
    isNumber ds = not (null ds) && all isDigit ds

-- | The seats a section still has, never below none; Nothing when its seat line prints no figures.
openSeats :: Section -> Maybe Int
openSeats = fmap (max 0 . sfOpen) . seatFigures . secSeats

-- | Two sections conflict when their published times say they do. A time nobody published is not a
-- conflict -- see 'sectionOverlap' for what it is instead. Kept as its own cheap test because the
-- planner calls it in its inner loop; 'sectionOverlap' is for reporting.
sectionsConflict :: Section -> Section -> Bool
sectionsConflict a b = datesOverlap && or [clash x y | x <- secMeetings a, y <- secMeetings b]
  where
    (s1, e1) = secDates a
    (s2, e2) = secDates b
    datesOverlap = s1 <= e2 && s2 <= e1
    clash x y = case (mTime x, mTime y) of
      (Just (a1, a2), Just (b1, b2)) -> any (`elem` mDays y) (mDays x) && a1 < b2 && b1 < a2
      _ -> False
