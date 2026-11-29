{-# LANGUAGE OverloadedStrings #-}
-- | Foothill class-schedule snapshot (data/schedule-*.json) as typed values, plus meeting-time logic.
module Schedule
  ( Day (..)
  , Meeting (..)
  , Section (..)
  , Offering (..)
  , loadSchedule
  , parseMeeting
  , parseUnits
  , parseDates
  , sectionsConflict
  , meetingDays
  , daysOf
  ) where

import Data.Aeson (FromJSON (..), eitherDecodeFileStrict, withObject, (.:), (.:?), (.!=))
import Data.Char (isDigit, isSpace)
import Data.List (nub)
import Numeric (readFloat)

data Day = Mon | Tue | Wed | Thu | Fri | Sat | Sun deriving (Eq, Ord, Show, Enum, Bounded)

data Meeting = Meeting
  { mType :: String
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
  { ofId       :: String
  , ofTitle    :: String
  , ofUnits    :: Rational
  , ofPrereq   :: String
  , ofCoreq    :: String
  , ofAdvisory :: String
  , ofSections :: [Section]
  } deriving (Eq, Show)

newtype Snapshot = Snapshot [Offering]

instance FromJSON Snapshot where
  parseJSON = withObject "snapshot" $ \o -> Snapshot <$> o .: "courses"

instance FromJSON Offering where
  parseJSON = withObject "course" $ \o -> do
    i <- o .: "id"
    t <- o .:? "title" .!= ""
    u <- o .:? "units" .!= ""
    p <- o .:? "prerequisite" .!= ""
    co <- o .:? "corequisite" .!= ""
    a <- o .:? "advisory" .!= ""
    s <- o .: "sections"
    pure (Offering i t (parseUnits u) p co a s)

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
    w <- o .:? "when" .!= ""
    pure (parseMeeting ty w)

loadSchedule :: FilePath -> IO [Offering]
loadSchedule f = do
  r <- eitherDecodeFileStrict f
  case r of
    Left e -> fail (f ++ ": " ++ e)
    Right (Snapshot os) -> pure os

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

-- | "TTh 10:00 AM-12:15 PM", "W 10:00 AM-11:15 AM", "TBA TBA", "ThF TBA".
parseMeeting :: String -> String -> Meeting
parseMeeting ty raw = Meeting ty days time raw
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

-- | Two sections conflict when their date ranges overlap and some timed meetings share a day and overlap in time.
sectionsConflict :: Section -> Section -> Bool
sectionsConflict a b = datesOverlap && or [meetClash x y | x <- secMeetings a, y <- secMeetings b]
  where
    (s1, e1) = secDates a
    (s2, e2) = secDates b
    datesOverlap = s1 <= e2 && s2 <= e1
    meetClash x y = case (mTime x, mTime y) of
      (Just (a1, a2), Just (b1, b2)) -> any (`elem` mDays y) (mDays x) && a1 < b2 && b1 < a2
      _ -> False
