{-# LANGUAGE OverloadedStrings #-}
-- | Every section a student could still add in one term, per unmet requirement slot.
--
-- "Planner" answers "what should I take": one plan, chosen by weight. This answers the question a
-- student asks when that plan's section is gone: "what else is there". Nothing is ranked and nothing
-- is searched. Each section of each course that fills an asked slot is either an option or is excluded
-- with its reasons; none is dropped unsaid, except high-school dual-enrollment sections, which are
-- only counted.
--
-- A section is compared with the sections already chosen and the avoided windows, never with the other
-- sections listed: two options of one answer may clash with each other.
--
-- A registered section fills the slots "Planner" credits it with, and a slot it covers needs nothing
-- added: it is said to be covered, and its sections are listed only when the slot is asked for by id.
module Options
  ( OptionsQuery (..)
  , OptionsResult (..)
  , SlotOptions (..)
  , CourseOptions (..)
  , SectionOption (..)
  , Excluded (..)
  , Reason (..)
  , TimeCheck (..)
  , Against (..)
  , Chosen (..)
  , TimeWindow (..)
  , SeatFigures (..)
  , findOptions
  , renderOptions
  , optionsValue
  , renderOutline
  , outlineValue
  , parseTimeWindow
  , windowLabel
  , seatFigures
  , fullSections
  , reasonCode
  , reasonText
  , prereqNote
  , timeCheckText
  ) where

import Data.Aeson (Value, object, (.=))
import qualified Data.Aeson.Key as Key
import Data.Aeson.Types (Pair)
import Data.Char (isDigit, isSpace, toLower, toUpper)
import Data.Either (partitionEithers)
import Data.List (intercalate, isPrefixOf, nub, sortOn)
import qualified Data.Set as S
import Data.Text (Text)

import Commitment (Committed (..), Standing (..))
import Plan.Adapt (isDualEnrollmentSection)
import Planner (Config (..), Fill (..), SlotInst (..), heldFills)
import PlanReport (fmtU)
import Prereq (PrereqStatus (..), prereqStatus)
import Requirements (Prefs, Slot (..))
import Schedule

-- Query ------------------------------------------------------------------------------------------------

-- | Days and a span of the clock to keep free, every week of the term.
data TimeWindow = TimeWindow
  { twDays  :: [Day]
  , twStart :: Int   -- minutes since midnight
  , twEnd   :: Int
  } deriving (Eq, Show)

data OptionsQuery = OptionsQuery
  { oqSlots           :: [Slot]           -- requirement slots still unmet
  , oqPrefs           :: Prefs            -- the planner's, for which slots a registered section fills
  , oqHeld            :: S.Set String     -- course codes held now, for prerequisites
  , oqOfferings       :: [Offering]       -- the one term's schedule
  , oqChosen          :: [Committed]      -- sections already chosen; either standing keeps its times busy
  , oqAvoid           :: [TimeWindow]     -- further times to keep free
  , oqOnly            :: Maybe [String]   -- slot ids to answer for; Nothing: every unmet slot
  , oqWaitlist        :: Bool             -- do waitlist sections count as options? Open ones always do
  , oqUnitCap         :: Maybe Double     -- units a term may carry
  , oqHighSchoolRooms :: S.Set Text       -- rooms that mark a section as high-school dual enrollment
  , oqReading         :: String           -- the reading of the schedule, as 'Freshness.describeReading' puts it
  , oqSeatSource      :: String           -- the few words beside each seat count ('Freshness.seatStamp')
  }

-- | "TTh 13:30-15:45" or "TTh 1:30 PM-3:45 PM". A window is typed by a person, so unlike a snapshot's
-- meeting it is refused when it does not read exactly: a guessed time would hide a clash.
parseTimeWindow :: String -> Either String TimeWindow
parseTimeWindow raw
  | null days || concatMap dayLetters days /= dayTok =
      bad "the days are written with the schedule's letters M T W Th F S U, as in TTh"
  | otherwise = case break (== '-') rest of
      (a, _ : b) -> case (clock a, clock b) of
        (Just (formA, start), Just (formB, end))
          | formA /= formB -> bad "both times are written the same way, as in 13:30-15:45 or 1:30 PM-3:45 PM"
          | start >= end -> bad "the end time is not after the start time"
          | otherwise -> Right (TimeWindow days start end)
        _ -> bad form
      _ -> bad form
  where
    (dayTok, rest) = break isSpace (trim raw)
    days = mDays (parseMeeting "" dayTok)
    bad why = Left ("time window \"" ++ raw ++ "\": " ++ why)
    form = "the time is written as in 13:30-15:45 or 1:30 PM-3:45 PM"
    -- (written with AM or PM?, minutes since midnight)
    clock :: String -> Maybe (Bool, Int)
    clock str = case words str of
      [hm] -> (,) False <$> hourMinute 0 23 hm
      [hm, ap]
        | map toUpper ap == "AM" -> (,) True . (`mod` 720) <$> hourMinute 1 12 hm
        | map toUpper ap == "PM" -> (,) True . (+ 720) . (`mod` 720) <$> hourMinute 1 12 hm
      _ -> Nothing
    hourMinute :: Int -> Int -> String -> Maybe Int
    hourMinute lo hi hm = case break (== ':') hm of
      (h, _ : m) | digits h, digits m, length m == 2, read h >= lo, read h <= hi, read m < (60 :: Int) -> Just (read h * 60 + read m)
      _ -> Nothing
    digits s = not (null s) && length s <= 2 && all isDigit s

dayLetters :: Day -> String
dayLetters d = case d of
  Mon -> "M"
  Tue -> "T"
  Wed -> "W"
  Thu -> "Th"
  Fri -> "F"
  Sat -> "S"
  Sun -> "U"

-- | "TTh 13:30-15:45": always the 24-hour form, so a window read differently than meant shows.
windowLabel :: TimeWindow -> String
windowLabel w = concatMap dayLetters (twDays w) ++ " " ++ hhmm (twStart w) ++ "-" ++ hhmm (twEnd w)

hhmm :: Int -> String
hhmm t = two (t `div` 60) ++ ":" ++ two (t `mod` 60)
  where two n = (if n < 10 then "0" else "") ++ show n

-- | A window as a section meeting then all year, so the schedule's own overlap test reads it.
windowSection :: TimeWindow -> Section
windowSection w = Section "" "" "" "" "" (parseDates "") [Meeting "" "" (twDays w) (Just (twStart w, twEnd w)) (windowLabel w)]

-- Result -----------------------------------------------------------------------------------------------

-- | A section already chosen, as a result names it.
data Chosen = Chosen
  { chCourse   :: String
  , chCrn      :: String
  , chStanding :: Standing
  } deriving (Eq, Show)

-- | What a section's time was compared with.
data Against = AgainstSection Chosen | AgainstWindow TimeWindow deriving (Eq, Show)

-- | What is known about an option's time against everything chosen and avoided.
data TimeCheck
  = CheckedClear           -- ^ the published times were compared and none collide
  | CannotClash            -- ^ no meeting time at all: fully online, asynchronous
  | NotChecked [Against]   -- ^ a time is TBA, so these could not be compared; empty: there was nothing to compare yet
  deriving (Eq, Show)

data Reason
  = Closed                  -- ^ no seat and no waitlist place
  | WaitlistOnly            -- ^ full with waitlist places, and waitlist sections were not asked for
  | NoCapacity              -- ^ "0 of 0 seats": nothing to enroll in, whatever the status says
  | StatusUnknown           -- ^ the schedule printed no status, or one that is not read
  | TimeClash Against
  | PrereqNotMet [String]   -- ^ the codes the prerequisite names, none of them held
  | AlreadyChosen Chosen    -- ^ the student holds a section of this course; alone when present
  deriving (Eq, Show)

data SectionOption = SectionOption
  { opSection :: Section
  , opTime    :: TimeCheck
  } deriving (Eq, Show)

data Excluded = Excluded
  { exSection :: Section
  , exReasons :: [Reason]   -- every reason that applies, never empty
  } deriving (Eq, Show)

-- | One course under one slot: the sections that could be added, and the ones that could not.
data CourseOptions = CourseOptions
  { coId         :: String
  , coTitle      :: String
  , coUnits      :: Rational
  , coPrereq     :: PrereqStatus
  , coPrereqText :: String     -- the catalog's prerequisite, as printed
  , coCoreq      :: String     -- the catalog's corequisite, as printed; not checked
  , coAlsoFills  :: [String]   -- ids of the other asked slots this course fills
  , coHeldNow    :: Bool       -- among the codes held now, though its slot is unmet
  , coOverCap    :: Bool       -- it has an option, and adding it takes the registered units over the cap
  , coOptions    :: [SectionOption]
  , coExcluded   :: [Excluded]
  } deriving (Eq, Show)

data SlotOptions = SlotOptions
  { soId             :: String
  , soLabel          :: String
  , soCount          :: Int                -- courses the slot still needs
  , soCovered        :: [Chosen]           -- registered sections that fill it, one for each course they supply
  , soCourses        :: [CourseOptions]
  , soDualEnrollment :: Int                -- high-school sections left out, counted and not listed
  } deriving (Eq, Show)

data OptionsResult = OptionsResult
  { orReading              :: String
  , orSeatSource           :: String
  , orWaitlist             :: Bool
  , orRegisteredUnits      :: Rational
  , orUnitsIfWaitlistOpens :: Rational
  , orUnitCap              :: Maybe Double
  , orChosen               :: [Chosen]
  , orAvoid                :: [TimeWindow]
  , orUnknownSlots         :: [String]     -- asked ids that are not among the unmet slots
  , orSlots                :: [SlotOptions]
  } deriving (Eq, Show)

-- Finding ----------------------------------------------------------------------------------------------

findOptions :: OptionsQuery -> OptionsResult
findOptions q = OptionsResult
  { orReading = oqReading q
  , orSeatSource = oqSeatSource q
  , orWaitlist = oqWaitlist q
  , orRegisteredUnits = registered
  , orUnitsIfWaitlistOpens = registered + unitsOf Waitlisted
  , orUnitCap = oqUnitCap q
  , orChosen = map chosen (oqChosen q)
  , orAvoid = oqAvoid q
  , orUnknownSlots = [i | Just ids <- [oqOnly q], i <- nub ids, i `notElem` map slId (oqSlots q)]
  , orSlots = map slotOptions asked
  }
  where
    asked = case oqOnly q of
      Nothing -> oqSlots q
      Just ids -> [s | s <- oqSlots q, slId s `elem` ids]
    askedCodes = [(slId s, S.fromList (slCodes s)) | s <- asked]
    chosen c = Chosen (ofId (cdOffer c)) (secCrn (cdSection c)) (cdStanding c)
    unitsOf standing = sum [ofUnits (cdOffer c) | c <- oqChosen q, cdStanding c == standing]
    registered = unitsOf Registered
    -- everything whose time is taken, with the name a clash is reported under
    busy = [(AgainstSection (chosen c), cdSection c) | c <- oqChosen q]
      ++ [(AgainstWindow w, windowSection w) | w <- oqAvoid q]
    dual = isDualEnrollmentSection (oqHighSchoolRooms q)
    -- (slot id, the registered section that fills one of its courses), as the planner credits them
    covering =
      [ (slId (siSlot (fiSlot f)), c)
      | f <- heldFills Config { cfgSlots = oqSlots q, cfgPrefs = oqPrefs q, cfgHeld = oqHeld q
                              , cfgOfferings = [[]], cfgCommitted = [(0, c) | c <- oqChosen q] }
      , c <- take 1 [chosen c | c <- oqChosen q, cdStanding c == Registered, ofId (cdOffer c) == fiCourse f] ]

    slotOptions s = SlotOptions
      { soId = slId s
      , soLabel = slLabel s
      , soCount = slCount s
      , soCovered = [c | (i, c) <- covering, i == slId s]
      , soCourses = [courseOptions (slId s) o | o <- matching, not (all dual (ofSections o))]
      , soDualEnrollment = length [() | o <- matching, sec <- ofSections o, dual sec]
      }
      where
        codes = S.fromList (slCodes s)
        -- the planner's test for a course that can fill a slot
        matching = sortOn ofId [o | o <- oqOfferings q, ofId o `S.member` codes, ofUnits o > 0]

    courseOptions slot o = CourseOptions
      { coId = ofId o
      , coTitle = ofTitle o
      , coUnits = ofUnits o
      , coPrereq = prereq
      , coPrereqText = ofPrereq o
      , coCoreq = ofCoreq o
      , coAlsoFills = [i | (i, codes) <- askedCodes, i /= slot, ofId o `S.member` codes]
      , coHeldNow = ofId o `S.member` oqHeld q
      , coOverCap = not (null options) && maybe False (fromRational (registered + ofUnits o) >) (oqUnitCap q)
      , coOptions = sortOn (\op -> (statusOf (opSection op) /= "open", secCrn (opSection op))) options
      , coExcluded = sortOn (secCrn . exSection) excluded
      }
      where
        prereq = prereqStatus (oqHeld q) (ofPrereq o)
        mine = [c | c <- map chosen (oqChosen q), chCourse c == ofId o]
        (excluded, options) = partitionEithers [judge sec | sec <- ofSections o, not (dual sec)]
        judge sec = case reasons of
          [] -> Right (SectionOption sec timeCheck)
          _ -> Left (Excluded sec reasons)
          where
            -- the held section itself is named as such; any other section of the course names the one held
            reasons = case [c | c <- mine, chCrn c == secCrn sec] ++ mine of
              c : _ -> [AlreadyChosen c]
              [] -> seatReasons (oqWaitlist q) sec
                ++ [TimeClash a | (a, Clash) <- overlaps]
                ++ [PrereqNotMet cs | PrUnmet cs <- [prereq]]
            overlaps = [(a, sectionOverlap sec b) | (a, b) <- busy]
            timeCheck = case [a | (a, Unknown) <- overlaps] of
              [] | sectionTime sec == Asynchronous -> CannotClash
                 -- nothing is chosen to compare a TBA time with, and nothing chosen later could be either
                 | sectionTime sec == TimeUnknown, null busy -> NotChecked []
                 | otherwise -> CheckedClear
              unchecked -> NotChecked unchecked

statusOf :: Section -> String
statusOf = map toLower . trim . secStatus

-- | Why a section's seats rule it out, if they do. "0 of 0 seats" is read before the status, as
-- "Plan.Adapt" reads it: there is nothing to enroll in.
seatReasons :: Bool -> Section -> [Reason]
seatReasons waitlistAsked sec
  | "0 of 0 seats" `isPrefixOf` trim (secSeats sec) = [NoCapacity]
  | otherwise = case statusOf sec of
      "open" -> []
      "waitlist" -> [WaitlistOnly | not waitlistAsked]
      "closed" -> [Closed]
      _ -> [StatusUnknown]

trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

-- | A slot's sections that are full: (course, section) for each one excluded for its seats.
fullSections :: SlotOptions -> [(String, Section)]
fullSections s =
  [ (coId c, exSection e)
  | c <- soCourses s, e <- coExcluded c, any (`elem` [Closed, WaitlistOnly, NoCapacity]) (exReasons e) ]

optionCount :: SlotOptions -> Int
optionCount = sum . map (length . coOptions) . soCourses

-- | The courses a slot needs beyond the registered sections that fill it.
stillNeeded :: SlotOptions -> Int
stillNeeded s = max 0 (soCount s - length (soCovered s))

-- | A slot the registered sections fill by themselves: nothing has to be added for it.
isCovered :: SlotOptions -> Bool
isCovered s = stillNeeded s == 0 && not (null (soCovered s))

-- Words ------------------------------------------------------------------------------------------------

reasonCode :: Reason -> String
reasonCode reason = case reason of
  Closed -> "closed"
  WaitlistOnly -> "waitlist-only"
  NoCapacity -> "no-capacity"
  StatusUnknown -> "status-unknown"
  TimeClash _ -> "time-clash"
  PrereqNotMet _ -> "prerequisite-not-met"
  AlreadyChosen _ -> "already-chosen"

-- | One reason in words, given the seat source, the course and the section it is about.
reasonText :: String -> String -> Section -> Reason -> String
reasonText source course sec reason = case reason of
  Closed -> "closed: " ++ seatsShown source sec
  WaitlistOnly -> "full, waitlist only, and waitlist sections were not asked for: " ++ seatsShown source sec
  NoCapacity -> "no seats to take: " ++ seatsShown source sec
  StatusUnknown
    | null (statusOf sec) -> "the schedule prints no status for it, so it is not known to be open"
    | otherwise -> "its status \"" ++ secStatus sec ++ "\" is not Open, Waitlist or Closed"
  TimeClash a -> "time clash with " ++ againstText a
  PrereqNotMet codes -> "prerequisite not met: " ++ requires course codes
  AlreadyChosen c
    | chCrn c == secCrn sec -> "already chosen: this section is " ++ standingWord (chStanding c)
    | otherwise -> "already chosen: " ++ course ++ " is " ++ standingWord (chStanding c) ++ " in CRN " ++ chCrn c

-- | "ENGR 11 requires MATH 1B". Several codes are every one the unmet clauses name, and none is held.
requires :: String -> [String] -> String
requires course codes = case codes of
  [one] -> course ++ " requires " ++ one
  _ -> course ++ " requires " ++ intercalate ", " codes ++ ": none of them is held"

againstText :: Against -> String
againstText against = case against of
  AgainstSection c -> "CRN " ++ chCrn c ++ " (" ++ chCourse c ++ ", " ++ standingWord (chStanding c) ++ ")"
  AgainstWindow w -> "the avoided window " ++ windowLabel w

standingWord :: Standing -> String
standingWord Registered = "registered"
standingWord Waitlisted = "waitlisted"

-- | The seat count with where it comes from beside it: a count is only as good as its source.
seatsShown :: String -> Section -> String
seatsShown source sec = (if null (trim (secSeats sec)) then "no seat figures" else secSeats sec) ++ " [" ++ source ++ "]"

-- | "none listed", "met (...)", "CHECK - ...", or "NOT MET - ..." for a course whose sections are all excluded.
prereqNote :: CourseOptions -> String
prereqNote c = case coPrereq c of
  PrOK | null (words (coPrereqText c)) -> "none listed"
       | otherwise -> "met (" ++ coPrereqText c ++ ")"
  PrCheck t -> "CHECK - " ++ t
  PrUnmet codes -> "NOT MET - " ++ requires (coId c) codes

timeCheckCode :: TimeCheck -> String
timeCheckCode check = case check of
  CheckedClear -> "clear"
  CannotClash -> "cannot-clash"
  NotChecked _ -> "not-checked"

timeCheckText :: Section -> TimeCheck -> String
timeCheckText sec check = case check of
  CheckedClear -> "checked clear of every chosen section and avoided window"
  CannotClash -> timeNote sec
  NotChecked [] -> "could NOT be checked: " ++ own
  NotChecked against
    | sectionTime sec == TimeUnknown -> "could NOT be checked against " ++ names against ++ ": " ++ own
    | otherwise -> "could NOT be checked against " ++ names against ++ ", whose meeting time is not published (TBA)"
  where
    own = "its meeting time is not published (TBA)"
    names = intercalate ", " . map againstText

meetingText :: Meeting -> String
meetingText m = mType m ++ " " ++ mRaw m ++ (if null (mRoom m) then "" else " (" ++ mRoom m ++ ")")

crossNote :: String
crossNote = "each section is checked against the chosen sections and avoided windows only, not against the other sections listed here"

-- Text -------------------------------------------------------------------------------------------------

-- | How much of an answer is spelled out. Every unmet slot of a real record is some two thousand
-- lines in full, more than a reader asked "what could I add" wants; the outline keeps every section
-- that could be added, one line each, and counts the rest by reason.
data Detail = Full | Outline deriving (Eq)

-- | The answer as text, in the manner of 'PlanReport.renderPlan'.
renderOptions :: OptionsResult -> String
renderOptions = renderWith Full

-- | Every section that could be added, one line each; what could not, counted by reason. For an
-- answer over many slots: ask again for a few of them to see each excluded section and why.
renderOutline :: OptionsResult -> String
renderOutline = renderWith Outline

-- | How many excluded sections carry each reason, in the order the reasons are declared. A section
-- with two reasons counts under both.
reasonCounts :: [CourseOptions] -> [(String, Int)]
reasonCounts courses =
  [ (code, n)
  | code <- ["closed", "waitlist-only", "no-capacity", "status-unknown", "time-clash", "prerequisite-not-met", "already-chosen"]
  , let n = length [() | c <- courses, e <- coExcluded c, code `elem` map reasonCode (exReasons e)]
  , n > 0 ]

renderWith :: Detail -> OptionsResult -> String
renderWith detail r = unlines $
  [ "sections that could be added, by unmet requirement"
  , "schedule data: " ++ orReading r
  , "chosen so far: " ++ unitsText registered ++ " units registered"
      ++ (if orUnitsIfWaitlistOpens r /= registered then "; " ++ unitsText (orUnitsIfWaitlistOpens r) ++ " if the waitlisted seats open" else "")
      ++ maybe "" (\cap -> "; cap " ++ fmtU cap) (orUnitCap r)
  ]
  ++ [ "   " ++ chCourse c ++ "  CRN " ++ chCrn c ++ "  " ++ standingWord (chStanding c) | c <- orChosen r ]
  ++ [ "avoiding: " ++ intercalate ", " (map windowLabel (orAvoid r)) | not (null (orAvoid r)) ]
  ++ [ if orWaitlist r then "waitlist sections count as options" else "waitlist sections do not count as options" ]
  ++ [ "! not an unmet requirement slot, so not answered: " ++ unwords (orUnknownSlots r) | not (null (orUnknownSlots r)) ]
  ++ concatMap slotLines (orSlots r)
  ++ [ "", crossNote ]
  ++ [ "this is the outline: name a few slot ids to see every section that cannot be added and the reason for each"
     | detail == Outline ]
  where
    source = orSeatSource r
    registered = orRegisteredUnits r
    unitsText = fmtU . fromRational
    count n one many = show n ++ " " ++ (if n == 1 then one else many)

    slotLines s =
      [ ""
      , "-- " ++ soId s ++ (if soLabel s `elem` ["", soId s] then "" else "  " ++ soLabel s)
          ++ " (needs " ++ show (soCount s) ++ coverage s
          ++ (if hidden s then "" else "; " ++ count (length (filter (not . null . coOptions) (soCourses s))) "course" "courses"
                ++ ", " ++ count (optionCount s) "section" "sections" ++ " could be added")
          ++ ")"
      ]
      ++ [ "   " ++ chCourse c ++ "  CRN " ++ chCrn c ++ "  registered: fills this slot if it is passed" | c <- soCovered s ]
      ++ (if hidden s then [] else
            noOption s
              ++ (case detail of
                    Full -> concatMap courseLines (soCourses s)
                    Outline -> concatMap outlineCourse (filter (not . null . coOptions) (soCourses s)) ++ notAvailable s)
              ++ [ "   " ++ count (soDualEnrollment s) "high-school dual-enrollment section" "high-school dual-enrollment sections" ++ " left out"
                 | soDualEnrollment s > 0 ])

    -- a covered slot needs nothing added, so the outline does not list what could be
    hidden s = detail == Outline && isCovered s
    coverage s
      | null (soCovered s) = ""
      | isCovered s = "; covered by what is registered"
      | otherwise = ", " ++ show (stillNeeded s) ++ " more beyond what is registered"

    noOption s
      | optionCount s > 0 = []
      | otherwise =
          [ "   NO OPTION this term: " ++ (if null (soCourses s) then "no course that fills this slot has a section to list" else "no section that fills this slot can be added") ]
          ++ (if null (fullSections s) then [] else
                "   its full sections, with their waitlist figures:"
                  : [ "      " ++ course ++ "  CRN " ++ secCrn sec ++ "  " ++ secStatus sec ++ "  " ++ seatsShown source sec
                    | (course, sec) <- fullSections s ])

    -- a course that has something to add: its flags, then each addable section on one line
    outlineCourse c =
      [ "   " ++ coId c ++ "  " ++ coTitle c ++ "  [" ++ unitsText (coUnits c) ++ "u]  prerequisite: " ++ prereqNote c
          ++ (if null (coAlsoFills c) then "" else "  also fills: " ++ unwords (coAlsoFills c))
          ++ (if coOverCap c then "  ! OVER THE CAP" else "") ]
      ++ [ "      CRN " ++ secCrn sec ++ "  " ++ meetingsLine sec ++ "  | " ++ secStatus sec ++ " (" ++ seatsShown source sec ++ ")  | time: "
             ++ (case opTime op of
                   CheckedClear -> "checked clear"
                   CannotClash -> "cannot clash (no meeting time)"
                   NotChecked _ -> "could NOT be checked (TBA)")
         | op <- coOptions c, let sec = opSection op ]

    notAvailable s = case reasonCounts (soCourses s) of
      [] -> []
      counts ->
        [ "   not available: " ++ count (sum (map (length . coExcluded) (soCourses s))) "section" "sections" ++ " ("
            ++ intercalate ", " [code ++ " " ++ show n | (code, n) <- counts] ++ ")" ]

    courseLines c =
      [ "   " ++ coId c ++ "  " ++ coTitle c ++ "  [" ++ unitsText (coUnits c) ++ "u]  "
          ++ (if null (coOptions c) then "no section can be added" else count (length (coOptions c)) "section" "sections" ++ " could be added") ]
      ++ [ "      also fills: " ++ unwords (coAlsoFills c) | not (null (coAlsoFills c)) ]
      ++ [ "      prerequisite: " ++ prereqNote c ]
      ++ [ "      corequisite: " ++ coCoreq c | not (null (words (coCoreq c))) ]
      ++ [ "      ! " ++ coId c ++ " is among the courses held now" | coHeldNow c ]
      ++ [ "      ! OVER THE CAP: adding it makes " ++ unitsText (registered + coUnits c) ++ " units registered, cap " ++ fmtU cap
         | coOverCap c, Just cap <- [orUnitCap r] ]
      ++ concat
           [ [ "      CRN " ++ secCrn sec ++ "  " ++ secName sec
             , "         " ++ meetingsLine sec
             , "         " ++ secModality sec ++ " | " ++ secStatus sec ++ " (" ++ seatsShown source sec ++ ")"
             , "         time: " ++ timeCheckText sec (opTime op)
             ]
           | op <- coOptions c, let sec = opSection op ]
      ++ (if null (coExcluded c) then [] else
            "      not available:"
              : concat
                  [ ("         CRN " ++ secCrn sec ++ "  " ++ secName sec ++ "  " ++ meetingsLine sec)
                      : [ "            " ++ reasonText source (coId c) sec reason | reason <- exReasons e ]
                  | e <- coExcluded c, let sec = exSection e ])

    meetingsLine sec
      | null (secMeetings sec) = "no meeting listed"
      | otherwise = intercalate "; " (nub (map meetingText (secMeetings sec)))

-- Structure --------------------------------------------------------------------------------------------

-- | The same answer as 'renderOptions', structured: slots, their courses, each course's sections.
optionsValue :: OptionsResult -> Value
optionsValue = valueWith Full

-- | The same answer as 'renderOutline', structured: courses with nothing to add are left out, and
-- excluded sections are counted by reason for each slot instead of listed.
outlineValue :: OptionsResult -> Value
outlineValue = valueWith Outline

valueWith :: Detail -> OptionsResult -> Value
valueWith detail r = object
  [ "schedule_data" .= orReading r
  , "seat_source" .= source
  , "waitlist_counted" .= orWaitlist r
  , "units" .= object
      [ "registered" .= number (orRegisteredUnits r)
      , "if_waitlisted_seats_open" .= number (orUnitsIfWaitlistOpens r)
      , "cap" .= orUnitCap r ]
  , "chosen" .= map chosenValue (orChosen r)
  , "avoided" .= map windowValue (orAvoid r)
  , "unknown_slots" .= orUnknownSlots r
  , "detail" .= (case detail of Full -> "full"; Outline -> "outline" :: String)
  , "slots" .= map slotValue (orSlots r)
  , "note" .= crossNote
  ]
  where
    source = orSeatSource r
    number u = fromRational u :: Double

    slotValue s = object $
      [ "id" .= soId s
      , "label" .= soLabel s
      , "needed" .= soCount s
      , "covered_by" .= map chosenValue (soCovered s)
      , "still_needed" .= stillNeeded s
      , "counts" .= object
          [ "courses" .= length (soCourses s)
          , "options" .= optionCount s
          , "excluded" .= sum (map (length . coExcluded) (soCourses s))
          , "dual_enrollment_left_out" .= soDualEnrollment s ]
      , "no_option" .= (optionCount s == 0)
      , "excluded_by_reason" .= object [ Key.fromString code .= n | (code, n) <- reasonCounts (soCourses s) ]
      , "courses" .= map courseValue (case detail of
          Full -> soCourses s
          Outline | isCovered s -> []
                  | otherwise -> filter (not . null . coOptions) (soCourses s))
      ]
      ++ [ "full_sections" .= [object (("course" .= course) : sectionFields sec) | (course, sec) <- fullSections s]
         | optionCount s == 0 ]

    courseValue c = object $
      [ "course" .= coId c
      , "title" .= coTitle c
      , "units" .= number (coUnits c)
      , "prerequisite" .= object
          ( [ "status" .= prereqCode c, "note" .= prereqNote c, "catalog" .= coPrereqText c ]
            ++ [ "missing" .= codes | PrUnmet codes <- [coPrereq c] ] )
      , "corequisite" .= coCoreq c
      , "also_fills" .= coAlsoFills c
      , "held_now" .= coHeldNow c
      ]
      ++ [ "over_cap" .= coOverCap c | Just _ <- [orUnitCap r] ]
      ++ [ "sections" .= [ object (sectionFields sec ++ ["time_check" .= timeCheckValue sec (opTime op)])
                         | op <- coOptions c, let sec = opSection op ]
         ]
      ++ [ "excluded" .= [ object (sectionFields sec ++ ["reasons" .= map (reasonValue (coId c) sec) (exReasons e)])
                         | e <- coExcluded c, let sec = exSection e ]
         | detail == Full ]

    prereqCode c = case coPrereq c of
      PrOK | null (words (coPrereqText c)) -> "none-listed" :: String
           | otherwise -> "met"
      PrCheck _ -> "check"
      PrUnmet _ -> "not-met"

    sectionFields :: Section -> [Pair]
    sectionFields sec =
      [ "crn" .= secCrn sec
      , "section" .= secName sec
      , "status" .= secStatus sec
      , "seats" .= object
          ( [ "text" .= secSeats sec, "source" .= source ]
            ++ maybe [] (\f -> [ "open" .= sfOpen f, "capacity" .= sfCapacity f
                               , "waitlist_open" .= sfWaitOpen f, "waitlist_capacity" .= sfWaitCapacity f ])
                 (seatFigures (secSeats sec)) )
      , "modality" .= secModality sec
      , "meetings" .= map meetingValue (secMeetings sec)
      ]

    meetingValue m = object
      [ "type" .= mType m, "room" .= mRoom m, "days" .= map show (mDays m)
      , "start" .= fmap (hhmm . fst) (mTime m), "end" .= fmap (hhmm . snd) (mTime m), "when" .= mRaw m ]

    timeCheckValue sec check = object $
      [ "status" .= timeCheckCode check, "text" .= timeCheckText sec check ]
      ++ [ "against" .= map againstValue against | NotChecked against <- [check] ]

    reasonValue course sec reason = object $
      [ "reason" .= reasonCode reason, "text" .= reasonText source course sec reason ]
      ++ case reason of
           TimeClash a -> ["with" .= againstValue a]
           PrereqNotMet codes -> ["missing" .= codes]
           AlreadyChosen c -> ["held" .= chosenValue c]
           _ -> []

    againstValue against = case against of
      AgainstSection c -> object (("kind" .= ("section" :: String)) : chosenFields c)
      AgainstWindow w -> object (("kind" .= ("window" :: String)) : windowFields w)

    chosenValue = object . chosenFields
    chosenFields :: Chosen -> [Pair]
    chosenFields c = [ "course" .= chCourse c, "crn" .= chCrn c, "standing" .= standingWord (chStanding c) ]

    windowValue = object . windowFields
    windowFields :: TimeWindow -> [Pair]
    windowFields w =
      [ "text" .= windowLabel w, "days" .= map show (twDays w), "start" .= hhmm (twStart w), "end" .= hhmm (twEnd w) ]
