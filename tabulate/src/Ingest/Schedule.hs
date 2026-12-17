{-# LANGUAGE OverloadedStrings #-}
-- | Read Foothill's official searchable class schedule (server-rendered HTML): to a JSON snapshot kept
-- with the data files, or straight to a 'TermSchedule' for a caller that wants today's seats.
--
-- Source: https://www.foothill.edu/schedule/?dept=every&Quarter=<term>   (term like 2027W, 2027S, 2026F)
-- The snapshot's shape is what "Schedule.loadTermSchedule" reads, and a live reading is that same
-- document decoded in memory, so the two cannot come to mean different things. A page is rejected
-- unless the number of sections parsed equals the "N classes scheduled" the page itself declares.
module Ingest.Schedule
  ( RawCourse (..)
  , RawSection (..)
  , RawMeeting (..)
  , parseSchedule
  , parseSchedulePage
  , scheduleUrl
  , ingestSchedule
  , readSchedulePage
  , fetchLiveSchedule
  , liveLimits
  ) where

import qualified Control.Exception as E
import Data.Aeson (Result (..), ToJSON (..), Value, fromJSON, object, (.=), encode)
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAlphaNum, isDigit, isUpper)
import Data.List (isPrefixOf)
import Data.Maybe (fromMaybe, mapMaybe)
import qualified Data.Text as T
import Data.Time (UTCTime, defaultTimeLocale, formatTime, getCurrentTime)
import Text.HTML.TagSoup

import Ingest.Html
import Ingest.Http
import Schedule (Basis (..), TermSchedule (..))

data RawMeeting = RawMeeting { rmType, rmRoom, rmWhen, rmInstructor :: String }
data RawSection = RawSection
  { rsSection, rsCrn, rsDates, rsStatus, rsSeats, rsModality :: String
  , rsMeetings :: [RawMeeting] }
data RawCourse = RawCourse
  { rcId, rcTitle, rcUnits, rcPrereq, rcCoreq, rcAdvisory, rcGe, rcTransfer :: String
  , rcSections :: [RawSection] }

instance ToJSON RawMeeting where
  toJSON m = object ["type" .= rmType m, "room" .= rmRoom m, "when" .= rmWhen m, "instructor" .= rmInstructor m]

instance ToJSON RawSection where
  toJSON s = object
    [ "section" .= rsSection s, "crn" .= rsCrn s, "dates" .= rsDates s, "status" .= rsStatus s
    , "seats" .= rsSeats s, "modality" .= rsModality s, "meetings" .= rsMeetings s ]

instance ToJSON RawCourse where
  toJSON c = object
    [ "id" .= rcId c, "title" .= rcTitle c, "units" .= rcUnits c, "prerequisite" .= rcPrereq c
    , "corequisite" .= rcCoreq c, "advisory" .= rcAdvisory c, "ge_area" .= rcGe c
    , "transferability" .= rcTransfer c, "sections" .= rcSections c ]

scheduleUrl :: String -> String
scheduleUrl q = "https://www.foothill.edu/schedule/?dept=every&Quarter=" ++ q
  ++ "&modality=anymodality&oer=any&availability=all&GEArea=any&type=any&time=Any+Time&location=anywhere"

isOpenCls :: String -> String -> Tag String -> Bool
isOpenCls name cls t = isTagOpenName name t && hasClass cls t

isSectionHead :: Tag String -> Bool
isSectionHead = isOpenCls "section" "fh_section-head"

attr :: String -> Tag String -> Maybe String
attr k (TagOpen _ as) = lookup k as
attr _ _ = Nothing

-- | First element (by name and class) at or after the head of the list, as its inner tags.
firstByClass :: String -> String -> [Tag String] -> Maybe [Tag String]
firstByClass name cls ts = case dropWhile (not . isOpenCls name cls) ts of
  [] -> Nothing
  found -> Just (elementTags name found)

-- | Text of the first <p> at or after the head of the list.
nextP :: [Tag String] -> Maybe [Tag String]
nextP ts = case dropWhile (not . isTagOpenName "p") ts of
  [] -> Nothing
  ps -> Just (elementTags "p" ps)

parseSection :: [Tag String] -> RawSection
parseSection sec = RawSection
  { rsSection = fromMaybe "" (labelledValue "h5" "Section:" sec)
  , rsCrn = fromMaybe "" (digitsOnly =<< labelledValue "h5" "Course Number (CRN):" sec)
  , rsDates = fromMaybe "" (labelledValue "h5" "Dates:" sec)
  , rsStatus = fromMaybe "" (textOf <$> (nextP . dropWhile (not . hasClass "fh_sect-availability") $ sec))
  , rsSeats = fromMaybe "" (joinSeats <$> (nextP . dropWhile (not . isOpenCls "div" "meet-availability") $ sec))
  , rsModality = fromMaybe "" modality
  , rsMeetings = mapMaybe meeting (splitBefore (isTagOpenName "tr") sec)
  }
  where
    digitsOnly s = if not (null s) && all isDigit s then Just s else Nothing
    joinSeats ps = foldr1' (\a b -> a ++ "; " ++ b) [clean t | TagText t <- ps, not (null (clean t))]
    foldr1' _ [] = ""
    foldr1' f xs = foldr1 f xs
    modality = case dropWhile (not . isModalityTd) sec of
      [] -> Nothing
      found -> Just (textOf (elementTags "td" found))
    isModalityTd t = isTagOpenName "td" t && attr "data-label" t == Just "Modality"
    meeting row = case dropWhile (not . isTagOpenName "td") row of
      first : _ | attr "data-label" first == Just "Type" ->
        let cells = cellTexts row
        in case cells of
             (ty : room : when' : inst : _) -> Just (RawMeeting ty room when' inst)
             _ -> Nothing
      _ -> Nothing
    cellTexts row = go row
      where go [] = []
            go ts@(t : rest) | isTagOpenName "td" t = textOf (elementTags "td" ts) : go rest
                             | otherwise = go rest

-- | "ALTW-404.-01W" -> "ALTW 404": the page occasionally emits an id-less course; derive its id from its first section name.
deriveId :: String -> String
deriveId name = case mapMaybe try [0 .. length name - 1] of
  (r : _) -> r
  [] -> "UNKNOWN"
  where
    n = clean name
    try i
      | n !! i /= '-' = Nothing
      | otherwise =
          let prefix = clean (take i n)
              rest = drop (i + 1) n
              zeros = length (takeWhile (== '0') rest)
              candidates = [ (drop z rest) | z <- [zeros, zeros - 1 .. 0] ]
          in case mapMaybe (afterNumber prefix) candidates of
               (r : _) -> Just r
               [] -> Nothing
    afterNumber prefix s =
      let num = takeWhile (\c -> isDigit c || isUpper c) s
          after = drop (length num) s
          after' = if "." `isPrefixOf` after then drop 1 after else after
      in if not (null num) && "-" `isPrefixOf` after' && not (null (drop 1 after')) && all (\c -> isAlphaNum c || c == '_') (drop 1 after')
           then Just (prefix ++ " " ++ num) else Nothing

parseCourse :: [Tag String] -> Maybe RawCourse
parseCourse chunk = do
  idTags <- firstByClass "h5" "fh_course-id" chunk
  let secs = map parseSection (drop 0 (splitBefore isSectionHead chunk))
      rawId = textOf idTags
      cid = if null rawId then deriveId (case secs of s : _ -> rsSection s; [] -> "") else rawId
      fields = spanFields "fh_detail-label" chunk
      field l = fromMaybe "" (lookup l fields)
      h5 cls = maybe "" textOf (firstByClass "h5" cls chunk)
  pure RawCourse
    { rcId = cid, rcTitle = h5 "fh_course-head", rcUnits = h5 "fh_course-units"
    , rcPrereq = field "Prerequisite:", rcCoreq = field "Corequisite:", rcAdvisory = field "Advisory:"
    , rcGe = field "Foothill GE Area:", rcTransfer = field "Transferability:", rcSections = secs }

-- | Courses plus the section count the page declares.
parseSchedule :: String -> ([RawCourse], Maybe Int)
parseSchedule = parseSchedulePage . T.pack

-- | 'parseSchedule' over the page as it arrives. A term's page is some seven megabytes of HTML: its tags
-- are kept as 'T.Text' and turned to 'String' one course at a time, which is what lets a small server
-- read it (as 'String' tags the same page takes close to two gigabytes).
parseSchedulePage :: T.Text -> ([RawCourse], Maybe Int)
parseSchedulePage page = (mapMaybe course (courseChunks listing), declared)
  where
    -- the count is printed above the first course; looked for there only, so that nothing holds the
    -- start of the tag list while the courses are read off it
    (preamble, listing) = break isCourse (parsePageText page)
    -- every field read before the next course is looked at: an unread field holds its whole chunk of the page
    course chunk = case parseCourse (asStrings chunk) of
      Just c | length (concat (courseStrings c)) >= 0 -> Just c
      _ -> Nothing
    courseChunks ts = case dropWhile (not . isCourse) ts of
      [] -> []
      t : rest -> let (body, more) = break isCourse rest in (t : body) : courseChunks more
    isCourse t = isTagOpenName "div" t && hasClass "fh_sched-course" (fmap T.unpack t)
    declared = case mapMaybe count [t | TagText t <- preamble] of
      n : _ -> Just n
      [] -> Nothing
    count t = case T.words t of
      [n, "classes", "scheduled"] | T.all isDigit n, not (T.null n) -> Just (read (T.unpack n))
      _ -> Nothing

-- | Every string a course carries, its sections' and meetings' included.
courseStrings :: RawCourse -> [String]
courseStrings c =
  [rcId c, rcTitle c, rcUnits c, rcPrereq c, rcCoreq c, rcAdvisory c, rcGe c, rcTransfer c]
    ++ concat [ [rsSection s, rsCrn s, rsDates s, rsStatus s, rsSeats s, rsModality s]
                  ++ concat [[rmType m, rmRoom m, rmWhen m, rmInstructor m] | m <- rsMeetings s]
              | s <- rcSections c ]

-- | The snapshot document for one page: what is written to disk, and what a live reading is decoded from.
-- 'Left' unless the sections parsed equal the count the page itself declares, so a page that changed
-- shape, or is not a schedule at all, is never mistaken for a term with fewer classes. The reason
-- carries counts only, never page text.
snapshotDocument :: String -> String -> UTCTime -> T.Text -> Either String (Value, String)
snapshotDocument term src now page = case declared of
  Nothing -> Left "the page does not say how many classes are scheduled"
  Just d | d /= nSections -> Left ("parsed " ++ show nSections ++ " sections but the page declares " ++ show d)
  Just _ -> Right (doc, summary)
  where
    (courses, declared) = parseSchedulePage page
    nSections = sum (map (length . rcSections) courses)
    summary = term ++ ": page says " ++ maybe "?" show declared ++ " classes scheduled; parsed "
      ++ show (length courses) ++ " courses, " ++ show nSections ++ " sections"
    doc = object
      [ "term" .= term
      , "fetched" .= formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S+00:00" now
      , "source" .= src
      , "courses" .= courses ]

-- | Fetch (or read) one term and write the snapshot. Fails unless parsed sections equal the page's own count.
ingestSchedule :: String -> FilePath -> Maybe String -> IO ()
ingestSchedule term out override = do
  let src = fromMaybe (scheduleUrl term) override
  page <- fetchPage patient src
  now <- getCurrentTime
  case snapshotDocument term src now page of
    Left why -> fail why
    Right (doc, summary) -> putStrLn summary >> BL.writeFile out (encode doc)

-- | One term's schedule page, read at @now@ from @src@, as a 'Live' reading.
readSchedulePage :: String -> String -> UTCTime -> T.Text -> Either String TermSchedule
readSchedulePage term src now page = do
  (doc, _) <- snapshotDocument term src now page
  case fromJSON doc of
    Error why -> Left why
    Success schedule -> Right schedule { tsBasis = Live }

-- | The limits of a reading made while a person waits: fifteen seconds for the college to answer, and
-- four times the size its largest term page has been.
liveLimits :: Limits
liveLimits = Limits 15 (32 * 1024 * 1024)

-- | Today's schedule for a term, from the college's own page. Never throws: a page that cannot be had
-- or read is a reason, and the reason says nothing of who asked.
fetchLiveSchedule :: String -> IO (Either String TermSchedule)
fetchLiveSchedule term = do
  let src = scheduleUrl term
  -- read to the end here, inside the catch: nothing of the page outlives this call but the schedule
  outcome <- E.try $ do
    page <- fetchPage liveLimits src
    now <- getCurrentTime
    E.evaluate (readSchedulePage term src now page)
  pure $ case outcome of
    Left e -> Left ("the college's schedule page could not be fetched (" ++ failureReason e ++ ")")
    Right (Left why) -> Left ("the college's schedule page could not be read (" ++ why ++ ")")
    Right (Right schedule) -> Right schedule
