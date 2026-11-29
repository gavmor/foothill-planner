-- | Read a UCSC unofficial transcript (PDF text from pdftotext -layout) into a PESC document.
--
-- Every term's and the career's printed totals (attempted, earned, GPA units, quality points) are recomputed
-- from the courses and must match, or the parse fails. UC units are quarter units; grades W, NP, P and IP are
-- attempted but carry no grade points, so their units are excluded from the GPA denominator.
module Ingest.Ucsc
  ( Course (..)
  , Term (..)
  , Totals (..)
  , parseTranscript
  , reconcile
  , ucscDoc
  , ingestUcsc
  ) where

import Data.Char (isSpace)
import Data.List (foldl')
import Data.Maybe (fromMaybe)
import Numeric (readFloat)
import System.Exit (exitFailure)
import Text.Regex.TDFA ((=~), getAllTextSubmatches)

import Ingest.Pdf
import Ingest.Pesc

data Course = Course
  { cSubject :: String, cNumber :: String, cTitle :: String
  , cAttempted :: Rational, cEarned :: Rational, cGrade :: String, cPoints :: Rational }
  deriving (Show, Eq)

-- | Totals as printed: attempted, earned, GPA units, quality points, plus the printed GPA text.
data Totals = Totals { tAtt, tEarned, tGpaUnits, tPts :: Rational, tGpa :: String } deriving (Show, Eq)

data Term = Term
  { tmYear :: Int, tmQuarter :: String, tmCourses :: [Course]
  , tmPrinted :: Maybe Totals, tmCum :: Maybe Totals }
  deriving (Show, Eq)

dec :: String -> Rational
dec s = case readFloat s of
  [(r, "")] -> r
  _ -> error ("not a decimal: " ++ s)

courseRe, termRe, termTotalsRe, cumTotalsRe :: String
courseRe = "^([A-Z]+)[ ]+([^ ]+)[ ]+(.+)[ ]+([0-9]+\\.[0-9][0-9])[ ]+([0-9]+\\.[0-9][0-9])[ ]+([^ ]+)[ ]+([0-9]+\\.[0-9][0-9][0-9])$"
termRe = "^[[:space:]]*(20[0-9][0-9]) (Winter|Spring|Summer|Fall) Quarter[[:space:]]*$"
termTotalsRe = "^Term GPA[ ]+([0-9]\\.[0-9][0-9])[ ]+Term Totals[ ]+([0-9.]+)[ ]+([0-9.]+)[ ]+([0-9.]+)[ ]+([0-9.]+)$"
cumTotalsRe = "^Cum GPA:?[ ]+([0-9]\\.[0-9][0-9])[ ]+Cum Totals[ ]+([0-9.]+)[ ]+([0-9.]+)[ ]+([0-9.]+)[ ]+([0-9.]+)$"

groups :: String -> String -> Maybe [String]
groups re s = case getAllTextSubmatches (s =~ re) :: [String] of
  [] -> Nothing
  (_ : gs) | not (null gs) && not (all null gs) -> Just gs
  _ -> Nothing

totalsOf :: [String] -> Totals
totalsOf [gpa, a, e, u, p] = Totals (dec a) (dec e) (dec u) (dec p) gpa
totalsOf _ = error "totals"

strip :: String -> String
strip = dropWhile isSpace . reverse . dropWhile isSpace . reverse

-- | Terms in order, plus the career totals (the second "Cum Totals" line of the last term).
parseTranscript :: String -> ([Term], Maybe Totals)
parseTranscript text = finish (foldl' step ([], Nothing) (lines text))
  where
    finish (ts, career) = (reverse (map (\t -> t { tmCourses = reverse (tmCourses t) }) ts), career)
    step (ts, career) raw
      | Just [y, q] <- groups termRe raw = (Term (read y) q [] Nothing Nothing : ts, career)
      | (cur : older) <- ts =
          let line = strip raw
          in case () of
               _ | Just [s, n, title, att, earned, grade, pts] <- groups courseRe line ->
                     (cur { tmCourses = Course s n (strip title) (dec att) (dec earned) grade (dec pts) : tmCourses cur } : older, career)
                 | Just gs <- groups termTotalsRe line ->
                     (cur { tmPrinted = Just (totalsOf gs) } : older, career)
                 | Just gs <- groups cumTotalsRe line ->
                     case tmCum cur of
                       Nothing -> (cur { tmCum = Just (totalsOf gs) } : older, career)
                       Just _ -> (ts, Just (totalsOf gs))
                 | otherwise -> (ts, career)
      | otherwise = (ts, career)

noGpa :: [String]
noGpa = ["W", "NP", "P", "IP"]

totals :: [Course] -> (Rational, Rational, Rational, Rational)
totals cs =
  ( sum (map cAttempted cs), sum (map cEarned cs)
  , sum [cAttempted c | c <- cs, cGrade c `notElem` noGpa], sum (map cPoints cs) )

-- | Discrepancies between recomputed and printed totals (per term, running, and career); empty means all match.
reconcile :: [Term] -> Maybe Totals -> [String]
reconcile terms career = concat (zipWith termCheck [1 ..] terms) ++ careerCheck
  where
    termCheck :: Int -> Term -> [String]
    termCheck i t =
      let label = show (tmYear t) ++ " " ++ tmQuarter t
          running = concatMap tmCourses (take i terms)
      in maybe [label ++ ": no printed term totals found"] (cmp (label ++ ": ") (totals (tmCourses t))) (tmPrinted t)
         ++ maybe [] (cmp (label ++ ": cumulative ") (totals running)) (tmCum t)
    careerCheck = case career of
      Nothing -> ["no career totals found"]
      Just p -> cmp "career " (totals (concatMap tmCourses terms)) p
    cmp prefix (a, e, u, p) printed =
      [ prefix ++ k ++ " computed " ++ show x ++ " /= printed " ++ show y
      | (k, x, y) <- [("att", a, tAtt printed), ("earned", e, tEarned printed), ("gpau", u, tGpaUnits printed), ("pts", p, tPts printed)], x /= y ]

sessionMonth, sessionSuffix :: String -> String
sessionMonth q = fromMaybe "01" (lookup q [("Winter", "01"), ("Spring", "04"), ("Summer", "07"), ("Fall", "10")])
sessionSuffix q = fromMaybe "01" (lookup q [("Winter", "01"), ("Spring", "02"), ("Summer", "03"), ("Fall", "04")])

-- | "Name:  Last, First Middle" and "Student ID: 1234567" from the transcript header.
header :: String -> Either String (String, String, String, String)
header text = do
  sid <- cap "^Student ID: *([0-9]+)"
  name <- cap "^Name: +(.+)$"
  let (lastName, rest) = break (== ',') name
      ws = words (drop 1 rest)
  pure (sid, lastName, case ws of w : _ -> w; [] -> "", unwords (drop 1 ws))
  where
    cap re = case [x | l <- lines text, Just [x] <- [groups re (strip l)]] of
      x : _ -> Right (strip x)
      [] -> Left ("not found in transcript header: " ++ re)

ucscDoc :: String -> [Term] -> Totals -> Either String PescDoc
ucscDoc text terms career = do
  (sid, lastName, first, middle) <- header text
  let summary t = PescSummary (Just (tAtt t)) (Just (tEarned t)) (tGpa t) (Just (tPts t)) (Just (tGpaUnits t))
      session t = PescSession (show (tmYear t) ++ "-" ++ sessionMonth (tmQuarter t)) (sessionSuffix (tmQuarter t))
        (tmQuarter t ++ " " ++ show (tmYear t))
        [ PescCourse (cSubject c) (cNumber c) (cTitle c) (cGrade c) (cAttempted c) (cEarned c) (Just (cPoints c)) | c <- tmCourses t ]
        (summary <$> tmPrinted t)
  pure PescDoc
    { pdDocumentId = "UCSC-" ++ sid ++ "-unofficial"
    , pdSource = "University of California, Santa Cruz"
    , pdDestination = first ++ " " ++ lastName ++ " (personal record)"
    , pdPersonId = sid, pdFirst = first, pdMiddle = middle, pdLast = lastName
    , pdCareer = summary career
    , pdSessions = map session terms }

ingestUcsc :: FilePath -> FilePath -> FilePath -> IO ()
ingestUcsc pdf out xsd = do
  text <- pdfText pdf
  let (terms, career) = parseTranscript text
      bad = reconcile terms career
  putStrLn ("terms=" ++ show (length terms) ++ " courses=" ++ show (sum (map (length . tmCourses) terms)))
  if not (null bad) then mapM_ putStrLn ("RECONCILIATION FAILED:" : bad) >> exitFailure
  else putStrLn "reconciliation: every term, running cumulative and career total matches the PDF"
  c <- maybe (fail "no career totals") pure career
  doc <- either fail pure (ucscDoc text terms c)
  writePesc out doc
  r <- validatePesc xsd out
  case r of
    Right () -> putStrLn (out ++ " validates")
    Left err -> putStrLn err >> exitFailure
