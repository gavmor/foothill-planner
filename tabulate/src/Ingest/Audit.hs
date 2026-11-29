{-# LANGUAGE FlexibleContexts, OverloadedStrings #-}
-- | Read a Foothill Degree Works audit (PDF text from pdftotext -layout):
--
--  * 'requirementSlots' copies each unmet requirement's eligible-course list out of the audit text;
--  * 'parseRows' / 'reconcile' read the course history and check it against the audit's own totals;
--  * 'foothillDoc' turns that history into a PESC document.
--
-- Course codes are normalised to the schedule's form: "ART F004A" -> "ART 4A", "C_S F018." -> "C S 18",
-- "ENGL C1000" unchanged.
module Ingest.Audit
  ( Slot'
  , requirementSlots
  , codesFrom
  , normNumber
  , Row (..)
  , parseRows
  , reconcile
  , foothillDoc
  , splitFields
  , ingestRequirements
  , ingestFoothillPesc
  ) where

import Data.Aeson (object, (.=), encode)
import qualified Data.ByteString.Lazy as BL
import Data.Char (isDigit, isSpace, isUpper)
import Data.List (find, isInfixOf, isPrefixOf, nub, sort, sortOn)
import Data.Maybe (fromMaybe, mapMaybe)
import Numeric (readFloat)
import System.Exit (exitFailure)
import Text.Regex.TDFA ((=~), getAllTextSubmatches)

import Ingest.Pdf
import Ingest.Pesc
import Requirements (Slot (..), toSlotValue)

type Slot' = Slot

-- ---------------------------------------------------------------------------------------------
-- Requirement slots

-- | (slot id, label shown in the audit, group, regex that finds the label line)
slotTable :: [(String, String, String, String)]
slotTable =
  [ ("1A", "Area 1A: English Composition", "writing", "Area 1A: English Composition")
  , ("1B", "Area 1B: Critical Thinking-English Composition", "writing", "Area 1B: Critical Thinking")
  , ("2", "Area 2: Math Concepts & Quantitative Reasoning", "math", "AREA 2 - MATHEMATICAL CONCEPTS &")
  , ("3-arts", "Area 3: Arts", "ge", "Arts[[:space:]]+Still needed")
  , ("3-hum", "Area 3: Humanities", "ge", "Humanities[[:space:]]+Still needed")
  , ("4", "Area 4: Social & Behavioral Sciences (2 disciplines)", "ge",
      "AREA 4 - SOCIAL AND? ?BEHAVIORAL|AREA 4 - SOCIAL & BEHAVIORAL SCIENCES[[:space:]]+Still needed")
  , ("5-phys", "Area 5: Physical Sciences", "ge", "Physical Sciences[[:space:]]+Still needed")
  , ("5-bio", "Area 5: Biological Sciences", "ge", "Biological Sciences[[:space:]]+Still needed")
  , ("5-lab", "Area 5: Science Laboratory", "ge", "Science Laboratory Courses[[:space:]]+Still needed")
  , ("6", "Area 6: Ethnic Studies", "ge", "Area 6- Ethnic Studies")
  , ("major-intro", "Major: Intro to Theatre/Dramatic Lit", "theatre", "Intro to Theatre/Dramatic Lit")
  , ("major-acting", "Major: Acting I", "theatre", "Acting I[[:space:]]+Still needed")
  , ("major-prod", "Major: Performance/Technical Theatre Production", "theatre", "Performance/Technical Theatre Production")
  , ("major-support", "Major: Support Courses (16-18 units)", "theatre", "Support Courses: 16-18 units")
  ]

-- | A line that begins the next requirement (so ends the current one's text).
labelsRe :: String
labelsRe = "^[[:space:]]{0,12}(Area 1[ABC]:|AREA [0-9]|Arts[[:space:]]+Still|Humanities[[:space:]]+Still|"
        ++ "Physical Sciences[[:space:]]+Still|Biological Sciences[[:space:]]+Still|Science Laboratory|Area 6-|"
        ++ "Theatre Arts for Transfer|Core Courses|Intro to Theatre|Acting I|Performance/Technical|Support Courses|"
        ++ "Electives|Major Units|NOTE:|Not Counted|English Communication|Unmet|Units required)"

matches :: String -> String -> Bool
matches s re = s =~ re

-- | "F0*N" or "CN" with an optional trailing dot -> the course number; Nothing for anything else.
normNumber :: String -> Maybe String
normNumber tok = case stripDot tok of
  'F' : rest -> let r = dropWhile (== '0') rest in if validNum r then Just r else Nothing
  'C' : rest | validNum rest -> Just ('C' : rest)
  _ -> Nothing
  where
    stripDot s = if not (null s) && last s == '.' then init s else s
    validNum r = let (ds, tl) = span isDigit r in not (null ds) && all isUpper tl

isDept :: String -> Bool
isDept w = case w of
  c : cs -> isUpper c && all (\x -> isUpper x || x == '_') cs
  [] -> False

-- | 'ART F001. or F002A or DANC F010.' -> ["ART 1","ART 2A","DANC 10"]: a bare number inherits the last department.
codesFrom :: String -> [String]
codesFrom = go Nothing . words
  where
    go _ [] = []
    go dept (t : ts)
      | t == "or" = go dept ts
      | Just n <- normNumber t, Just d <- dept = (map (\c -> if c == '_' then ' ' else c) d ++ " " ++ n) : go dept ts
      | isDept t = go (Just t) ts
      | otherwise = go dept ts

countFrom :: String -> Int
countFrom text = case getAllTextSubmatches (text =~ ("([0-9]+) Class(es)? in" :: String)) :: [String] of
  (_ : n : _) | not (null n) -> read n
  _ -> 1

-- | Drop everything up to and including the first "in" that is followed by DEPT then a number-like token.
dropToList :: String -> String
dropToList raw = unwords (go (words raw))
  where
    go ws = case breakIn ws [] of
      Just rest -> rest
      Nothing -> ws
    breakIn (w : a : b : rest) acc
      | w == "in", isDept a, numberLike b = Just (a : b : rest)
      | otherwise = breakIn (a : b : rest) (w : acc)
    breakIn _ _ = Nothing
    numberLike t = case t of
      c : d : _ | c == 'F' || c == 'C' -> isDigit d
      c : _ -> isDigit c
      [] -> False

-- | The audit is two columns: requirement label at the left, its course list at the right. A long label
-- wraps onto a continuation line (e.g. "QUANTITATIVE REASONING") whose words are not course codes, so
-- continuation lines are read from the right column only.
rightColumn :: Int
rightColumn = 40

-- | The unmet requirement slots in an audit's text, as the planner's slot records.
requirementSlots :: String -> Either String [Slot]
requirementSlots text = do
  let ls = lines text
  start <- maybe (Left "no 'AREA 1 - ENGLISH COMMUNICATION  INCOMPLETE' header") Right
             (find (\i -> (ls !! i) `matches` "^AREA 1 - ENGLISH COMMUNICATION[[:space:]]+INCOMPLETE") [0 .. length ls - 1])
  let body = drop start ls
  mapM (slotFrom body) slotTable
  where
    slotFrom body (sid, label, group, pat) = do
      idx <- maybe (Left ("slot " ++ sid ++ ": label not found")) Right (find (\i -> (body !! i) `matches` pat) [0 .. length body - 1])
      let chunk = body !! idx : map (drop rightColumn) (collect (drop (idx + 1) body))
          joined = unwords (map trim chunk)
          text' = fst (breakOn "NOTE:" joined)
          raw0 = if "Still needed:" `isInfixOf` text' then snd (breakOn "Still needed:" text') else text'
          raw1 = dropToList (if "Still needed:" `isPrefixOf` raw0 then drop (length ("Still needed:" :: String)) raw0 else raw0)
          codes = sort (nub (codesFrom raw1))
      pure (Slot sid label group (countFrom text') (sid == "4") codes Nothing)
    collect [] = []
    collect (l : rest)
      | all isSpace l = collect rest
      | "\f" `isPrefixOf` l = collect rest
      | l `matches` labelsRe && not (replicate 40 ' ' `isPrefixOf` l) = []
      | "Foothill - De Anza District" `isInfixOf` l = collect rest
      | otherwise = l : collect rest
    trim = dropWhile isSpace . reverse . dropWhile isSpace . reverse

-- | Split at the first occurrence of a marker (marker dropped from the second part's start only when found).
breakOn :: String -> String -> (String, String)
breakOn marker s = go [] s
  where
    go acc r | marker `isPrefixOf` r = (reverse acc, drop (length marker) r)
             | otherwise = case r of
                 [] -> (reverse acc, [])
                 c : cs -> go (c : acc) cs

-- ---------------------------------------------------------------------------------------------
-- Course history

data Row = Row
  { rwSection :: String   -- "Area 1C" | "Electives" | "Not Counted" | "In-progress"
  , rwSubject :: String
  , rwNumber  :: String
  , rwTitle   :: String
  , rwGrade   :: String
  , rwUnits   :: Rational
  , rwYear    :: Int
  , rwQuarter :: String
  } deriving (Show, Eq)

-- | Split a layout line on runs of two or more spaces.
splitFields :: String -> [String]
splitFields = filter (not . null) . go [] 
  where
    go acc [] = [reverse acc]
    go acc (' ' : ' ' : rest) = reverse acc : go [] (dropWhile (== ' ') rest)
    go acc (c : rest) = go (c : acc) rest

-- | "COMM F004." -> ("COMM","4"); subject 2-5 capitals.
courseCode :: String -> Maybe (String, String)
courseCode f = case words f of
  [s, n] | length s >= 2, length s <= 5, all isUpper s, Just num <- normNumber n -> Just (s, num)
  _ -> Nothing

quarters :: [String]
quarters = ["Winter", "Spring", "Summer", "Fall"]

gradesSet :: [String]
gradesSet = ["A-", "A", "B+", "B-", "B", "C+", "C-", "C", "D", "F", "W", "P", "NP", "IP"]

-- | "(0)" or "5" -> units.
unitsField :: String -> Maybe Rational
unitsField f =
  let inner = case f of
        '(' : r | not (null r), last r == ')' -> init r
        _ -> f
  in if not (null inner) && all isDigit inner then Just (fromInteger (read inner)) else Nothing

parseRow :: String -> String -> Maybe Row
parseRow section line = go (splitFields (dropWhile isSpace line))
  where
    go (f1 : f2 : f3 : f4 : rest)
      | Just (s, n) <- courseCode f1, f3 `elem` gradesSet, Just u <- unitsField f4
      , (y : q : _) <- concatMap words rest, all isDigit y, length y == 4, q `elem` quarters
      = Just (Row section s n f2 f3 u (read y) q)
    go (_ : fs) = go fs
    go [] = Nothing

-- | Rows plus the (units, classes) each section declares.
parseRows :: String -> ([Row], [(String, (Rational, Int))])
parseRows text = go "Area 1C" (lines text) [] []
  where
    go _ [] rows printed = (reverse rows, reverse printed)
    go sec (raw : rest) rows printed
      | Just (u, c) <- header "Electives" l = go "Electives" rest rows (("Electives", (u, c)) : printed)
      | Just (nm, u, c) <- counted l = go nm rest rows ((nm, (u, c)) : printed)
      | Just r <- parseRow sec l = go sec rest (r : rows) printed
      | otherwise = go sec rest rows printed
      where l = dropWhile isSpace (reverse (dropWhile isSpace (reverse raw)))
    header nm l
      | l `matches` ("^" ++ nm ++ "[[:space:]]+Units applied: [0-9]+[[:space:]]+Classes applied: [0-9]+") = totals l
      | otherwise = Nothing
    counted l = case [nm | nm <- ["Not Counted", "In-progress"], l `matches` ("^" ++ nm ++ "[[:space:]]+Units applied: [0-9]+[[:space:]]+Classes applied: [0-9]+")] of
      nm : _ -> (\(u, c) -> (nm, u, c)) <$> totals l
      [] -> Nothing
    totals l = case getAllTextSubmatches (l =~ ("Units applied: ([0-9]+)[[:space:]]+Classes applied: ([0-9]+)" :: String)) :: [String] of
      [_, u, c] -> Just (fromInteger (read u), read c)
      _ -> Nothing

points :: String -> Maybe Rational
points g = lookup g [("A", 4), ("A-", 37 / 10), ("B+", 33 / 10), ("B", 3), ("B-", 27 / 10), ("C+", 23 / 10), ("C", 2), ("C-", 17 / 10), ("D", 1)]

-- | Check the history against the audit's own printed figures; returns discrepancies plus notes on what cannot be checked.
reconcile :: [Row] -> [(String, (Rational, Int))] -> String -> ([String], [String])
reconcile rows printed text = (bad, notes)
  where
    by s = [r | r <- rows, rwSection r == s]
    blockChecks = concat
      [ [ s ++ ": units " ++ show (sum (map rwUnits (by s))) ++ " /= printed " ++ show u | sum (map rwUnits (by s)) /= u ]
        ++ [ s ++ ": classes " ++ show (length (by s)) ++ " /= printed " ++ show c | length (by s) /= c ]
      | s <- ["Electives", "Not Counted", "In-progress"], Just (u, c) <- [lookup s printed] ]
    applied = sum (map rwUnits (by "Electives")) + sum (map rwUnits (by "Area 1C"))
    totalPrinted = capture "Units required: 90[[:space:]]+Units applied: ([0-9]+)"
    totalCheck = case totalPrinted of
      Just n | fromInteger (read n) == applied -> []
      other -> ["total applied " ++ show applied ++ " /= printed " ++ show other]
    g = by "Area 1C"
    gpaCalc = if null g then Nothing
              else do ps <- mapM (\r -> (* rwUnits r) <$> points (rwGrade r)) g
                      let r = sum ps / sum (map rwUnits g)
                      pure (fromInteger (round (r * 100)) / 100 :: Rational)
    gpaPrinted = capture "AREA 1 - ENGLISH COMMUNICATION[[:space:]]+INCOMPLETE[[:space:]]+Units required: 12[[:space:]]+Units applied: [0-9]+[[:space:]]+Catalog year: [0-9-]+[[:space:]]+GPA: ([0-9.]+)"
    gpaCheck = case (gpaCalc, gpaPrinted >>= readDec) of
      (Just a, Just b) | a == b -> []
      other -> ["Area 1 GPA computed/printed mismatch: " ++ show other]
    bad = blockChecks ++ totalCheck ++ gpaCheck
    notes = ["Overall GPA is printed but cannot be recomputed: the audit lists F/W courses with 0 units, so the F-grade attempted units behind the GPA are not shown."]
    capture :: String -> Maybe String
    capture re = case getAllTextSubmatches (text =~ re) :: [String] of
      [_, x] -> Just x
      _ -> Nothing

readDec :: String -> Maybe Rational
readDec s = case readFloat s of
  [(r, "")] -> Just r
  _ -> Nothing

-- ---------------------------------------------------------------------------------------------
-- PESC document

-- | Header facts from the audit: student id, "Last, First M" name, audit date (yyyymmdd), overall GPA.
header :: String -> Either String (String, String, String, String)
header text = do
  sid <- cap "^Student ID[[:space:]]+([0-9]+)"
  name <- cap "^Student name[[:space:]]+(.+)$"
  d <- cap "Audit date[[:space:]]+([0-9]+/[0-9]+/[0-9]+)"
  gpa <- maybe (Left "overall GPA not found") Right gpaLine
  pure (sid, name, ymd d, gpa)
  where
    stripped = map (dropWhile isSpace) (lines text)
    cap :: String -> Either String String
    cap re = case [x | l <- stripped, [_, x] <- [getAllTextSubmatches (l =~ re) :: [String]]] of
      x : _ -> Right (reverse (dropWhile isSpace (reverse x)))
      [] -> Left ("not found: " ++ re)
    ymd d = case splitOnSlash d of
      [m, dd, y] -> y ++ pad2 m ++ pad2 dd
      _ -> d
    pad2 s = replicate (2 - length s) '0' ++ s
    splitOnSlash s = case break (== '/') s of
      (a, '/' : rest) -> a : splitOnSlash rest
      (a, _) -> [a]
    gpaLine = case [x | l <- lines text, [_, _, _, x] <- [getAllTextSubmatches (l =~ ("([0-9]+)%[[:space:]]+([0-9]+)%[[:space:]]+([0-9]\\.[0-9][0-9])" :: String)) :: [String]]] of
      x : _ -> Just x
      [] -> Nothing

sessionMonth, sessionSuffix :: String -> String
sessionMonth q = fromMaybe "01" (lookup q [("Winter", "01"), ("Spring", "04"), ("Summer", "07"), ("Fall", "10")])
sessionSuffix q = fromMaybe "01" (lookup q [("Winter", "01"), ("Spring", "02"), ("Summer", "03"), ("Fall", "04")])

-- | Build the PESC document. In-progress rows repeat a course already listed under its requirement block; the repeat is dropped.
foothillDoc :: String -> [Row] -> Either String PescDoc
foothillDoc text rows = do
  (sid, name, ymd, gpa) <- header text
  let (lastName, rest) = break (== ',') name
      ws = words (drop 1 rest)
      first = case ws of w : _ -> w; [] -> ""
      middle = unwords (drop 1 ws)
      keys = sortOn (\(y, q) -> (y, fromMaybe 9 (lookup q (zip quarters [0 :: Int ..])))) (nub [(rwYear r, rwQuarter r) | r <- rows])
      ident r = (rwSubject r, rwNumber r, rwYear r, rwQuarter r)
      keep = dedupe [] rows
      dedupe _ [] = []
      dedupe seen (r : rs)
        | rwSection r == "In-progress", ident r `elem` seen = dedupe seen rs
        | rwSection r == "In-progress" = r : dedupe seen rs
        | otherwise = r : dedupe (ident r : seen) rs
      session (y, q) = PescSession (show y ++ "-" ++ sessionMonth q) (sessionSuffix q) (q ++ " " ++ show y)
        [ PescCourse (rwSubject r) (rwNumber r) (rwTitle r) (rwGrade r) (rwUnits r) (rwUnits r) Nothing
        | r <- keep, rwYear r == y, rwQuarter r == q ] Nothing
  pure PescDoc
    { pdDocumentId = "FOOTHILL-" ++ sid ++ "-audit-" ++ ymd
    , pdSource = "Foothill College (Degree Works audit, not a transcript)"
    , pdDestination = first ++ " " ++ lastName ++ " (personal record)"
    , pdPersonId = sid, pdFirst = first, pdMiddle = middle, pdLast = lastName
    , pdCareer = PescSummary Nothing Nothing gpa Nothing Nothing
    , pdSessions = map session keys }

-- ---------------------------------------------------------------------------------------------
-- Commands

ingestRequirements :: FilePath -> FilePath -> IO ()
ingestRequirements pdf out = do
  text <- pdfText pdf
  slots <- either (\e -> fail e) pure (requirementSlots text)
  let date = case [w | l <- lines text, "Audit date" `isInfixOf` l, w <- take 1 (drop 1 (dropWhile (/= "date") (words l)))] of
        d : _ -> d
        [] -> "?"
  BL.writeFile out (encode (object ["audit_date" .= date, "slots" .= map toSlotValue slots]))
  mapM_ (\s -> putStrLn (pad 14 (slId s) ++ " need " ++ show (slCount s) ++ "  codes=" ++ show (length (slCodes s)) ++ "  e.g. " ++ show (take 4 (slCodes s)))) slots
  where pad n s = s ++ replicate (n - length s) ' '

ingestFoothillPesc :: FilePath -> FilePath -> FilePath -> IO ()
ingestFoothillPesc pdf out xsd = do
  text <- pdfText pdf
  let (rows, printed) = parseRows text
      (bad, notes) = reconcile rows printed text
  putStrLn ("rows parsed=" ++ show (length rows))
  mapM_ (putStrLn . ("NOT CHECKABLE: " ++)) notes
  if null bad then putStrLn "reconciliation: block unit totals, class counts, total units applied and Area 1 GPA all match the audit"
  else mapM_ putStrLn ("RECONCILIATION FAILED:" : bad) >> exitFailure
  doc <- either fail pure (foothillDoc text rows)
  writePesc out doc
  r <- validatePesc xsd out
  case r of
    Right () -> putStrLn (out ++ " validates")
    Left err -> putStrLn err >> exitFailure
