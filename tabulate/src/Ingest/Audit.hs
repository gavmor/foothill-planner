{-# LANGUAGE FlexibleContexts, OverloadedStrings #-}
-- | Read a Foothill Degree Works audit, as text:
--
--  * 'requirementSlots' copies each unmet requirement's eligible-course list out of the audit text;
--  * 'parseRows' / 'reconcile' read the course history and check it against the audit's own totals;
--  * 'foothillDoc' turns that history into a PESC document.
--
-- No major is named here. A requirement row is found structurally -- it is a label with
-- @Still needed:@ against it -- and is then classified by the rules in @DATA\/audit-slot-rules.json@,
-- which describe the General Education areas of a catalog year and nothing else. A row no rule
-- matches is a requirement of whatever programme the audit is for: it keeps the audit's own label
-- and the neutral group @\"major\"@ that 'Ingest.Catalog' also writes. Adding a major therefore
-- needs no change here and no change to the rules file.
--
-- Two shapes of text are read: @pdftotext -layout@ output of the printed worksheet (label at the
-- left, @Still needed:@ list at the right, continuations indented into the right column) and text
-- copied out of the Degree Works web worksheet (one cell per line, no columns). Which one it is is
-- detected from the text, not configured.
--
-- Course codes are normalised to the schedule's form: \"ART F004A\" -> \"ART 4A\", \"C_S F018.\" -> \"C S 18\",
-- \"ENGL C1000\" unchanged.
module Ingest.Audit
  ( Slot'
  , SlotRule (..)
  , slotRulesPath
  , loadSlotRules
  , requirementSlots
  , requirementRows
  , unmatchedRules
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

import Data.Aeson (FromJSON (..), eitherDecodeFileStrict, object, withObject, (.:), (.:?), (.!=), (.=), encode)
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAlphaNum, isDigit, isSpace, isUpper, toLower)
import Data.List (find, isInfixOf, isPrefixOf, nub, sort, sortOn, tails)
import Data.Maybe (fromMaybe, mapMaybe)
import Numeric (readFloat)
import System.Exit (exitFailure)
import Text.Regex.TDFA ((=~), getAllTextSubmatches)

import Ingest.Pdf
import Ingest.Pesc
import Requirements (Slot (..), toSlotValue)

type Slot' = Slot

-- ---------------------------------------------------------------------------------------------
-- The slot rules: General Education, as data

-- | How to recognise one standard requirement row by the label the audit prints for it. These are
-- a catalog-year fact (the GE areas), not a student fact and not a major fact, so they are data.
data SlotRule = SlotRule
  { srId       :: String
  , srLabel    :: String
  , srGroup    :: String
  , srDistinct :: Bool     -- ^ the audit may not print its \"two disciplines\" note; this is the fallback
  , srMatch    :: String   -- ^ POSIX regex, matched against the label the audit printed
  } deriving (Show, Eq)

newtype SlotRuleFile = SlotRuleFile [SlotRule]

instance FromJSON SlotRule where
  parseJSON = withObject "audit slot rule" $ \o ->
    SlotRule <$> o .: "id"
             <*> o .:? "label" .!= ""
             <*> o .: "group"
             <*> o .:? "distinct_subjects" .!= False
             <*> o .: "match"

instance FromJSON SlotRuleFile where
  parseJSON = withObject "audit slot rules" $ \o -> SlotRuleFile <$> o .: "rules"

-- | Where the rules live under a data directory.
slotRulesPath :: FilePath -> FilePath
slotRulesPath dataDir = dataDir ++ "/audit-slot-rules.json"

loadSlotRules :: FilePath -> IO [SlotRule]
loadSlotRules f = eitherDecodeFileStrict f >>= either (\e -> fail (f ++ ": " ++ e)) (\(SlotRuleFile rs) -> pure rs)

-- ---------------------------------------------------------------------------------------------
-- Requirement rows

matches :: String -> String -> Bool
matches s re = s =~ re

trim :: String -> String
trim = dropWhile isSpace . reverse . dropWhile isSpace . reverse

blank :: String -> Bool
blank = all isSpace

-- | Index of the first occurrence of a substring.
indexOf :: String -> String -> Maybe Int
indexOf sub s = case [i | (i, t) <- zip [0 ..] (tails s), sub `isPrefixOf` t] of
  i : _ -> Just i
  [] -> Nothing

-- | Split at the first occurrence of a marker (marker dropped from the second part's start only when found).
breakOn :: String -> String -> (String, String)
breakOn marker s = go [] s
  where
    go acc r | marker `isPrefixOf` r = (reverse acc, drop (length marker) r)
             | otherwise = case r of
                 [] -> (reverse acc, [])
                 c : cs -> go (c : acc) cs

stillNeeded :: String
stillNeeded = "Still needed:"

-- | One requirement as the audit prints it: the label at the left, and everything the audit says
-- against it, with the @Still needed:@ marker already removed.
requirementRows :: String -> [(String, String)]
requirementRows text
  | twoColumn ls = layoutRows ls
  | otherwise = webRows ls
  where ls = lines text

-- | Is this the printed worksheet? Only there does a label share a line with its @Still needed:@ list.
twoColumn :: [String] -> Bool
twoColumn = any labelled
  where labelled l = case indexOf stillNeeded l of
          Just i -> not (blank (take i l))
          Nothing -> False

-- | @pdftotext -layout@: the gutter is wherever this row's own @Still needed:@ starts, so no fixed
-- column is assumed. Continuation lines are the lines that follow with nothing in the label column;
-- a line with nothing in the body column, and no blank line before it, continues the label (an audit
-- wraps \"AREA 2 - MATHEMATICAL CONCEPTS &\" onto \"QUANTITATIVE REASONING\"). Anything else ends the row.
layoutRows :: [String] -> [(String, String)]
layoutRows = go
  where
    go [] = []
    go (l : rest) = case indexOf stillNeeded l of
      Just i | not (blank (take i l)) ->
        let (lbl, body, rest') = collect i (trim (take i l)) [drop (i + length stillNeeded) l] False rest
        in (lbl, unwords (map trim body)) : go rest'
      _ -> go rest
    collect _ lbl body _ [] = (lbl, reverse body, [])
    collect i lbl body gap (l : rest)
      | blank l = collect i lbl body True rest
      | l == "\f" || all (\c -> c == '\f' || isSpace c) l = collect i lbl body True rest
      | blank (take i l) = collect i lbl (drop i l : body) gap rest
      | blank (drop i l) && not gap = collect i (lbl ++ " " ++ trim l) body gap rest
      | otherwise = (lbl, reverse body, l : rest)

-- | Web worksheet: every cell is its own line, so the label is the line before @Still needed:@ and
-- the list is the lines after it, up to the blank line that ends the cell.
webRows :: [String] -> [(String, String)]
webRows = go Nothing . map trim
  where
    go _ [] = []
    go prev (l : rest)
      | l == stillNeeded = case prev of
          Just lbl -> let (body, rest') = break null rest in (lbl, unwords body) : go Nothing rest'
          Nothing -> go Nothing rest
      | null l = go prev rest
      | otherwise = go (Just l) rest

-- ---------------------------------------------------------------------------------------------
-- Rows -> slots

-- | \"F0*N\" or \"CN\" with an optional trailing dot -> the course number; Nothing for anything else.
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

-- | @"Intro to Design/Graphic Comm"@ -> @"major-intro-to-design-graphic-comm"@.
slugify :: String -> String
slugify = ("major-" ++) . trimDash . squash . map keep . map toLower
  where
    keep c = if isAlphaNum c then c else '-'
    squash ('-' : '-' : r) = squash ('-' : r)
    squash (c : r) = c : squash r
    squash [] = []
    trimDash = reverse . dropWhile (== '-') . reverse . dropWhile (== '-')

-- | The audit's own note about a requirement, when it prints one: "two academic disciplines are
-- required" is the audit saying @distinct_subjects@, whatever area it says it about.
saysDistinct :: String -> Bool
saysDistinct note = any (`isInfixOf` map toLower note)
  ["disciplines are required", "different subjects", "distinct subjects"]

-- | One requirement row as a slot, or Nothing when the row names no courses (the audit's prose
-- rows -- "Major Units", "Cal-GETC", "90 transferable units required" -- name none).
slotFromRow :: [SlotRule] -> (String, String) -> Maybe Slot
slotFromRow rules (lbl, raw)
  | null codes = Nothing
  | otherwise = Just (Slot sid slabel sgroup (countFrom body) distinct codes Nothing)
  where
    (body, note) = breakOn "NOTE:" raw
    codes = sort (nub (codesFrom (dropToList body)))
    rule = find ((lbl `matches`) . srMatch) rules
    sid = maybe (slugify lbl) srId rule
    slabel = maybe ("Major: " ++ lbl) srLabel rule
    sgroup = maybe "major" srGroup rule
    distinct = saysDistinct note || maybe False srDistinct rule

-- | Give repeated ids a suffix, so two rows that reduce to the same name stay two slots.
uniqueIds :: [Slot] -> [Slot]
uniqueIds = go []
  where
    go _ [] = []
    go seen (s : ss) =
      let n = length (filter (== slId s) seen)
          s' = if n == 0 then s else s { slId = slId s ++ "-" ++ show (n + 1) }
      in s' : go (slId s : seen) ss

-- | The unmet requirement slots in an audit's text, as the planner's slot records. Partial by
-- design: a requirement the audit does not print is one the student has met, not a parse error,
-- so the slots that were found are returned and only a document with no requirement rows at all
-- is a failure.
requirementSlots :: [SlotRule] -> String -> Either String [Slot]
requirementSlots rules text
  | null rows = Left ("no requirement blocks found: no line in the audit says " ++ show stillNeeded)
  | null slots = Left ("found " ++ show (length rows) ++ " requirement block(s) but none listed any course codes")
  | otherwise = Right slots
  where
    rows = requirementRows text
    slots = uniqueIds (mapMaybe (slotFromRow rules) rows)

-- | The rules that matched nothing in this audit: requirements the student has already met, or
-- requirements this audit prints under a label the rules do not know. Reported, never fatal.
unmatchedRules :: [SlotRule] -> [Slot] -> [String]
unmatchedRules rules slots = [srId r | r <- rules, srId r `notElem` map slId slots]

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
      | Just (u, c) <- headerLine "Electives" l = go "Electives" rest rows (("Electives", (u, c)) : printed)
      | Just (nm, u, c) <- counted l = go nm rest rows ((nm, (u, c)) : printed)
      | Just r <- parseRow sec l = go sec rest (r : rows) printed
      | otherwise = go sec rest rows printed
      where l = dropWhile isSpace (reverse (dropWhile isSpace (reverse raw)))
    headerLine nm l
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
-- The degree total and the Area 1 total are read off the audit, never assumed: a 90-unit associate degree and a
-- 12-unit Area 1 are this catalog's numbers, not every catalog's.
reconcile :: [Row] -> [(String, (Rational, Int))] -> String -> ([String], [String])
reconcile rows printed text = (bad, notes)
  where
    by s = [r | r <- rows, rwSection r == s]
    blockChecks = concat
      [ [ s ++ ": units " ++ show (sum (map rwUnits (by s))) ++ " /= printed " ++ show u | sum (map rwUnits (by s)) /= u ]
        ++ [ s ++ ": classes " ++ show (length (by s)) ++ " /= printed " ++ show c | length (by s) /= c ]
      | s <- ["Electives", "Not Counted", "In-progress"], Just (u, c) <- [lookup s printed] ]
    applied = sum (map rwUnits (by "Electives")) + sum (map rwUnits (by "Area 1C"))
    totalPrinted = capture2 "Units required: ([0-9]+)[[:space:]]+Units applied: ([0-9]+)"
    totalCheck = case totalPrinted of
      Just (_, n) | fromInteger (read n) == applied -> []
      other -> ["total applied " ++ show applied ++ " /= printed " ++ show (snd <$> other)]
    g = by "Area 1C"
    gpaCalc = if null g then Nothing
              else do ps <- mapM (\r -> (* rwUnits r) <$> points (rwGrade r)) g
                      let r = sum ps / sum (map rwUnits g)
                      pure (fromInteger (round (r * 100)) / 100 :: Rational)
    gpaPrinted = capture ("AREA 1 - ENGLISH COMMUNICATION[[:space:]]+INCOMPLETE[[:space:]]+Units required: [0-9]+"
                          ++ "[[:space:]]+Units applied: [0-9]+[[:space:]]+Catalog year: [0-9-]+[[:space:]]+GPA: ([0-9.]+)")
    gpaCheck = case (gpaCalc, gpaPrinted >>= readDec) of
      (Just a, Just b) | a == b -> []
      other -> ["Area 1 GPA computed/printed mismatch: " ++ show other]
    bad = blockChecks ++ totalCheck ++ gpaCheck
    notes = ["Overall GPA is printed but cannot be recomputed: the audit lists F/W courses with 0 units, so the F-grade attempted units behind the GPA are not shown."]
    capture :: String -> Maybe String
    capture re = case getAllTextSubmatches (text =~ re) :: [String] of
      [_, x] -> Just x
      _ -> Nothing
    capture2 :: String -> Maybe (String, String)
    capture2 re = case getAllTextSubmatches (text =~ re) :: [String] of
      [_, x, y] -> Just (x, y)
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

ingestRequirements :: FilePath -> FilePath -> FilePath -> IO ()
ingestRequirements dataDir pdf out = do
  text <- pdfText pdf
  rules <- loadSlotRules (slotRulesPath dataDir)
  slots <- either (\e -> fail e) pure (requirementSlots rules text)
  let date = case [w | l <- lines text, "Audit date" `isInfixOf` l, w <- take 1 (drop 1 (dropWhile (/= "date") (words l)))] of
        d : _ -> d
        [] -> "?"
  BL.writeFile out (encode (object ["audit_date" .= date, "slots" .= map toSlotValue slots]))
  mapM_ (\s -> putStrLn (pad 22 (slId s) ++ pad 8 (slGroup s) ++ " need " ++ show (slCount s) ++ "  codes=" ++ show (length (slCodes s)) ++ "  e.g. " ++ show (take 4 (slCodes s)))) slots
  case unmatchedRules rules slots of
    [] -> pure ()
    us -> putStrLn ("general-education areas this audit does not still need: " ++ unwords us)
  where pad n s = s ++ replicate (max 1 (n - length s)) ' '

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
