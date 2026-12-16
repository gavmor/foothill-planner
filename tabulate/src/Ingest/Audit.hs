{-# LANGUAGE FlexibleContexts, OverloadedStrings #-}
-- | Read a Foothill Degree Works audit, as text:
--
--  * 'readAudit' is the one place the text is read: everything after it works on an 'AuditReading',
--    or on the narrower piece of one it needs, and never on the text again;
--  * 'auditSlots' is each unmet requirement's eligible-course list;
--  * 'reconcile' checks the course history against the figures the audit prints about itself;
--  * 'transcriptDoc' turns that history into a PESC document;
--  * 'arDegree' is the degree's own unit line, as the 'DegreeUnits' a plan's figures default from.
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
-- copied out of the Degree Works web worksheet (one cell per line, no columns -- see
-- "Ingest.DegreeWorks"). Which one it is is detected from the text, not configured.
--
-- Reading is partial by design. A copy may be cut off anywhere, and a worksheet prints only what the
-- student still owes, so neither \"this requirement is absent\" nor \"this record is half there\" is an
-- error: 'readAudit' returns what it read together with 'arMissing', a list of what it did not find.
--
-- Course codes are normalised to the schedule's form: \"ART F004A\" -> \"ART 4A\", \"C_S F018.\" -> \"C S 18\",
-- \"ENGL C1000\" unchanged.
module Ingest.Audit
  ( Slot'
  , SlotRule (..)
  , slotRulesPath
  , loadSlotRules
  , AuditReading (..)
  , readAudit
  , auditSlots
  , requirementSlots
  , requirementRows
  , unmatchedRules
  , codesFrom
  , normNumber
  , Row (..)
  , rowInProgress
  , Printed (..)
  , parseRows
  , reconcile
  , Header (..)
  , header
  , foothillDoc
  , anonymousDoc
  , transcriptDoc
  , splitFields
  , ingestRequirements
  , ingestFoothillPesc
  ) where

import Data.Aeson (FromJSON (..), eitherDecodeFileStrict, object, withObject, (.:), (.:?), (.!=), (.=), encode)
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAlphaNum, isDigit, isSpace, toLower)
import Data.List (find, isInfixOf, isPrefixOf, nub, sort, sortOn)
import Data.Maybe (fromMaybe, mapMaybe)
import Numeric (readFloat)
import System.Exit (exitFailure)
import Text.Regex.TDFA ((=~), getAllTextSubmatches)

import Ingest.DegreeWorks
  ( WebBlock (..), WebCourse (..), WebDoc (..)
  , blank, codesFrom, courseCode, gradesSet, indexOf, isDept, normNumber, readWebDoc, trim
  , unitsField, wcPartial )
import Ingest.Pdf
import Ingest.Pesc
import Requirements (DegreeUnits (..), Slot (..), toSlotValue)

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
  | twoColumn (lines text) = layoutRows (lines text)
  | otherwise = webRows (readWebDoc text)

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

-- | Web worksheet: the copy has no columns, so the cells are grouped by wording and blank lines
-- ("Ingest.DegreeWorks"). A block with nothing still needed against it -- an area the student has
-- met, a heading that only introduces its sub-headings -- contributes no row.
webRows :: WebDoc -> [(String, String)]
webRows doc = [(wbHeading b, unwords (wbNeeded b)) | b <- wdBlocks doc, not (null (wbNeeded b))]

-- ---------------------------------------------------------------------------------------------
-- Rows -> slots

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
  | otherwise = Just (Slot sid slabel sgroup (countFrom body) distinct codes Nothing Nothing Nothing)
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

-- | Everything one audit text yields, and -- just as important -- what it does not.
--
-- A worksheet copy is evidence, not a schema. It prints only unmet requirements, it may be a GE-only
-- extract with no major section at all, and a paste can stop mid-sentence. So nothing here is
-- required: 'arMissing' says in words what was looked for and not found, and the caller decides
-- whether that matters. The only failure is a text with no requirement and no course in it.
data AuditReading = AuditReading
  { arSlots   :: [Slot]
  , arRows    :: [(String, String)]              -- ^ every requirement row read, including ones that named no course
  , arCourses :: [Row]                           -- ^ the course history, as far as it is complete
  , arPrinted :: Printed                         -- ^ the figures the audit prints about itself
  , arDegree  :: Maybe DegreeUnits               -- ^ the degree's unit line; 'Nothing' when the text prints none
  , arHeader  :: Either String Header            -- ^ the page furniture naming the student, or what of it is absent
  , arMissing :: [String]
  } deriving (Eq, Show)

readAudit :: [SlotRule] -> String -> AuditReading
readAudit rules text = AuditReading slots rows courses printed (degreeOf courses printed) (header text) missing
  where
    rows = requirementRows text
    slots = uniqueIds (mapMaybe (slotFromRow rules) rows)
    (courses, printed) = parseRows text
    web = if twoColumn (lines text) then Nothing else Just (readWebDoc text)
    partial = length [c | d <- maybe [] (: []) web, c <- wdCourses d, wcPartial c]
    strays = length [s | s <- slots, slGroup s == "major"]
    dangling = [(lbl, n) | (lbl, body) <- rows, Just n <- [seeSection (trim body)], not (sectionPresent text n)]
    majorRows = [lbl | (lbl, _) <- rows, "Major Requirements" `isPrefixOf` lbl]
    shortfalls = [trim body | (_, body) <- rows, "major units are required" `isInfixOf` body]
    absent = "the programme's own requirements are not in this text"
    absentNotes = concat
      [ [ absent ++ ": it cross-references the section " ++ show n ++ " and does not contain it"
        | (lbl, n) <- dangling, "Major Requirements" `isPrefixOf` lbl ]
      , [ absent ++ ": it states a major unit shortfall (" ++ s ++ ") but never names the section those units are in"
        | null majorRows, s <- take 1 shortfalls ]
      ]
    missing = concat
      [ [ "no requirement rows: no line in this text says " ++ show stillNeeded | null rows ]
      , [ show (length rows) ++ " requirement row(s) read, none of which names a course code"
        | not (null rows), null slots ]
      , absentNotes
      , [ "this text cross-references a section it does not contain: " ++ show n
        | (lbl, n) <- dangling, not ("Major Requirements" `isPrefixOf` lbl) ]
      , [ show strays ++ " requirement row(s) matched no general-education rule, and there is no\
          \ programme section here for them to belong to, so they were read under their own labels"
        | strays > 0, not (null absentNotes) ]
      , [ "no course history: no line in this text is a course code with a grade against it" | null courses ]
      , [ show partial ++ " course record(s) cut short by the end of the text" | partial > 0 ]
      , [ "a \"Still needed:\" list ends in \"...\": the copy was truncated mid-list"
        | maybe False wdTruncated web ]
      , [ "general-education areas this text does not still need: " ++ unwords us
        | us <- [unmatchedRules rules slots], not (null us) ]
      ]

-- | @\"See Sample Cluster section\"@ -> @Just \"Sample Cluster\"@: a row that points at another part of
-- the worksheet rather than listing courses itself.
seeSection :: String -> Maybe String
seeSection body = case words body of
  "See" : rest@(_ : _) | last rest == "section" -> Just (unwords (init rest))
  _ -> Nothing

-- | Is the part a @See ... section@ row points at actually in this text? The worksheet copies the
-- heading verbatim into the reference, so the test is whether some other line begins with it. When
-- none does, that part of the audit was never pasted -- which is how a copy that stopped early, or a
-- general-education-only extract, announces itself without anything having to know what a major is.
sectionPresent :: String -> String -> Bool
sectionPresent text name =
  any (\l -> name `isPrefixOf` trim l) [l | l <- lines text, not (("See " ++ name) `isInfixOf` l)]

-- | The unmet requirement slots in an audit's text, as the planner's slot records. See 'readAudit':
-- a requirement the audit does not print is one the student has met, and an audit that lists no
-- course codes at all is still worth what it does say, so both are readings, not failures.
requirementSlots :: [SlotRule] -> String -> Either String [Slot]
requirementSlots rules = auditSlots . readAudit rules

-- | A reading's slots, refused only when the text it came from was not an audit at all.
auditSlots :: AuditReading -> Either String [Slot]
auditSlots reading
  | null (arRows reading) && null (arCourses reading) =
      Left ("nothing to read: no line in this text says " ++ show stillNeeded ++ ", and no line is a course code")
  | otherwise = Right (arSlots reading)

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

-- | Was the student still taking this class when the audit ran? Degree Works grades it @IP@ and, in
-- the printed worksheet, lists it again under an @In-progress@ block.
rowInProgress :: Row -> Bool
rowInProgress r = rwGrade r == "IP" || rwSection r == "In-progress"

-- | The figures the worksheet prints about itself: what a parse of its course history is checked
-- against, and where the degree's own unit line is read. A figure the text does not print is absent
-- here, never zero.
data Printed = Printed
  { prSections :: [(String, (Rational, Int))]   -- ^ section -> (units applied, classes applied)
  , prDegree   :: Maybe (Rational, Rational)    -- ^ the first @Units required \/ Units applied@ line, which is the degree's
  , prArea1Gpa :: Maybe Rational
  } deriving (Show, Eq)

-- | Split a layout line on runs of two or more spaces.
splitFields :: String -> [String]
splitFields = filter (not . null) . go [] 
  where
    go acc [] = [reverse acc]
    go acc (' ' : ' ' : rest) = reverse acc : go [] (dropWhile (== ' ') rest)
    go acc (c : rest) = go (c : acc) rest

quarters :: [String]
quarters = ["Winter", "Spring", "Summer", "Fall"]

parseRow :: String -> String -> Maybe Row
parseRow section line = go (splitFields (dropWhile isSpace line))
  where
    go (f1 : f2 : f3 : f4 : rest)
      | Just (s, n) <- courseCode f1, f3 `elem` gradesSet, Just u <- unitsField f4
      , (y : q : _) <- concatMap words rest, all isDigit y, length y == 4, q `elem` quarters
      = Just (Row section s n f2 f3 u (read y) q)
    go (_ : fs) = go fs
    go [] = Nothing

-- | Rows plus the figures the audit prints about itself. Both shapes of text are read; which one
-- this is is decided the same way 'requirementRows' decides it.
parseRows :: String -> ([Row], Printed)
parseRows text = (rows, printedFigures text sections)
  where
    (rows, sections)
      | twoColumn (lines text) = layoutParseRows text
      | otherwise = webParseRows (readWebDoc text)

-- | The degree line and the Area 1 GPA sit in the same words in either shape of text, so they are
-- read here once, beside the section totals the shape's own parser found.
printedFigures :: String -> [(String, (Rational, Int))] -> Printed
printedFigures text sections = Printed sections degree gpa
  where
    degree = case submatches "Units required: ([0-9]+(\\.[0-9]+)?)[[:space:]]+Units applied: ([0-9]+(\\.[0-9]+)?)" of
      [_, required, _, applied, _] -> (,) <$> readDec required <*> readDec applied
      _ -> Nothing
    gpa = case submatches ("AREA 1 - ENGLISH COMMUNICATION[[:space:]]+INCOMPLETE[[:space:]]+Units required: [0-9]+"
                           ++ "[[:space:]]+Units applied: [0-9]+[[:space:]]+Catalog year: [0-9-]+[[:space:]]+GPA: ([0-9.]+)") of
      [_, x] -> readDec x
      _ -> Nothing
    submatches :: String -> [String]
    submatches re = getAllTextSubmatches (text =~ re)

-- | The degree line with the in-progress units beside it. Those are the larger of what the
-- @In-progress@ block declares and what the listed in-progress classes add up to: a copy cut before
-- the block still lists the classes, each once however many sections repeat it.
degreeOf :: [Row] -> Printed -> Maybe DegreeUnits
degreeOf rows printed = do
  (required, applied) <- prDegree printed
  pure (DegreeUnits required applied (max declared listed))
  where
    declared = maybe 0 fst (lookup "In-progress" (prSections printed))
    listed = sum [u | (_, _, _, _, u) <- nub [(rwSubject r, rwNumber r, rwYear r, rwQuarter r, rwUnits r) | r <- rows, rowInProgress r]]

-- | The web copy lists a course as five lines rather than five columns, so there is no field
-- separator to split on. A record the copy cut short keeps no row here -- a course with no units and
-- no term reconciles against nothing -- but it is still counted, in 'arMissing'.
webParseRows :: WebDoc -> ([Row], [(String, (Rational, Int))])
webParseRows doc = ([r | Just r <- map row (wdCourses doc)], wdTotals doc)
  where
    row c = do
      u <- wcUnits c
      y <- wcYear c
      pure (Row (wcSection c) (wcSubject c) (wcNumber c) (wcTitle c) (wcGrade c) u y (wcSeason c))

layoutParseRows :: String -> ([Row], [(String, (Rational, Int))])
layoutParseRows text = go "Area 1C" (lines text) [] []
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

-- | Check the history against the figures the audit prints about itself; returns discrepancies plus notes on what cannot be checked.
-- The degree total and the Area 1 total are read off the audit, never assumed: a 90-unit associate degree and a
-- 12-unit Area 1 are this catalog's numbers, not every catalog's.
--
-- A figure the audit does not print is not a disagreement. The printed worksheet carries a
-- @Units required\/Units applied@ line and an Area 1 GPA; the text a browser copies carries neither,
-- and saying \"total applied 0 \/= printed Nothing\" of it would be reporting the absence of evidence
-- as evidence of a mismatch. Those cases are notes instead -- the second half of the pair -- so that
-- 'fst' stays what it claims to be: places the parse and the audit really contradict each other.
reconcile :: [Row] -> Printed -> ([String], [String])
reconcile rows printed = (bad, notes)
  where
    by s = [r | r <- rows, rwSection r == s]
    blockChecks = concat
      [ [ s ++ ": units " ++ show (sum (map rwUnits (by s))) ++ " /= printed " ++ show u | sum (map rwUnits (by s)) /= u ]
        ++ [ s ++ ": classes " ++ show (length (by s)) ++ " /= printed " ++ show c | length (by s) /= c ]
      | s <- ["Electives", "Not Counted", "In-progress"], Just (u, c) <- [lookup s (prSections printed)] ]
    applied = sum (map rwUnits (by "Electives")) + sum (map rwUnits (by "Area 1C"))
    totalCheck = case prDegree printed of
      Nothing -> []
      Just (_, n) | n == applied -> []
      Just (_, n) -> ["total applied " ++ show applied ++ " /= printed " ++ show (decStr n)]
    g = by "Area 1C"
    gpaCalc = if null g then Nothing
              else do ps <- mapM (\r -> (* rwUnits r) <$> points (rwGrade r)) g
                      let r = sum ps / sum (map rwUnits g)
                      pure (fromInteger (round (r * 100)) / 100 :: Rational)
    gpaCheck = case (gpaCalc, prArea1Gpa printed) of
      (_, Nothing) -> []
      (Just a, Just b) | a == b -> []
      other -> ["Area 1 GPA computed/printed mismatch: " ++ show other]
    bad = blockChecks ++ totalCheck ++ gpaCheck
    notes = concat
      [ [ "Overall GPA is printed but cannot be recomputed: the audit lists F/W courses with 0 units, so the F-grade attempted units behind the GPA are not shown." ]
      , [ "this text prints no \"Units required / Units applied\" line, so the " ++ decStr applied
          ++ " units this parse applied are checked against nothing"
        | prDegree printed == Nothing ]
      , [ "this text prints no Area 1 GPA, so the GPA this parse computed is checked against nothing"
        | prArea1Gpa printed == Nothing, gpaCalc /= Nothing ]
      ]

readDec :: String -> Maybe Rational
readDec s = case readFloat s of
  [(r, "")] -> Just r
  _ -> Nothing

-- ---------------------------------------------------------------------------------------------
-- PESC document

-- | The page furniture that names the student and dates the audit.
data Header = Header
  { hdStudentId :: String
  , hdName      :: String   -- ^ @Last, First M@
  , hdAuditDate :: String   -- ^ yyyymmdd
  , hdGpa       :: String   -- ^ overall, as printed
  } deriving (Show, Eq)

-- | The header of a printed worksheet, or the first part of it the text does not carry.
header :: String -> Either String Header
header text = do
  sid <- cap "^Student ID[[:space:]]+([0-9]+)"
  name <- cap "^Student name[[:space:]]+(.+)$"
  d <- cap "Audit date[[:space:]]+([0-9]+/[0-9]+/[0-9]+)"
  gpa <- maybe (Left "overall GPA not found") Right gpaLine
  pure (Header sid name (ymd d) gpa)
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
foothillDoc :: Header -> [Row] -> PescDoc
foothillDoc (Header sid name ymd gpa) rows = PescDoc
  { pdDocumentId = "FOOTHILL-" ++ sid ++ "-audit-" ++ ymd
  , pdSource = "Foothill College (Degree Works audit, not a transcript)"
  , pdDestination = first ++ " " ++ lastName ++ " (personal record)"
  , pdPersonId = sid, pdFirst = first, pdMiddle = middle, pdLast = lastName
  , pdCareer = PescSummary Nothing Nothing gpa Nothing Nothing
  , pdSessions = auditSessions rows }
  where
    (lastName, rest) = break (== ',') name
    ws = words (drop 1 rest)
    first = case ws of w : _ -> w; [] -> ""
    middle = unwords (drop 1 ws)

-- | The same document for a copy that carries no header at all.
--
-- The printed worksheet puts the student id, the name, the audit date and the overall GPA in page
-- furniture; the text a browser gives back when the worksheet is selected and copied has none of
-- them, so 'header' refuses it. The course history is still there, and it is the only part of this
-- document anything downstream reads, so it is worth building without an identity rather than
-- refusing it. The fields that would carry one are left empty on purpose: a record with no name in
-- it is the correct rendering of a copy with no name in it.
anonymousDoc :: [Row] -> PescDoc
anonymousDoc rows = PescDoc
  { pdDocumentId = "FOOTHILL-audit-copy-no-header"
  , pdSource = "Foothill College (Degree Works audit copied from the web worksheet, not a transcript)"
  , pdDestination = "the student (personal record)"
  , pdPersonId = "", pdFirst = "", pdMiddle = "", pdLast = ""
  , pdCareer = PescSummary Nothing Nothing "" Nothing Nothing
  , pdSessions = auditSessions rows }

-- | A reading's course history as a PESC document, and whether it had to be built without the
-- student's identity. A copy with no header keeps its history, so it gets 'anonymousDoc'; only a
-- reading with no course in it has nothing to build, and then the reason given is the header's.
transcriptDoc :: AuditReading -> Either String (PescDoc, Bool)
transcriptDoc reading = case arHeader reading of
  Right h -> Right (foothillDoc h rows, False)
  Left why
    | null rows -> Left why
    | otherwise -> Right (anonymousDoc rows, True)
  where rows = arCourses reading

-- | The course history as PESC sessions, oldest first. An In-progress row repeats a course already
-- listed under its requirement block; the repeat is dropped.
auditSessions :: [Row] -> [PescSession]
auditSessions rows = map session keys
  where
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

-- ---------------------------------------------------------------------------------------------
-- Commands

ingestRequirements :: FilePath -> FilePath -> FilePath -> IO ()
ingestRequirements dataDir pdf out = do
  text <- pdfText pdf
  rules <- loadSlotRules (slotRulesPath dataDir)
  let reading = readAudit rules text
  slots <- either (\e -> fail e) pure (requirementSlots rules text)
  let date = case [w | l <- lines text, "Audit date" `isInfixOf` l, w <- take 1 (drop 1 (dropWhile (/= "date") (words l)))] of
        d : _ -> d
        [] -> "?"
  BL.writeFile out (encode (object ["audit_date" .= date, "slots" .= map toSlotValue slots]))
  mapM_ (\s -> putStrLn (pad 22 (slId s) ++ pad 8 (slGroup s) ++ " need " ++ show (slCount s) ++ "  codes=" ++ show (length (slCodes s)) ++ "  e.g. " ++ show (take 4 (slCodes s)))) slots
  mapM_ (putStrLn . ("NOT IN THIS AUDIT: " ++)) (arMissing reading)
  where pad n s = s ++ replicate (max 1 (n - length s)) ' '

ingestFoothillPesc :: FilePath -> FilePath -> FilePath -> IO ()
ingestFoothillPesc pdf out xsd = do
  text <- pdfText pdf
  let (rows, printed) = parseRows text
      (bad, notes) = reconcile rows printed
  putStrLn ("rows parsed=" ++ show (length rows))
  mapM_ (putStrLn . ("NOT CHECKABLE: " ++)) notes
  if null bad then putStrLn "reconciliation: block unit totals, class counts, total units applied and Area 1 GPA all match the audit"
  else mapM_ putStrLn ("RECONCILIATION FAILED:" : bad) >> exitFailure
  doc <- either fail pure (flip foothillDoc rows <$> header text)
  writePesc out doc
  r <- validatePesc xsd out
  case r of
    Right () -> putStrLn (out ++ " validates")
    Left err -> putStrLn err >> exitFailure
