-- | The vocabulary of a Degree Works worksheet, and the line grammar of the copy a browser makes of one.
--
-- A /printed/ worksheet keeps its two columns, so "Ingest.Audit" can read it geometrically: the label
-- is at the left, its list is at the right, and a continuation is whatever is indented into the right
-- column. A worksheet /copied out of the web page/ keeps no geometry at all. Every cell lands flush
-- left on its own line, blank lines separate the cells, and the page's nesting is gone. What survives
-- is wording, order, and blank-line grouping, and that is all this module reads.
--
-- Four things are recovered, in this order, because each one is what makes the next visible:
--
--  1. the status phrase a heading carries (@Not complete@). That phrase is what marks a line as a
--     heading at all -- and the worksheet then /repeats the heading/, either glued to the end of the
--     same line with no separator, or alone on the next line. Both repeats are discarded here, so a
--     reader downstream never sees one requirement twice.
--  2. the cells hanging off a heading: its @Still needed:@ list, its @Unmet conditions@ sentences, and
--     its @Units applied@ \/ @Classes applied@ totals.
--  3. a course record, which is a line that is nothing but a course code, followed by its title,
--     grade, units and term, one per line, with blank lines between.
--  4. everything else, kept as prose, so that nothing is silently dropped.
--
-- A copy may stop at any line: a chat window truncates it, a selection ends early, a list ends in
-- @...@. So no reader here needs a closing marker -- a block ends at the next heading or at the end
-- of the text -- and a record that runs out of lines is returned half-read ('wcPartial') rather than
-- dropped or treated as an error.
module Ingest.DegreeWorks
  ( -- * Lines
    trim
  , blank
  , indexOf
    -- * Course codes
  , normNumber
  , isDept
  , codesFrom
  , courseCode
  , gradesSet
  , unitsField
  , termField
    -- * Status phrases
  , statusPhrases
  , splitStatus
    -- * The web copy, line by line
  , WebLine (..)
  , webLines
  , columnNames
    -- * The web copy, as a document
  , WebCourse (..)
  , wcPartial
  , WebBlock (..)
  , WebDoc (..)
  , readWebDoc
  , webSection
  ) where

import Data.Char (isAlpha, isDigit, isSpace, isUpper)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf, sortOn, tails)
import Numeric (readFloat)

-- ---------------------------------------------------------------------------------------------
-- Lines

trim :: String -> String
trim = dropWhile isSpace . reverse . dropWhile isSpace . reverse

blank :: String -> Bool
blank = all isSpace

-- | Index of the first occurrence of a substring.
indexOf :: String -> String -> Maybe Int
indexOf sub s = case [i | (i, t) <- zip [0 ..] (tails s), sub `isPrefixOf` t] of
  i : _ -> Just i
  [] -> Nothing

splitOnChar :: Char -> String -> [String]
splitOnChar sep s = case break (== sep) s of
  (a, _ : rest) -> a : splitOnChar sep rest
  (a, []) -> [a]

-- ---------------------------------------------------------------------------------------------
-- Course codes

-- | @\"F0*N\"@ or @\"CN\"@ with an optional trailing dot -> the course number; Nothing for anything else.
--
-- The trailing dot is a sentinel for \"this number has no letter suffix\", not punctuation: a worksheet
-- writes @F099.@ and @F099A@, never @F099@ and never @F099A.@, and writes @F099. or F098.@ mid-line.
-- So the dot is stripped and never read as the end of a sentence. A short form such as @F42XY@ is two
-- digits and two letters and is a number like any other.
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

-- | @\'ZZZZ F099. or F099A or YYYY F097.\'@ -> @[\"ZZZZ 99\",\"ZZZZ 99A\",\"YYYY 97\"]@: a bare number
-- inherits the last department. A token that is neither -- a word, an @...@ where the copy was cut
-- off, a number the truncation mangled -- contributes nothing and stops nothing.
codesFrom :: String -> [String]
codesFrom = go Nothing . words
  where
    go _ [] = []
    go dept (t : ts)
      | t == "or" = go dept ts
      | Just n <- normNumber t, Just d <- dept = (map (\c -> if c == '_' then ' ' else c) d ++ " " ++ n) : go dept ts
      | isDept t = go (Just t) ts
      | otherwise = go dept ts

-- | @\"ZZZZ F099.\"@ -> @(\"ZZZZ\",\"99\")@; subject 2-5 capitals.
courseCode :: String -> Maybe (String, String)
courseCode f = case words f of
  [s, n] | length s >= 2, length s <= 5, all isUpper s, Just num <- normNumber n -> Just (s, num)
  _ -> Nothing

gradesSet :: [String]
gradesSet = ["A-", "A", "B+", "B-", "B", "C+", "C-", "C", "D", "F", "W", "P", "NP", "IP"]

-- | @\"(0)\"@ or @\"5\"@ or @\"4.5\"@ -> units. Parentheses are the worksheet's in-progress marker; they
-- go with the grade @IP@, and the caller may check that the two agree.
unitsField :: String -> Maybe Rational
unitsField f = case readFloat inner of
    [(r, "")] -> Just r
    _ -> Nothing
  where
    inner = case f of
      '(' : r | not (null r), last r == ')' -> init r
      _ -> f

-- | @\"2025 Fall Westvale\"@ -> the year, the season, and where it was taken. The third token is a
-- place, not a term-type word such as \"Quarter\", and a copy that wrapped it onto the next line
-- leaves it empty.
termField :: String -> Maybe (Int, String, String)
termField f = case words f of
  [y, s] | yearLike y, seasonLike s -> Just (read y, s, "")
  [y, s, c] | yearLike y, seasonLike s, not (null c) -> Just (read y, s, c)
  _ -> Nothing
  where
    yearLike y = length y == 4 && all isDigit y
    seasonLike s = case s of
      c : cs -> isUpper c && not (null cs) && all isAlpha cs
      [] -> False

-- ---------------------------------------------------------------------------------------------
-- Status phrases

-- | The phrases a worksheet ends a heading with. Longest first, so a phrase is never cut short by one
-- that happens to start at the same place.
statusPhrases :: [String]
statusPhrases =
  [ "When the in-progress classes are completed this requirement should be complete"
  , "When the in-progress classes are completed this requirement will be complete"
  , "Requirement is complete"
  , "Not complete"
  ]

-- | Split a heading line at its status phrase: @(heading, phrase, whatever followed the phrase)@.
--
-- What follows is the worksheet's own repeat of the heading, glued on with no separator at all, and
-- is usually equal to the heading. A line with a phrase but no heading before it is not a heading
-- line, so it is left alone.
splitStatus :: String -> Maybe (String, String, String)
splitStatus l = case sortOn (\(i, p) -> (i, negate (length p))) hits of
  (i, p) : _ | not (null (trim (take i l))) -> Just (trim (take i l), p, trim (drop (i + length p) l))
  _ -> Nothing
  where hits = [(i, p) | p <- statusPhrases, Just i <- [indexOf p l]]

-- ---------------------------------------------------------------------------------------------
-- The web copy, line by line

-- | One line of a copied worksheet, named by what it is. Everything a later phase needs to know about
-- a line is decided here, with one exception: the four cells of a course record are read positionally
-- (see 'readWebDoc'), because a title in capitals and a heading in capitals are the same string.
data WebLine
  = WBlank
  | WColumns                 -- ^ the @Course Title Grade Units Term Repeated@ header, which never has a row under it
  | WPreamble String         -- ^ @[...] All Courses must be completed with a Grade of \'C\' or better@
  | WStillNeeded             -- ^ @Still needed:@, alone on its line
  | WUnmet                   -- ^ @Unmet conditions for this set of requirements:@, alone on its line
  | WStatus String String    -- ^ a heading and the status phrase it carries; the repeat is already gone
  | WApplied String String   -- ^ @Units applied: 18@ -> @WApplied \"Units applied\" \"18\"@
  | WCode String String      -- ^ a line that is nothing but a course code: subject, number
  | WText String             -- ^ anything else, still as the worksheet wrote it
  deriving (Eq, Show)

-- | The column header of the course table. The copy renders it either as one tab-separated line or as
-- one line per column name; both are the same header, and neither is ever followed by a data row.
columnNames :: [String]
columnNames = ["Course", "Title", "Grade", "Units", "Term", "Repeated"]

countedFields :: [String]
countedFields = ["Units required", "Units applied", "Classes required", "Classes applied"]

webLines :: [String] -> [WebLine]
webLines = go . map trim
  where
    go [] = []
    go ls@(l : rest)
      | Just n <- columnRun ls = WColumns : go (drop n ls)
      | null l = WBlank : go rest
      | tabColumns l = WColumns : go rest
      | preamble l = WPreamble l : go rest
      | l == "Still needed:" = WStillNeeded : go rest
      | l == "Unmet conditions for this set of requirements:" = WUnmet : go rest
      | Just (h, p, dup) <- splitStatus l =
          let (extra, rest') = afterStatus h dup rest in WStatus h p : extra ++ go rest'
      | Just (k, v) <- applied l = WApplied k v : go rest
      | Just (s, n) <- courseCode l = WCode s n : go rest
      | otherwise = WText l : go rest

    -- The heading the worksheet repeated: glued to the status line, or alone on the next line.
    afterStatus h dup rest
      | dup == h = ([], rest)
      | null dup, r : rs <- rest, r == h = ([], rs)
      | null dup = ([], rest)
      | otherwise = ([WText dup], rest)

    columnRun ls = case span (`elem` columnNames) ls of
      (hs, _) | length hs >= 3, take 1 hs == ["Course"] -> Just (length hs)
      _ -> Nothing

    tabColumns l = case splitOnChar '\t' l of
      fs@(_ : _ : _) -> all ((`elem` columnNames) . trim) fs
      _ -> False

    preamble l = "All Courses must be completed with a Grade of" `isInfixOf` l

    applied l = case break (== ':') l of
      (k, ':' : v) | k `elem` countedFields, not (null (trim v)), all isDigit (trim v) -> Just (k, trim v)
      _ -> Nothing

-- ---------------------------------------------------------------------------------------------
-- The web copy, as a document

-- | A course as the copy lists it: the code on its own line, then the four cells that followed it.
-- Any of the four may be missing, because the copy may have ended in the middle of the record.
data WebCourse = WebCourse
  { wcSection :: String
  , wcSubject :: String
  , wcNumber  :: String
  , wcTitle   :: String
  , wcGrade   :: String
  , wcUnits   :: Maybe Rational
  , wcYear    :: Maybe Int
  , wcSeason  :: String
  , wcSchool  :: String
  } deriving (Eq, Show)

-- | Did the text run out before this record did?
wcPartial :: WebCourse -> Bool
wcPartial c = null (wcTitle c) || null (wcGrade c) || wcUnits c == Nothing || wcYear c == Nothing

-- | A heading and the cells hanging off it. A sub-heading inside an area (@Physical Sciences@) is a
-- block like any other: the worksheet tells them apart by nothing, so neither does this.
data WebBlock = WebBlock
  { wbHeading    :: String
  , wbStatus     :: Maybe String
  , wbNeeded     :: [String]   -- ^ the lines of its @Still needed:@ cell
  , wbConditions :: [String]   -- ^ the lines of its @Unmet conditions@ cell
  } deriving (Eq, Show)

data WebDoc = WebDoc
  { wdBlocks    :: [WebBlock]
  , wdCourses   :: [WebCourse]
  , wdTotals    :: [(String, (Rational, Int))]   -- ^ section -> (units applied, classes applied)
  , wdNotes     :: [String]                      -- ^ lines no cell claimed: prose, headers, the student's own facts
  , wdTruncated :: Bool                          -- ^ a list in this copy ends in @...@
  } deriving (Eq, Show)

-- | The section a course belongs to, as the course history names them. A heading the history has no
-- name for is its own section.
webSection :: String -> String
webSection lbl = case [s | s <- ["Electives", "Not Counted", "In-progress", "Area 1C"], s `isPrefixOf` lbl] of
  s : _ -> s
  [] -> if null lbl then "Area 1C" else lbl

data Reading = Reading
  { rdCur     :: Maybe WebBlock
  , rdBlocks  :: [WebBlock]
  , rdCourses :: [WebCourse]
  , rdTotals  :: [(String, (Rational, Int))]
  , rdNotes   :: [String]
  , rdTrunc   :: Bool
  }

readWebDoc :: String -> WebDoc
readWebDoc text = finish (go (webLines (lines text)) start)
  where
    start = Reading Nothing [] [] [] [] False

    finish s = let s' = close s
               in WebDoc (reverse (rdBlocks s')) (reverse (rdCourses s')) (reverse (rdTotals s'))
                         (reverse (rdNotes s')) (rdTrunc s')

    close s = case rdCur s of
      Nothing -> s
      Just b -> s { rdCur = Nothing, rdBlocks = b : rdBlocks s }

    open h st s = (close s) { rdCur = Just (WebBlock h st [] []) }

    -- A cell found before any heading still belongs somewhere; give it an unnamed block.
    onBlock f s = case rdCur s of
      Just b -> s { rdCur = Just (f b) }
      Nothing -> s { rdCur = Just (f (WebBlock "" Nothing [] [])) }

    heading s = maybe "" wbHeading (rdCur s)

    go [] s = s
    go (w : ws) s = case w of
      WBlank -> go ws s
      WColumns -> go ws s
      WPreamble _ -> go ws s
      WStatus h p -> go ws (open h (Just p) s)
      WStillNeeded ->
        let (payload, ws') = cell ws
        in go ws' (onBlock (\b -> b { wbNeeded = wbNeeded b ++ payload })
                     s { rdTrunc = rdTrunc s || any cutOff payload })
      WUnmet ->
        let (payload, ws') = cell ws
        in go ws' (onBlock (\b -> b { wbConditions = wbConditions b ++ payload }) s)
      WApplied _ _ ->
        let (as, ws') = appliedRun (w : ws)
        in go ws' (addTotals (webSection (heading s)) as s)
      WCode subject number ->
        let (c, ws') = record (webSection (heading s)) subject number ws
        in go ws' s { rdCourses = c : rdCourses s }
      WText t
        | opensCell ws -> go ws (open t Nothing s)
        | otherwise -> go ws s { rdNotes = t : rdNotes s }

    cutOff p = "..." `isSuffixOf` trim p

    -- One cell: the lines after its marker, up to the blank line that ends it. The marker and its
    -- content are separated by a blank line in some copies and by nothing in others.
    cell = collect [] . dropWhile (== WBlank)
      where
        collect acc (WText t : rest) = collect (t : acc) rest
        collect acc rest = (reverse acc, rest)

    -- Is this line a label rather than prose? It is, when a cell of its own follows it.
    opensCell ws = case dropWhile (== WBlank) ws of
      WStillNeeded : _ -> True
      WUnmet : _ -> True
      WColumns : _ -> True
      WApplied _ _ : _ -> True
      WCode _ _ : _ -> True
      _ -> False

    appliedRun (WApplied k v : rest) = let (as, r) = appliedRun rest in ((k, v) : as, r)
    appliedRun rest = ([], rest)

    addTotals sec as s = case (lookup "Units applied" as, lookup "Classes applied" as) of
      (Just u, Just c) | Just u' <- unitsField u, [(c', "")] <- reads c ->
        s { rdTotals = (sec, (u', c')) : rdTotals s }
      _ -> s

    -- The four cells after a code line, read by position: the worksheet gives them no labels, and a
    -- cell that does not look like the one expected ends the record instead of shifting the rest.
    -- A fifth is read only when the term cell came up short: a copy that wrapped the campus onto the
    -- next line leaves it there, flush against the term and with no blank line between.
    record sec subject number ws0 =
      let (ttl, ws1) = slot isTitle ws0
          (gr, ws2) = slot (`elem` gradesSet) ws1
          (un, ws3) = slot (\t -> unitsField t /= Nothing) ws2
          (tm, ws4) = slot (\t -> termField t /= Nothing) ws3
          (y, season, school) = case termField =<< tm of
            Just (a, b, c) -> (Just a, b, c)
            Nothing -> (Nothing, "", "")
          (wrapped, ws5) = if y /= Nothing && null school then adjacent isCampus ws4 else (Nothing, ws4)
      in ( WebCourse sec subject number (maybe "" id ttl) (maybe "" id gr) (unitsField =<< un) y season
             (if null school then maybe "" id wrapped else school)
         , ws5 )

    isTitle t = not (t `elem` gradesSet) && unitsField t == Nothing && termField t == Nothing

    isCampus t = case words t of
      [w] -> length w >= 3 && notElem w gradesSet && capitalised w
      _ -> False
      where
        capitalised s = case s of
          c : cs -> isUpper c && all isAlpha cs
          [] -> False

    slot ok ws = case dropWhile (== WBlank) ws of
      WText t : rest | ok t -> (Just t, rest)
      _ -> (Nothing, ws)

    adjacent ok ws = case ws of
      WText t : rest | ok t -> (Just t, rest)
      _ -> (Nothing, ws)
