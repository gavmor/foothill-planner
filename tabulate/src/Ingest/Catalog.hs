{-# LANGUAGE OverloadedStrings #-}
-- | Turn a Foothill catalog degree page into requirement slots.
--
-- Source: https://catalog.foothill.edu/degrees-certificates/<slug>/
-- One slot per required course (an "or" line adds an alternative to the slot above); a choice block
-- ("Select 15 units from the following:", "And complete one course from List B:") becomes one slot
-- holding every listed code. The block's class count comes from the units the page prints in its own
-- Units column, converted at 5 units per class rounded up, and falls back to the figure in the prose
-- when the column is blank. Unit choices record their requested floor. A multi-course List choice
-- with a printed range also records its block-wide lower bound and its explicit course floor.
--
-- A block ends at the next choice block, or at a course the page does not indent: the catalog indents
-- every course a block lists, so a flush course is a required course again ('pageRows' keeps that
-- indentation where 'pageLines' does not). A block that asks for courses "from each area" and lists its
-- courses under "Area 1: ...", "Area 2: ..." lines becomes one slot per area; if any course sits
-- outside an area, or there are fewer than two areas, the block stays one slot.
--
-- Those same Units-column figures are summed per slot into 'parseCatalog'\'s second result, so the
-- parse can be checked against the unit total the page declares ('declaredUnits', 'declaredTotal')
-- instead of only eyeballed against it.
module Ingest.Catalog
  ( parseProgram
  , parseCatalog
  , pageLines
  , pageRows
  , Line (..)
  , declaredUnits
  , declaredTotal
  , isCode
  , Program (..)
  , UnitCheck (..)
  , checkUnits
  , unreadableReason
  , programDocument
  , programDocumentNamed
  , unreadableDocument
  , pageTitle
  , awardTypes
  , awardKind
  , catalogIndex
  , programAnchors
  , programLines
  , ingestCatalog
  , ingestIndex
  , listPrograms
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, try)
import Data.Aeson (Value, object, (.=), encode)
import Data.Aeson.Types (Pair)
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAlpha, isAlphaNum, isDigit, isLower, isSpace, isUpper, toLower)
import Data.List (isInfixOf, isPrefixOf, nub, sort, stripPrefix)
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import Data.Time (UTCTime, defaultTimeLocale, formatTime, getCurrentTime)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist)
import System.FilePath (takeDirectory)
import Text.HTML.TagSoup

import Ingest.Html
import Ingest.Http
import Requirements (Slot (..))

indexUrl :: String
indexUrl = "https://catalog.foothill.edu/degrees-certificates/"

pageUrl :: String -> String
pageUrl slug = indexUrl ++ slug ++ "/"

-- | A line of the page's text, and whether the page indented it inside a choice block. The catalog
-- indents every course a block lists ("blockindent") and leaves a required course's row flush, so the
-- indentation is what tells the parser a block has ended.
data Line = Line
  { lnText     :: String
  , lnIndented :: Bool
  } deriving (Show, Eq)

-- | The page's lines, each with its indentation, with scripts removed and non-breaking spaces normalised.
pageRows :: String -> [Line]
pageRows page = go False (parsePage page)
  where
    go _ [] = []
    go _ (TagOpen "div" attrs : rest)
      | "blockindent" `elem` words (fromMaybe "" (lookup "class" attrs)) = go True rest
    go _ (TagClose "div" : rest) = go False rest
    go inBlock (TagText t : rest) =
      [Line l inBlock | raw <- lines t, let l = clean raw, not (null l)] ++ go inBlock rest
    go inBlock (_ : rest) = go inBlock rest

-- | Lines of text, one per text node line, with scripts removed and non-breaking spaces normalised.
pageLines :: String -> [String]
pageLines = map lnText . pageRows

-- | "CHEM 1A", "C S 2A", "MATH 1AH", "ENGL C1000", "PSYC C1000H": upper-case subject (optionally "C S"),
-- then a number with optional letters; a Common Course Numbering number starts with "C".
isCode :: String -> Bool
isCode s = case words s of
  [subj, num] -> subject subj && number num
  [a, [b], num] -> subject a && isUpper b && number num
  _ -> False
  where
    subject w = not (null w) && all isUpper w
    number w = case span isDigit (fromMaybe w (stripPrefix "C" w)) of
      (_ : _, rest) -> all isUpper rest
      _ -> False

isUnitsLine :: String -> Bool
isUnitsLine s = case words (map (\c -> if c == '-' then ' ' else c) s) of
  ws@(_ : _) -> length ws <= 2 && all (\w -> not (null w) && all (\c -> isDigit c || c == '.') w && any isDigit w) ws
  [] -> False

-- | What a choice block asks for, in its own words.
data Ask = AskCourses Int | AskUnits Rational

-- | "Select 15 units from the following:" -> 15 units; "Select 16-18 units ..." -> 16 units;
-- "Select two courses ..." -> 2 courses; "And complete one course from List B:" -> 1 course.
selectLine :: String -> Maybe Ask
selectLine l = case dropWhile conjunction (words (map toLower l)) of
  (v : "at" : "least" : n : u : _) | verb v -> build n u
  (v : n : u : _) | verb v -> build n u
  _ -> Nothing
  where
    conjunction w = w `elem` ["and", "also", "then"]
    verb w = w `elem` ["select", "complete", "choose", "take"]
    build n u
      | "unit" `isPrefixOf` u = AskUnits <$> unitFigure n
      | "course" `isPrefixOf` u || "class" `isPrefixOf` u = AskCourses <$> wholeNumber n
      | otherwise = Nothing
    unitFigure n = case break (== '-') n of
      (lo, hi) | Just u <- decimal lo, null hi || isJust (decimal (drop 1 hi)) -> Just u
      _ -> fromIntegral <$> wholeNumber n
    wholeNumber :: String -> Maybe Int
    wholeNumber n
      | all isDigit n && not (null n) = Just (read n)
      | otherwise = lookup n (zip ["one", "two", "three", "four", "five", "six", "seven", "eight", "nine", "ten", "eleven", "twelve"] [1 ..])

-- | "15" -> 15, "4.5" -> 9/2: a plain decimal, exactly.
decimal :: String -> Maybe Rational
decimal s = case break (== '.') s of
  (w@(_ : _), "") | all isDigit w -> Just (fromInteger (read w))
  (w@(_ : _), '.' : f@(_ : _)) | all isDigit w, all isDigit f -> Just (fromInteger (read (w ++ f)) / 10 ^ length f)
  _ -> Nothing

-- | An area heading inside a choice block, as its identifier: "Area 1: Audio" -> "1", "Area 2" -> "2".
areaLine :: String -> Maybe String
areaLine l = case words l of
  "Area" : w : _
    | let (i, rest) = span isAlphaNum w, not (null i), rest `elem` ["", ":"] -> Just (map toLower i)
  _ -> Nothing

-- | A Units-column entry standing on its own line: "5", "4.5", "1-3" (the lower bound, as the
-- schedule reads it). Nothing for anything that is not such a line.
unitsValue :: String -> Maybe Double
unitsValue l
  | not (isUnitsLine l) = Nothing
  | otherwise = case reads (takeWhile (/= '-') (unwords (words l))) of
      [(u, rest)] | all (`elem` (". " :: String)) rest -> Just u
      _ -> Nothing

-- | Units -> classes, at the 5-units-per-class the catalog's own blocks assume.
classesFor :: Double -> Int
classesFor u = max 1 (ceiling (u / 5))

isUpperLine :: String -> Bool
isUpperLine s = let cased = filter (\c -> isUpper c || isLower c) s in not (null cased) && all isUpper cased

-- | The page's course table: everything after the last "Course List" heading up to "Total Units".
courseBlock :: [Line] -> Either String [Line]
courseBlock ls =
  let upto = takeWhile ((/= "Total Units") . lnText) ls
      heads = [i | (i, l) <- zip [0 :: Int ..] upto, lnText l == "Course List"]
  in if null heads then Left "no 'Course List' table on the page" else Right (drop (last heads + 1) upto)

-- | A choice block still taking courses.
data Block = Block
  { bkSlot :: Slot                             -- the whole block as one slot
  , bkEach :: Maybe Int                        -- "N course(s) from each area": the count per area
  , bkAreas :: [(String, String, [String])]    -- (area id, area heading, codes), newest area first
  , bkLoose :: Bool                            -- a course came before any area heading
  }

data Acc = Acc
  { slots :: [Slot]     -- finished slots, newest first
  , block :: Maybe Block
  , nSelect :: Int
  , acUnits :: Double   -- Units-column figures, summed over the slots parsed so far
  , acBlank :: Int      -- slots the page printed no unit figure next to
  }

-- | Parse the page text into slots (group "major").
parseProgram :: [Line] -> Either String [Slot]
parseProgram ls = (\(s, _, _) -> s) <$> parseCatalog ls

-- | Slots, the units the page prints for them, and how many slots it prints no units for.
parseCatalog :: [Line] -> Either String ([Slot], Double, Int)
parseCatalog ls = do
  b <- courseBlock ls
  let a = walk (Acc [] Nothing 0 0 0) Nothing b
  pure (map normalize (reverse (slots a)), acUnits a, acBlank a)
  where
    normalize s = s { slCodes = sort (nub (slCodes s)) }

-- | State machine over the table lines; the previous line says whether a code is an "or" alternative, and
-- the indentation says whether a code belongs to the open choice block or is a required course again.
walk :: Acc -> Maybe String -> [Line] -> Acc
walk a _ [] = closeBlock a
walk a prev (r : rest)
  | Just ask <- selectLine l =
      let k = nSelect a + 1
          printed = case rest of
            nx : _ -> unitsValue (lnText nx)   -- the page's own Units column, when it fills it in
            [] -> Nothing
          count = case (printed, ask) of
            (Just u, _) -> classesFor u
            (Nothing, AskUnits u) -> classesFor (fromRational u)
            (Nothing, AskCourses n) -> n
          each = case ask of
            AskCourses n | "each area" `isInfixOf` map toLower l -> Just n
            _ -> Nothing
          minUnits = case ask of
            AskUnits u -> Just u
            AskCourses n | n > 1, isNothing each, "from list " `isInfixOf` map toLower l ->
              case rest of
                nx : _ | '-' `elem` lnText nx, isJust (unitsValue (lnText nx)) ->
                  decimal (takeWhile (/= '-') (lnText nx))
                _ -> Nothing
            _ -> Nothing
          minCourses = case (ask, minUnits) of
            (AskCourses n, Just _) -> Just n
            _ -> Nothing
          s = Slot ("select-" ++ show k) l "major" count False [] Nothing minUnits minCourses
          a' = charge printed (closeBlock a) { block = Just (Block s each [] False), nSelect = k }
      in walk a' (Just l) rest
  | Just b <- block a, isJust (bkEach b), not (lnIndented r), Just i <- areaLine l =
      walk a { block = Just b { bkAreas = (i, l, []) : bkAreas b } } (Just l) rest
  | isCode l =
      let own = listToMaybe (mapMaybe (unitsValue . lnText) (takeWhile skippable rest))
          a' = case block a of
            Just b | lnIndented r -> a { block = Just (inBlock b) }
            _ -> standalone own (closeBlock a)
      in walk a' (Just l) (dropWhile skippable rest)
  | otherwise = walk a (Just l) rest
  where
    l = lnText r
    skippable x = not (isCode (lnText x)) && lnText x /= "or" && isNothing (selectLine (lnText x))
      && (isUpperLine (lnText x) || isUnitsLine (lnText x) || "(" `isPrefixOf` lnText x)
    charge (Just u) acc = acc { acUnits = acUnits acc + u }
    charge Nothing acc = acc { acBlank = acBlank acc + 1 }
    addCode s = s { slCodes = slCodes s ++ [l] }
    inBlock b = case bkAreas b of
      (i, t, cs) : older -> b { bkSlot = addCode (bkSlot b), bkAreas = (i, t, cs ++ [l]) : older }
      [] -> b { bkSlot = addCode (bkSlot b), bkLoose = True }
    standalone own acc
      | prev == Just "or", s : ss <- slots acc = acc { slots = addCode s : ss }
      | otherwise = charge own acc { slots = Slot (filter (/= ' ') (map toLower l)) ("Required: " ++ l) "major" 1 False [l] Nothing Nothing Nothing : slots acc }

-- | Finish the open choice block, if any: one slot, or one per area when the areas are unambiguous.
closeBlock :: Acc -> Acc
closeBlock a = case block a of
  Nothing -> a
  Just b -> a { slots = reverse (blockSlots b) ++ slots a, block = Nothing }
  where
    blockSlots b = case (bkEach b, reverse (bkAreas b)) of
      (Just n, areas@(_ : _ : _))
        | not (bkLoose b), all (\(_, _, cs) -> not (null cs)) areas
        , let ids = [i | (i, _, _) <- areas], length (nub ids) == length ids ->
            [ (bkSlot b) { slId = slId (bkSlot b) ++ "-area-" ++ i, slLabel = slLabel (bkSlot b) ++ " " ++ t
                         , slCount = n, slCodes = cs }
            | (i, t, cs) <- areas ]
      _ -> [bkSlot b]

-- | The unit total the page declares ("Major 73"), or "?".
declaredUnits :: [String] -> String
declaredUnits ls = case mapMaybe match ls of
  m : _ -> m
  [] -> "?"
  where
    match l = case [(k, r) | k <- ["Major", "Certificate", "Total", "Units"], Just r <- [stripPrefix (k ++ ":") l]] of
      (k, r) : _ -> let ds = takeWhile (\c -> isDigit c || c == '-') (dropWhile (== ' ') r) in if null ds then Nothing else Just (k ++ " " ++ ds)
      [] -> Nothing

-- | The numeric part of 'declaredUnits', when the page states one.
declaredTotal :: [String] -> Maybe Double
declaredTotal ls = case words (declaredUnits ls) of
  [_, n] | let lo = takeWhile (/= '-') n, not (null lo), all isDigit lo -> Just (fromInteger (read lo))
  _ -> Nothing

-- | "29" rather than "29.0"; halves are kept.
showUnits :: Double -> String
showUnits u = if u == fromInteger (round u) then show (round u :: Integer) else show u

-- | What the page's own Units column says about the parse: the figures the parse summed, and the
-- total the page declares for them when it declares one.
data UnitCheck
  = Accounted Double           -- ^ the parse comes to exactly the units the page declares
  | Short Double Double        -- ^ parsed, declared: the parse misses part of what the page declares
  | Unstated Double            -- ^ parsed, with no declared total to check it against
  deriving (Eq, Show)

checkUnits :: Maybe Double -> Double -> UnitCheck
checkUnits Nothing parsed = Unstated parsed
checkUnits (Just d) parsed
  | d == parsed = Accounted parsed
  | otherwise = Short parsed d

-- | Why a parse must not be planned from, when it must not. The page's own unit total is the only
-- check there is on a parse, so a parse it does not vouch for is recorded and flagged rather than
-- served: a programme whose figures do not add up is listed unreadable, never quietly half-read.
unreadableReason :: UnitCheck -> Maybe String
unreadableReason (Accounted _) = Nothing
unreadableReason (Short parsed d) =
  Just ("the parse accounts for " ++ showUnits parsed ++ " of the " ++ showUnits d ++ " units the page declares")
unreadableReason (Unstated _) = Just "the page declares no unit total, so the parse cannot be checked"

-- | Does the parse account for the units the page declares? Recorded in the JSON and printed.
unitCheck :: Maybe Double -> Double -> Int -> String
unitCheck declared parsed blank = case checkUnits declared parsed of
  Unstated p -> "parsed units " ++ showUnits p ++ "; page declares no total" ++ blankNote
  Accounted p -> "parsed units " ++ showUnits p ++ " = declared " ++ showUnits p ++ blankNote
  Short p d -> "MISMATCH: parsed units " ++ showUnits p ++ " /= declared " ++ showUnits d ++ blankNote
  where
    blankNote = if blank == 0 then "" else " (" ++ show blank ++ " slot(s) with no printed unit figure)"

-- | The page's own name for the programme: @\<title\>NAME &lt; Foothill College\</title\>@ -> @\"NAME\"@.
-- The display name of a programme is the page's business, not this module's, so no major is named here.
pageTitle :: String -> Maybe String
pageTitle page = case [t | TagOpen "title" _ : TagText t : _ <- tailsOf (parsePage page)] of
  t : _ -> let name = trimTail (takeWhile (/= '<') (clean t)) in if null name then Nothing else Just name
  [] -> Nothing
  where
    trimTail = reverse . dropWhile (== ' ') . reverse

-- | The award codes a program page declares, as ("AA", "Associate in Arts Degree") pairs, from the
-- "Award Type(s)" list it prints. A page states the block twice (navigation, then body); the first
-- run of @CODE = NAME@ lines after any occurrence is the block. A transfer-degree page prints no
-- such block at all, and yields none.
awardTypes :: [String] -> [(String, String)]
awardTypes ls = case [run | (l, rest) <- zip ls (drop 1 (iterate (drop 1) ls)), l == "Award Type(s)"
                          , let run = takeWhile (/= Nothing) (map pair rest), not (null run) ] of
  r : _ -> [p | Just p <- r]
  [] -> []
  where
    pair l = case break (== '=') l of
      (code, '=' : name)
        | let c = trim code, not (null c), length c <= 4, all (\ch -> isUpper ch || ch == '-') c
        , let n = trim name, not (null n) -> Just (c, n)
      _ -> Nothing
    trim = dropWhile isSpace . reverse . dropWhile isSpace . reverse

-- | The kind of award a program is, as the catalog says it: the suffix its title carries
-- (@", AA-T"@, @", AS-T"@) when it has one, else the first code of its "Award Type(s)" block, else
-- @"?"@. A code, not a major: this is the word a client filters the list by.
awardKind :: String -> [String] -> String
awardKind title ls = case suffix of
  Just s -> s
  Nothing -> case awardTypes ls of
    (c, _) : _ -> c
    [] -> "?"
  where
    suffix = case reverse (splitOn ", " title) of
      last' : _ : _ | isAward last' -> Just last'
      _ -> Nothing
    isAward w = not (null w) && length w <= 5 && all (\c -> isUpper c || c == '-') w
    splitOn sep s = case breakOn sep s of
      (a, Nothing) -> [a]
      (a, Just r) -> a : splitOn sep r
    breakOn sep s
      | sep `isPrefixOf` s = ("", Just (drop (length sep) s))
      | otherwise = case s of
          [] -> ("", Nothing)
          c : rest -> let (a, r) = breakOn sep rest in (c : a, r)

-- | What a program page comes to, with nothing fetched and nothing written: the JSON
-- data/programs/<slug>.json holds, the slots in it, and whether the parse accounts for the units
-- the page declares.
data Program = Program
  { pgDocument :: Value
  , pgSlots :: [Slot]
  , pgCheck :: String
  , pgUnits :: UnitCheck
  }

-- | A program page as the file that records it. Pure: 'ingestCatalog' fetches the page and writes
-- the file around this. @source@ and @fetched@ are provenance the page itself cannot say. @title@
-- is read off the page, so no module has to know the programme's display name.
programDocument :: String -> String -> UTCTime -> [Line] -> Either String Program
programDocument slug source fetched ls = programDocumentNamed slug Nothing source fetched ls

-- | 'programDocument' with the page title, when the caller has the raw page to read it from.
programDocumentNamed :: String -> Maybe String -> String -> UTCTime -> [Line] -> Either String Program
programDocumentNamed slug title source fetched ls = do
  (sl, parsed, blank) <- parseCatalog ls
  if null sl then Left "no course list found" else Right ()
  let texts = map lnText ls
      check = unitCheck (declaredTotal texts) parsed blank
      name = titleOr slug title
  pure Program
    { pgDocument = object
        (identity slug name texts source fetched ++
          [ "readable" .= True
          , "declared_units" .= declaredUnits texts, "parsed_units" .= parsed, "unit_check" .= check
          , "slots" .= sl ])
    , pgSlots = sl
    , pgCheck = check
    , pgUnits = checkUnits (declaredTotal texts) parsed
    }

-- | The file for a program the parser cannot read yet: the same identity the readable ones carry,
-- whatever slots the parse did yield, and the reason it is not to be planned from. Listed, never
-- silently dropped.
unreadableDocument :: String -> Maybe String -> String -> UTCTime -> [String] -> [Slot] -> String -> Value
unreadableDocument slug title source fetched ls sl reason = object
  (identity slug (titleOr slug title) ls source fetched ++
    [ "readable" .= False, "reason" .= reason
    , "declared_units" .= declaredUnits ls, "slots" .= sl ])

-- | The fields every program file carries, readable or not.
identity :: String -> String -> [String] -> String -> UTCTime -> [Pair]
identity slug name ls source fetched =
  [ "program" .= slug, "title" .= name
  , "award" .= awardKind name ls, "awards" .= map fst (awardTypes ls)
  , "source" .= source, "fetched" .= stamp fetched ]
  ++ ["catalog_year" .= year | Just year <- [catalogYear ls]]

stamp :: UTCTime -> String
stamp = formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S+00:00"

titleOr :: String -> Maybe String -> String
titleOr slug = fromMaybe (defaultTitle slug)
  where
    defaultTitle = unwords . words . map (\c -> if c == '-' then ' ' else c)

-- | Edition printed by the catalog sidebar, not a student's catalog rights.
catalogYear :: [String] -> Maybe String
catalogYear = listToMaybe . mapMaybe edition
  where
    edition s = case words s of
      [year, "Edition"]
        | let (a, suffix) = break (== '-') year
        , '-' : b <- suffix
        , length a == 4, length b == 4, all isDigit (a ++ b) -> Just year
      _ -> Nothing

-- | Fetch (or read) a program page and write data/programs/<slug>.json.
ingestCatalog :: String -> FilePath -> Maybe String -> IO ()
ingestCatalog slug out override = do
  let url = fromMaybe (pageUrl slug) override
  page <- fetchText url
  now <- getCurrentTime
  let ls = pageRows page
  pg <- either (\e -> fail (url ++ ": " ++ e)) pure (programDocumentNamed slug (pageTitle page) url now ls)
  createDirectoryIfMissing True (takeDirectory out)
  BL.writeFile out (encode (pgDocument pg))
  let sl = pgSlots pg
  putStrLn (slug ++ ": declared units: " ++ declaredUnits (map lnText ls) ++ "; " ++ pgCheck pg ++ "; " ++ show (length sl) ++ " slots; "
            ++ concatMap (\s -> slId s ++ "x" ++ show (slCount s) ++ "(" ++ show (length (slCodes s)) ++ ") ") sl)
  putStrLn ("wrote " ++ out)

-- | (slug, title) for every program linked anywhere on a page, by slug. Pure: give it the page's
-- HTML. The first anchor for a slug wins; anchors with no text are dropped.
programAnchors :: String -> [(String, String)]
programAnchors page = anchorsIn (parsePage page)

anchorsIn :: [Tag String] -> [(String, String)]
anchorsIn tags = sort (reverse uniq)
  where
    anchors = [ (slug, textOf (elementTags "a" ts))
              | ts@(TagOpen "a" attrs : _) <- tailsOf tags, Just href <- [lookup "href" attrs], Just slug <- [slugOf href] ]
    uniq = foldr (\(s, t) acc -> if null t || any ((== s) . fst) acc then acc else (s, t) : acc) [] (reverse anchors)
    slugOf href =
      let path = fromMaybe href (stripPrefix "https://catalog.foothill.edu" href)
      in case stripPrefix "/degrees-certificates/" path of
           Just r -> case break (== '/') r of
             (s, "/") | not (null s), all (\c -> isAlpha c && isLower c || isDigit c || c == '-') s -> Just s
             _ -> Nothing
           Nothing -> Nothing

tailsOf :: [a] -> [[a]]
tailsOf [] = []
tailsOf xs@(_ : rest) = xs : tailsOf rest

-- | The programs the catalog index lists: the links inside its A-Z sitemap, which is the part of
-- the page that enumerates programs. The same page also links the by-type landing pages (one per
-- award kind) from its prose, and those are not programs; scoping to the sitemap leaves them out
-- without naming any of them. A page with no sitemap block -- a hand-built fragment, a saved
-- excerpt -- is read whole, as 'programAnchors' reads it.
catalogIndex :: String -> [(String, String)]
catalogIndex page = case [elementTags "div" ts | ts@(t : _) <- tailsOf tags, isTagOpenName "div" t, hasClass "az_sitemap" t] of
  sitemap : _ -> anchorsIn sitemap
  [] -> anchorsIn tags
  where
    tags = parsePage page

-- | How the index is printed: slug<TAB>title, one line per program.
programLines :: [(String, String)] -> [String]
programLines = map (\(s, t) -> s ++ "\t" ++ t)

-- | slug<TAB>title for every program linked from the catalog index.
listPrograms :: Maybe String -> IO ()
listPrograms override = do
  page <- fetchText (fromMaybe indexUrl override)
  mapM_ putStrLn (programLines (catalogIndex page))

-- | Where a refresh reads from. @--from DIR@ replays a refresh from saved pages: the index is
-- @DIR\/index.html@ and each program is @DIR\/\<slug\>.html@, so the whole ingest can be re-run with
-- no network. Any other @--from@ is the index page alone, with the program pages still fetched
-- live; no @--from@ at all is the live catalog throughout.
data Source = Saved FilePath | Live (Maybe String)

sourceOf :: Maybe String -> IO Source
sourceOf Nothing = pure (Live Nothing)
sourceOf (Just src) = do
  dir <- doesDirectoryExist src
  pure (if dir then Saved src else Live (Just src))

indexSource :: Source -> String
indexSource (Saved dir) = dir ++ "/index.html"
indexSource (Live override) = fromMaybe indexUrl override

programSource :: Source -> String -> String
programSource (Saved dir) slug = dir ++ "/" ++ slug ++ ".html"
programSource (Live _) slug = pageUrl slug

-- | Refresh every program the catalog index lists. Each one gets a file under
-- @DATA_DIR\/programs\/@ whether or not the parser can read its page: a page that will not parse is
-- recorded with @readable: false@ and the reason, so a program can go missing from the catalog but
-- never from this directory. @DATA_DIR\/catalog-index.json@ records the index itself -- its source,
-- when it was read, how many programs it listed, and the list -- so a later run can be checked
-- against it.
ingestIndex :: FilePath -> Maybe String -> IO ()
ingestIndex dataDir from = do
  src <- sourceOf from
  page <- fetchText (indexSource src)
  now <- getCurrentTime
  let entries = catalogIndex page
  putStrLn (indexSource src ++ ": " ++ show (length entries) ++ " programs listed")
  rows <- mapM (refreshOne src dataDir now) entries
  let readable = length [() | (_, True, _) <- rows]
      out = dataDir ++ "/catalog-index.json"
  createDirectoryIfMissing True (takeDirectory out)
  BL.writeFile out (encode (object
    [ "source" .= indexSource src, "fetched" .= stamp now
    , "programs_listed" .= length entries
    , "readable" .= readable, "unreadable" .= (length entries - readable)
    , "programs" .= [ object [ "program" .= slug, "title" .= title
                             , "readable" .= ok, "reason" .= reason ]
                    | (slug, ok, reason) <- rows
                    , title <- [fromMaybe slug (lookup slug entries)] ] ]))
  putStrLn ("wrote " ++ out ++ ": " ++ show readable ++ " readable, "
            ++ show (length entries - readable) ++ " flagged unreadable")

-- | One program of a refresh: fetch its page, write its file either way, and say which it was.
refreshOne :: Source -> FilePath -> UTCTime -> (String, String) -> IO (String, Bool, String)
refreshOne src dataDir now (slug, title) = do
  let from = programSource src slug
      out = dataDir ++ "/programs/" ++ slug ++ ".json"
  got <- try (fetchText from)
  case got of
    Left e -> write out (unreadableDocument slug (Just title) from now [] [] (fetchReason e)) >> bad (fetchReason e)
    Right page -> do
      let ls = pageRows page
          texts = map lnText ls
          name = Just (fromMaybe title (pageTitle page))
      case programDocumentNamed slug name from now ls of
        Left reason -> write out (unreadableDocument slug name from now texts [] reason) >> bad reason
        Right pg -> case unreadableReason (pgUnits pg) of
          Just reason -> write out (unreadableDocument slug name from now texts (pgSlots pg) reason) >> bad reason
          Nothing -> do
            write out (pgDocument pg)
            putStrLn (slug ++ ": " ++ show (length (pgSlots pg)) ++ " slots; " ++ pgCheck pg)
            pure (slug, True, "")
  where
    bad reason = putStrLn (slug ++ ": UNREADABLE: " ++ reason) >> pure (slug, False, reason)
    write path v = do
      createDirectoryIfMissing True (takeDirectory path)
      BL.writeFile path (encode v)
      pause
    pause = case src of
      Saved _ -> pure ()
      Live _ -> threadDelay 250000   -- a quarter second between fetches: this is someone's web site
    fetchReason e = "page could not be fetched: " ++ unwords (words (take 160 (show (e :: SomeException))))
