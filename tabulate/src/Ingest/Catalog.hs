{-# LANGUAGE OverloadedStrings #-}
-- | Turn a Foothill catalog degree page into requirement slots.
--
-- Source: https://catalog.foothill.edu/degrees-certificates/<slug>/
-- One slot per required course (an "or" line adds an alternative to the slot above); a choice block
-- ("Select N units from the following:", "And complete one course from List B:") becomes one slot
-- holding every listed code. The block's class count comes from the units the page prints in its own
-- Units column, converted at 5 units per class rounded up, and falls back to the figure in the prose
-- when the column is blank.
--
-- Those same Units-column figures are summed per slot into 'parseCatalog'\'s second result, so the
-- parse can be checked against the unit total the page declares ('declaredUnits', 'declaredTotal')
-- instead of only eyeballed against it.
module Ingest.Catalog
  ( parseProgram
  , parseCatalog
  , pageLines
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
import Data.Char (isAlpha, isDigit, isLower, isSpace, isUpper, toLower)
import Data.List (isPrefixOf, nub, sort, stripPrefix)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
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

-- | Lines of text, one per text node line, with scripts removed and non-breaking spaces normalised.
pageLines :: String -> [String]
pageLines page =
  [ l | t <- pageTexts (parsePage page), raw <- lines t, let l = clean raw, not (null l) ]

-- | "CHEM 1A", "C S 2A", "MATH 1AH": upper-case subject (optionally "C S"), then a number with optional letters.
isCode :: String -> Bool
isCode s = case words s of
  [subj, num] -> subject subj && number num
  [a, [b], num] -> subject a && isUpper b && number num
  _ -> False
  where
    subject w = not (null w) && all isUpper w
    number w = case span isDigit w of
      (ds@(_ : _), rest) -> all isUpper rest && not (null ds)
      _ -> False

isUnitsLine :: String -> Bool
isUnitsLine s = case words (map (\c -> if c == '-' then ' ' else c) s) of
  ws@(_ : _) -> length ws <= 2 && all (\w -> not (null w) && all (\c -> isDigit c || c == '.') w && any isDigit w) ws
  [] -> False

-- | "Select 15 units from the following:" -> (15, True); "Select two courses ..." -> (2, False);
-- "And complete one course from List B:" -> (1, False).
selectLine :: String -> Maybe (Int, Bool)
selectLine l = case dropWhile conjunction (words (map toLower l)) of
  (v : "at" : "least" : n : u : _) | verb v -> build n u
  (v : n : u : _) | verb v -> build n u
  _ -> Nothing
  where
    conjunction w = w `elem` ["and", "also", "then"]
    verb w = w `elem` ["select", "complete", "choose", "take"]
    build n u = do
      k <- number n
      let perUnit = "unit" `isPrefixOf` u
      if perUnit || "course" `isPrefixOf` u || "class" `isPrefixOf` u then Just (k, perUnit) else Nothing
    number n | all isDigit n && not (null n) = Just (read n)
             | otherwise = lookup n (zip ["one", "two", "three", "four", "five", "six", "seven", "eight", "nine", "ten", "eleven", "twelve"] [1 ..])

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
courseBlock :: [String] -> Either String [String]
courseBlock ls =
  let upto = takeWhile (/= "Total Units") ls
      heads = [i | (i, l) <- zip [0 :: Int ..] upto, l == "Course List"]
  in if null heads then Left "no 'Course List' table on the page" else Right (drop (last heads + 1) upto)

data Acc = Acc
  { slots :: [Slot]
  , choice :: Bool
  , nSelect :: Int
  , acUnits :: Double   -- Units-column figures, summed over the slots parsed so far
  , acBlank :: Int      -- slots the page printed no unit figure next to
  }

-- | Parse the page text into slots (group "major").
parseProgram :: [String] -> Either String [Slot]
parseProgram ls = (\(s, _, _) -> s) <$> parseCatalog ls

-- | Slots, the units the page prints for them, and how many slots it prints no units for.
parseCatalog :: [String] -> Either String ([Slot], Double, Int)
parseCatalog ls = do
  block <- courseBlock ls
  let a = walk (Acc [] False 0 0 0) Nothing block
  pure (map normalize (reverse (slots a)), acUnits a, acBlank a)
  where
    normalize s = s { slCodes = sort (nub (slCodes s)) }

-- | State machine over the table lines; the previous line says whether a code is an "or" alternative.
walk :: Acc -> Maybe String -> [String] -> Acc
walk a _ [] = a
walk a prev (l : rest)
  | Just (n, perUnit) <- selectLine l =
      let k = nSelect a + 1
          printed = case rest of
            nx : _ -> unitsValue nx          -- the page's own Units column, when it fills it in
            [] -> Nothing
          count = case printed of
            Just u -> classesFor u
            Nothing -> if perUnit then classesFor (fromIntegral n) else n
          s = Slot ("select-" ++ show k) l "major" count False [] Nothing
          a' = charge printed a { slots = s : slots a, choice = True, nSelect = k }
      in walk a' (Just l) rest
  | isCode l =
      let a' | choice a, (s : ss) <- slots a = a { slots = s { slCodes = slCodes s ++ [l] } : ss }
             | prev == Just "or", (s : ss) <- slots a = a { slots = s { slCodes = slCodes s ++ [l] } : ss }
             | otherwise = charge (listToMaybe (mapMaybe unitsValue (takeWhile skippable rest)))
                             a { slots = Slot (filter (/= ' ') (map toLower l)) ("Required: " ++ l) "major" 1 False [l] Nothing : slots a }
      in walk a' (Just l) (dropWhile skippable rest)
  | otherwise = walk a (Just l) rest
  where
    skippable x = not (isCode x) && x /= "or" && selectLine x == Nothing && (isUpperLine x || isUnitsLine x || "(" `isPrefixOf` x)
    charge (Just u) acc = acc { acUnits = acUnits acc + u }
    charge Nothing acc = acc { acBlank = acBlank acc + 1 }

-- | The unit total the page declares ("Major 73"), or "?".
declaredUnits :: [String] -> String
declaredUnits ls = case mapMaybe match ls of
  m : _ -> m
  [] -> "?"
  where
    match l = case [(k, r) | k <- ["Major", "Certificate", "Total", "Units"], Just r <- [stripPrefix (k ++ ":") l]] of
      (k, r) : _ -> let ds = takeWhile isDigit (dropWhile (== ' ') r) in if null ds then Nothing else Just (k ++ " " ++ ds)
      [] -> Nothing

-- | The numeric part of 'declaredUnits', when the page states one.
declaredTotal :: [String] -> Maybe Double
declaredTotal ls = case words (declaredUnits ls) of
  [_, n] | all isDigit n, not (null n) -> Just (fromInteger (read n))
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
programDocument :: String -> String -> UTCTime -> [String] -> Either String Program
programDocument slug source fetched ls = programDocumentNamed slug Nothing source fetched ls

-- | 'programDocument' with the page title, when the caller has the raw page to read it from.
programDocumentNamed :: String -> Maybe String -> String -> UTCTime -> [String] -> Either String Program
programDocumentNamed slug title source fetched ls = do
  (sl, parsed, blank) <- parseCatalog ls
  if null sl then Left "no course list found" else Right ()
  let check = unitCheck (declaredTotal ls) parsed blank
      name = titleOr slug title
  pure Program
    { pgDocument = object
        (identity slug name ls source fetched ++
          [ "readable" .= True
          , "declared_units" .= declaredUnits ls, "parsed_units" .= parsed, "unit_check" .= check
          , "slots" .= sl ])
    , pgSlots = sl
    , pgCheck = check
    , pgUnits = checkUnits (declaredTotal ls) parsed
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

stamp :: UTCTime -> String
stamp = formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S+00:00"

titleOr :: String -> Maybe String -> String
titleOr slug = fromMaybe (defaultTitle slug)
  where
    defaultTitle = unwords . words . map (\c -> if c == '-' then ' ' else c)

-- | Fetch (or read) a program page and write data/programs/<slug>.json.
ingestCatalog :: String -> FilePath -> Maybe String -> IO ()
ingestCatalog slug out override = do
  let url = fromMaybe (pageUrl slug) override
  page <- fetchText url
  now <- getCurrentTime
  let ls = pageLines page
  pg <- either (\e -> fail (url ++ ": " ++ e)) pure (programDocumentNamed slug (pageTitle page) url now ls)
  createDirectoryIfMissing True (takeDirectory out)
  BL.writeFile out (encode (pgDocument pg))
  let sl = pgSlots pg
  putStrLn (slug ++ ": declared units: " ++ declaredUnits ls ++ "; " ++ pgCheck pg ++ "; " ++ show (length sl) ++ " slots; "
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
  block : _ -> anchorsIn block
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
      let ls = pageLines page
          name = Just (fromMaybe title (pageTitle page))
      case programDocumentNamed slug name from now ls of
        Left reason -> write out (unreadableDocument slug name from now ls [] reason) >> bad reason
        Right pg -> case unreadableReason (pgUnits pg) of
          Just reason -> write out (unreadableDocument slug name from now ls (pgSlots pg) reason) >> bad reason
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
