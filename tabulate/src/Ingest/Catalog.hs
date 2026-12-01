{-# LANGUAGE OverloadedStrings #-}
-- | Turn a Foothill catalog degree page into requirement slots.
--
-- Source: https://catalog.foothill.edu/degrees-certificates/<slug>/
-- One slot per required course (an "or" line adds an alternative to the slot above); a
-- "Select N units|courses from the following" block becomes one slot holding every listed code, with
-- count = N courses (units are converted at 5 units per class, rounded up). Best effort: the page's
-- declared unit total is recorded so the parse can be eyeballed against it.
module Ingest.Catalog
  ( parseProgram
  , programDocument
  , declaredUnits
  , isCode
  , pageLines
  , catalogIndex
  , programLines
  , ingestCatalog
  , listPrograms
  ) where

import Data.Aeson (Value, object, (.=), encode)
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAlpha, isDigit, isLower, isUpper, toLower)
import Data.List (isPrefixOf, nub, sort, stripPrefix)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Time (UTCTime, defaultTimeLocale, formatTime, getCurrentTime)
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory)
import Text.HTML.TagSoup

import Ingest.Html
import Ingest.Http
import Requirements (Slot (..))

pageUrl :: String -> String
pageUrl slug = "https://catalog.foothill.edu/degrees-certificates/" ++ slug ++ "/"

-- | Lines of text, one per text node line, with scripts removed and non-breaking spaces normalised:
-- what `parseProgram` and `declaredUnits` read a program page as.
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

-- | "Select 15 units from the following:" -> (15, True); "Select two courses ..." -> (2, False).
selectLine :: String -> Maybe (Int, Bool)
selectLine l = case words (map toLower l) of
  ("select" : "at" : "least" : n : u : _) -> build n u
  ("select" : n : u : _) -> build n u
  _ -> Nothing
  where
    build n u = do
      k <- number n
      let perUnit = "unit" `isPrefixOf` u
      if perUnit || "course" `isPrefixOf` u || "class" `isPrefixOf` u then Just (k, perUnit) else Nothing
    number n | all isDigit n && not (null n) = Just (read n)
             | otherwise = lookup n [("one", 1), ("two", 2), ("three", 3), ("four", 4)]

isUpperLine :: String -> Bool
isUpperLine s = let cased = filter (\c -> isUpper c || isLower c) s in not (null cased) && all isUpper cased

-- | The page's course table: everything after the last "Course List" heading up to "Total Units".
courseBlock :: [String] -> Either String [String]
courseBlock ls =
  let upto = takeWhile (/= "Total Units") ls
      heads = [i | (i, l) <- zip [0 :: Int ..] upto, l == "Course List"]
  in if null heads then Left "no 'Course List' table on the page" else Right (drop (last heads + 1) upto)

data Acc = Acc { slots :: [Slot], choice :: Bool, nSelect :: Int }

-- | Parse the page text into slots (group "major").
parseProgram :: [String] -> Either String [Slot]
parseProgram ls = do
  block <- courseBlock ls
  pure (map normalize (reverse (slots (walk (Acc [] False 0) Nothing block))))
  where
    normalize s = s { slCodes = sort (nub (slCodes s)) }

-- | State machine over the table lines; the previous line says whether a code is an "or" alternative.
walk :: Acc -> Maybe String -> [String] -> Acc
walk a _ [] = a
walk a prev (l : rest)
  | Just (n, perUnit) <- selectLine l =
      let k = nSelect a + 1
          s = Slot ("select-" ++ show k) l "major" (if perUnit then (n + 4) `div` 5 else n) False [] Nothing
      in walk a { slots = s : slots a, choice = True, nSelect = k } (Just l) rest
  | isCode l =
      let a' | choice a, (s : ss) <- slots a = a { slots = s { slCodes = slCodes s ++ [l] } : ss }
             | prev == Just "or", (s : ss) <- slots a = a { slots = s { slCodes = slCodes s ++ [l] } : ss }
             | otherwise = a { slots = Slot (filter (/= ' ') (map toLower l)) ("Required: " ++ l) "major" 1 False [l] Nothing : slots a }
      in walk a' (Just l) (dropWhile skippable rest)
  | otherwise = walk a (Just l) rest
  where
    skippable x = not (isCode x) && x /= "or" && selectLine x == Nothing && (isUpperLine x || isUnitsLine x || "(" `isPrefixOf` x)

-- | The unit total the page declares ("Major 73"), or "?".
declaredUnits :: [String] -> String
declaredUnits ls = case mapMaybe match ls of
  m : _ -> m
  [] -> "?"
  where
    match l = case [(k, r) | k <- ["Major", "Certificate", "Total", "Units"], Just r <- [stripPrefix (k ++ ":") l]] of
      (k, r) : _ -> let ds = takeWhile isDigit (dropWhile (== ' ') r) in if null ds then Nothing else Just (k ++ " " ++ ds)
      [] -> Nothing

-- | The JSON a data/programs/<slug>.json file holds, and the slots that went into it (the caller
-- reports on them). Pure: `ingestCatalog` fetches the page and writes the file around this.
-- @source@ and @fetched@ are provenance the page itself cannot say.
programDocument :: String -> String -> UTCTime -> [String] -> Either String (Value, [Slot])
programDocument slug source fetched ls = do
  sl <- parseProgram ls
  if null sl then Left "no course list found" else Right ()
  pure (object
    [ "program" .= slug, "source" .= source
    , "fetched" .= formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S+00:00" fetched
    , "declared_units" .= declaredUnits ls, "slots" .= sl ], sl)

-- | Fetch (or read) a program page and write data/programs/<slug>.json.
ingestCatalog :: String -> FilePath -> Maybe String -> IO ()
ingestCatalog slug out override = do
  let url = fromMaybe (pageUrl slug) override
  page <- fetchText url
  now <- getCurrentTime
  let ls = pageLines page
  (doc, sl) <- either (\e -> fail (url ++ ": " ++ e)) pure (programDocument slug url now ls)
  createDirectoryIfMissing True (takeDirectory out)
  BL.writeFile out (encode doc)
  putStrLn (slug ++ ": declared units: " ++ declaredUnits ls ++ "; " ++ show (length sl) ++ " slots; "
            ++ concatMap (\s -> slId s ++ "x" ++ show (slCount s) ++ "(" ++ show (length (slCodes s)) ++ ") ") sl)
  putStrLn ("wrote " ++ out)

-- | (slug, title) for every program linked from the catalog index page, by slug. Pure: give it the
-- page's HTML. The first anchor for a slug wins; anchors with no text are dropped.
catalogIndex :: String -> [(String, String)]
catalogIndex page = sort (reverse uniq)
  where
    tags = parsePage page
    anchors = [ (slug, textOf (elementTags "a" ts))
              | ts@(TagOpen "a" attrs : _) <- tailsOf tags, Just href <- [lookup "href" attrs], Just slug <- [slugOf href] ]
    uniq = foldr (\(s, t) acc -> if null t || any ((== s) . fst) acc then acc else (s, t) : acc) [] (reverse anchors)
    tailsOf [] = []
    tailsOf xs@(_ : rest) = xs : tailsOf rest
    slugOf href =
      let path = fromMaybe href (stripPrefix "https://catalog.foothill.edu" href)
      in case stripPrefix "/degrees-certificates/" path of
           Just r -> case break (== '/') r of
             (s, "/") | not (null s), all (\c -> isAlpha c && isLower c || isDigit c || c == '-') s -> Just s
             _ -> Nothing
           Nothing -> Nothing

-- | How the index is printed: slug<TAB>title, one line per program.
programLines :: [(String, String)] -> [String]
programLines = map (\(s, t) -> s ++ "\t" ++ t)

-- | slug<TAB>title for every program linked from the catalog index.
listPrograms :: Maybe String -> IO ()
listPrograms override = do
  page <- fetchText (fromMaybe "https://catalog.foothill.edu/degrees-certificates/" override)
  mapM_ putStrLn (programLines (catalogIndex page))
