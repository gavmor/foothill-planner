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
  , declaredUnits
  , isCode
  , ingestCatalog
  , listPrograms
  ) where

import Data.Aeson (object, (.=), encode)
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAlpha, isDigit, isLower, isUpper, toLower)
import Data.List (isPrefixOf, nub, sort, stripPrefix)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Time (defaultTimeLocale, formatTime, getCurrentTime)
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory)
import Text.HTML.TagSoup

import Ingest.Html
import Ingest.Http
import Requirements (Slot (..))

pageUrl :: String -> String
pageUrl slug = "https://catalog.foothill.edu/degrees-certificates/" ++ slug ++ "/"

-- | Lines of text, one per text node line, with scripts removed and non-breaking spaces normalised.
pageLines :: String -> [String]
pageLines page =
  [ l | t <- pageTexts (parsePage page), raw <- lines t, let l = clean raw, not (null l) ]

-- | "CHEM 1A", "C S 2A", "MATH 1AH": upper-case subject (optionally "C S"), then a number with optional letters.
isCode :: String -> Bool
isCode s = case words s of
  [subj, num] -> subject subj && number num
  [a, b, num] -> subject a && length b == 1 && isUpper (head b) && number num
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

-- | Fetch (or read) a program page and write data/programs/<slug>.json.
ingestCatalog :: String -> FilePath -> Maybe String -> IO ()
ingestCatalog slug out override = do
  let url = fromMaybe (pageUrl slug) override
  page <- fetchText url
  let ls = pageLines page
  sl <- either (\e -> fail (url ++ ": " ++ e)) pure (parseProgram ls)
  if null sl then fail (url ++ ": no course list found") else pure ()
  now <- getCurrentTime
  createDirectoryIfMissing True (takeDirectory out)
  BL.writeFile out (encode (object
    [ "program" .= slug, "source" .= url
    , "fetched" .= formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S+00:00" now
    , "declared_units" .= declaredUnits ls, "slots" .= sl ]))
  putStrLn (slug ++ ": declared units: " ++ declaredUnits ls ++ "; " ++ show (length sl) ++ " slots; "
            ++ concatMap (\s -> slId s ++ "x" ++ show (slCount s) ++ "(" ++ show (length (slCodes s)) ++ ") ") sl)
  putStrLn ("wrote " ++ out)

-- | slug<TAB>title for every program linked from the catalog index.
listPrograms :: Maybe String -> IO ()
listPrograms override = do
  page <- fetchText (fromMaybe "https://catalog.foothill.edu/degrees-certificates/" override)
  let tags = parsePage page
      anchors = [ (slug, textOf (elementTags "a" ts))
                | ts@(TagOpen "a" attrs : _) <- tailsOf tags, Just href <- [lookup "href" attrs], Just slug <- [slugOf href] ]
      uniq = foldr (\(s, t) acc -> if null t || any ((== s) . fst) acc then acc else (s, t) : acc) [] (reverse anchors)
  mapM_ (\(s, t) -> putStrLn (s ++ "\t" ++ t)) (sort (reverse uniq))
  where
    tailsOf [] = []
    tailsOf xs@(_ : rest) = xs : tailsOf rest
    slugOf href =
      let path = fromMaybe href (stripPrefix "https://catalog.foothill.edu" href)
      in case stripPrefix "/degrees-certificates/" path of
           Just r -> case break (== '/') r of
             (s, "/") | not (null s), all (\c -> isAlpha c && isLower c || isDigit c || c == '-') s -> Just s
             _ -> Nothing
           Nothing -> Nothing
