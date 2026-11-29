{-# LANGUAGE OverloadedStrings #-}
-- | Read a saved TES public-view page (a browser "Save as MHTML" file) into 'TesFile'.
--
-- TES sits behind a human-verification step, so the page is saved by hand and parsed here. The MHTML is
-- parsed with the @mime@ package; the table is read from the HTML part, one row per equivalency.
module Ingest.Tes
  ( parseTesMht
  , parseCourses
  , ingestTes
  ) where

import Codec.MIME.Parse (parseMIMEMessage)
import Codec.MIME.Type (MIMEContent (..), MIMEParam (..), MIMEValue (..), MIMEType (..), Type (..))
import qualified Data.ByteString as B
import Data.Char (isDigit, isUpper)
import Data.List (find)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import Text.HTML.TagSoup
import Text.Read (readMaybe)

import Ingest.Html (clean, parsePage, splitBefore, textOf)
import Tes

-- | The page's HTML plus the MIME headers we record (original URL, save time).
parseTesMht :: B.ByteString -> Either String TesFile
parseTesMht raw = do
  let msg = parseMIMEMessage (TE.decodeUtf8With TE.lenientDecode raw)
      header name = maybe "" (T.unpack . paramValue) (find ((== name) . paramName) (mime_val_headers msg))
  htmlPart <- case mime_val_content msg of
    Multi parts -> maybe (Left "no text/html part") Right (find isHtml parts)
    Single _ -> Left "not a multipart MHTML file"
  page <- case mime_val_content htmlPart of
    Single t -> Right (T.unpack t)
    Multi _ -> Left "html part has no body"
  let rows = splitBefore isRow (parsePage page)
      cells row = map (textOf) (splitBefore isCell row)
  (sending, receiving) <- case [c | r <- rows, let c = cells r, length c >= 5, c !! 3 == "Begin"] of
    (c : _) -> Right (c !! 0, c !! 1)
    [] -> Left "no header row (Begin/End columns)"
  eqs <- mapM equivalency [r | r <- rows, isDataRow r]
  pure (TesFile sending receiving (header "snapshot-content-location") (header "date") eqs)
  where
    isHtml v = mimeType (mime_val_type v) == Text "html"
    isRow = isTagOpenName "tr"
    isCell t = isTagOpenName "td" t || isTagOpenName "th" t
    isDataRow r = or [ "btnViewCourseEQDetail" `elem` words (map (\c -> if c == '_' then ' ' else c) v)
                     | TagOpen "a" attrs <- r, ("id", v) <- attrs ]
    equivalency row = do
      let cs = map textOf (splitBefore isCell row)
      case cs of
        (transfer : foothill : _note : begin : end : _) -> do
          t <- parseCourses transfer
          f <- parseCourses foothill
          pure (Equivalency t f (isoDate begin) (isoDate end))
        _ -> Left ("row with too few cells: " ++ show cs)

-- | "MM/DD/YYYY" -> "YYYY-MM-DD"; anything else (blank) -> Nothing.
isoDate :: String -> Maybe String
isoDate s = case break (== '/') (clean s) of
  (m, '/' : rest) | (d, '/' : y) <- break (== '/') rest, all isDigit (m ++ d ++ y), length y == 4 ->
    Just (y ++ "-" ++ pad m ++ "-" ++ pad d)
  _ -> Nothing
  where pad x = replicate (2 - length x) '0' ++ x

-- | "ENVS 115A GEOGRAPHIC ... (5) ENVS 115L EXERCISES ... (2)" -> two courses. Each course ends at its
-- "(credits)"; the first number-like token after the subject words is the course number.
parseCourses :: String -> Either String [TesCourse]
parseCourses = go [] . words . clean
  where
    go acc [] = if null acc then Right [] else Left ("text after the last credits: " ++ unwords (reverse acc))
    go acc (w : ws)
      | Just n <- credits w = do
          c <- one (reverse acc) n
          (c :) <$> go [] ws
      | otherwise = go (w : acc) ws
    credits w = case w of
      '(' : rest | not (null rest), last rest == ')' -> readMaybe (init rest) :: Maybe Double
      _ -> Nothing
    one toks n = case break numberLike toks of
      (subj@(_ : _), num : title) | all (all isUpper) subj ->
        Right (TesCourse (unwords subj) num (unwords title) n)
      _ -> Left ("cannot read a course from: " ++ unwords toks)
    numberLike t = case t of
      d : rest -> isDigit d && all (\c -> isDigit c || isUpper c) rest
      [] -> False

ingestTes :: FilePath -> FilePath -> IO ()
ingestTes src out = do
  raw <- B.readFile src
  t <- either fail pure (parseTesMht raw)
  writeTes out t
  putStrLn (tfSending t ++ " -> " ++ tfReceiving t ++ ": " ++ show (length (tfEquivalencies t)) ++ " equivalencies written to " ++ out)
  mapM_ (\e -> putStrLn ("  " ++ unwords (map transferKey (eqTransfer e)) ++ "  =  " ++ unwords [tcSubject c ++ " " ++ tcNumber c | c <- eqFoothill e])) (tfEquivalencies t)
