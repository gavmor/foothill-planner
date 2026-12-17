-- | Small helpers over TagSoup tag streams, shared by the HTML ingesters.
module Ingest.Html
  ( clean
  , parsePage
  , parsePageText
  , asStrings
  , textOf
  , splitBefore
  , hasClass
  , labelledValue
  , spanFields
  , elementTags
  , pageTexts
  ) where

import Data.Char (isSpace)
import qualified Data.Text as T
import Text.HTML.TagSoup

-- | Collapse whitespace (including non-breaking spaces) and trim.
clean :: String -> String
clean = unwords . words . map (\c -> if isSpace c then ' ' else c)

-- | Parse HTML, dropping everything inside <script> ... </script>.
parsePage :: String -> [Tag String]
parsePage = dropScripts . parseTags
  where
    dropScripts (TagOpen "script" _ : rest) = dropScripts (drop 1 (dropWhile (not . isCloseScript) rest))
    dropScripts (t : rest) = t : dropScripts rest
    dropScripts [] = []
    isCloseScript (TagClose "script") = True
    isCloseScript _ = False

-- | 'parsePage' for a large page: the tags hold 'T.Text', a fortieth of what the same tags hold as
-- 'String'. The helpers below read 'String' tags; give them one element at a time through 'asStrings'.
--
-- Each tag is read in full as the list reaches it. TagSoup builds a tag's text lazily from a
-- per-character stream, and a tag nobody has looked inside keeps its stretch of that stream: a hundred
-- bytes for every character of the page, close to a gigabyte for a term's schedule.
parsePageText :: T.Text -> [Tag T.Text]
parsePageText = dropScripts . foldr (\t rest -> settled t `seq` (t : rest)) [] . parseTags
  where
    settled t = case t of
      TagOpen name attrs -> name `seq` foldr (\(k, v) done -> k `seq` v `seq` done) () attrs
      TagClose name -> name `seq` ()
      TagText text -> text `seq` ()
      TagComment text -> text `seq` ()
      TagWarning text -> text `seq` ()
      TagPosition row col -> row `seq` col `seq` ()
    script = T.pack "script"
    dropScripts (t : rest)
      | isTagOpenName script t = dropScripts (drop 1 (dropWhile (not . isTagCloseName script) rest))
      | otherwise = t : dropScripts rest
    dropScripts [] = []

asStrings :: [Tag T.Text] -> [Tag String]
asStrings = map (fmap T.unpack)

-- | Text content of a tag run, tags acting as separators, whitespace collapsed.
textOf :: [Tag String] -> String
textOf tags = clean (unwords [t | TagText t <- tags])

-- | Chunks that each begin at a tag satisfying the predicate (anything before the first match is dropped).
splitBefore :: (Tag String -> Bool) -> [Tag String] -> [[Tag String]]
splitBefore p tags = case dropWhile (not . p) tags of
  [] -> []
  (t : rest) -> let (body, more) = break p rest in (t : body) : splitBefore p more

-- | Does the tag have the given class token?
hasClass :: String -> Tag String -> Bool
hasClass cls (TagOpen _ attrs) = any (\(k, v) -> k == "class" && cls `elem` words v) attrs
hasClass _ _ = False

-- | The tags of the first element with this name opened at the head of the list, up to its matching close
-- (same-name nesting is tracked). Includes neither the open nor the close tag.
elementTags :: String -> [Tag String] -> [Tag String]
elementTags name = go (1 :: Int) . drop 1
  where
    go _ [] = []
    go depth (t : rest)
      | isTagOpenName name t = t : go (depth + 1) rest
      | isTagCloseName name t = if depth == 1 then [] else t : go (depth - 1) rest
      | otherwise = t : go depth rest

-- | For a heading tag name (e.g. "h5") whose cleaned text equals the label, the cleaned text of the next <p>.
labelledValue :: String -> String -> [Tag String] -> Maybe String
labelledValue headTag label = go
  where
    go [] = Nothing
    go ts@(t : rest)
      | isTagOpenName headTag t, textOf (elementTags headTag ts) == label =
          case dropWhile (not . isTagOpenName "p") rest of
            [] -> Nothing
            ps@(_ : _) -> Just (textOf (elementTags "p" ps))
      | otherwise = go rest

-- | Pairs of (label, value) for <span class="LABEL_CLASS">label</span> value ... </li> runs.
spanFields :: String -> [Tag String] -> [(String, String)]
spanFields labelClass = go
  where
    go [] = []
    go ts@(t : rest)
      | isTagOpenName "span" t, hasClass labelClass t =
          let label = textOf (elementTags "span" ts)
              afterLabel = drop 1 (dropWhile (not . isTagCloseName "span") rest)
              value = textOf (takeWhile (not . isTagCloseName "li") afterLabel)
          in (label, value) : go rest
      | otherwise = go rest

-- | Every text node in a page, for scanning prose such as "1200 classes scheduled".
pageTexts :: [Tag String] -> [String]
pageTexts tags = [t | TagText t <- tags]
